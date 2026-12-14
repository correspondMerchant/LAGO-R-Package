"""Progress of slow tools reaches a real MCP client over stdio."""
import asyncio
import os
import sys

import pytest

if os.environ.get("LAGO_REQUIRE_R") != "1":
    pytest.importorskip("mcp.server.fastmcp", reason="mcp SDK not installed")

from mcp import ClientSession  # noqa: E402
from mcp.client.stdio import StdioServerParameters, stdio_client  # noqa: E402


@pytest.fixture(scope="module")
def records(ro):
    from rpy2.robjects import pandas2ri
    from rpy2.robjects.conversion import localconverter

    with localconverter(ro.default_converter + pandas2ri.converter):
        df = ro.conversion.get_conversion().rpy2py(ro.r("mtcars"))
    return df[["mpg", "gear", "qsec"]].reset_index(drop=True).to_dict(orient="records")


MODEL = dict(
    outcome_name="mpg", outcome_type="continuous", intervention_components=["gear", "qsec"],
    intervention_lower_bounds=[3.0, 14.5], intervention_upper_bounds=[5.0, 22.9],
    cost_list_of_vectors=[[0.0, 4.0], [4.0, 6.0]],
)


async def _calls(calls):
    """Run tool calls against the server in a subprocess, collecting progress per call."""
    params = StdioServerParameters(command=sys.executable, args=["-m", "lago.mcp_server"], env=dict(os.environ))
    seen = []
    async with stdio_client(params) as (read, write):
        async with ClientSession(read, write) as session:
            await session.initialize()
            for name, args in calls:
                progress = []

                async def on_progress(done, total, message, progress=progress):
                    progress.append((done, total, message))

                result = await session.call_tool(name, args, progress_callback=on_progress)
                seen.append((result, progress))
    return seen


def test_a_sweep_and_a_budget_report_their_runs(records):
    (sweep, sweep_progress), (budget, budget_progress), (_, optimize_progress) = asyncio.run(_calls([
        ("sensitivity", dict(MODEL, data_records=records, outcome_goal=25.0,
                             parameter="outcome_goal", values=[24.0, 25.0, 26.0])),
        ("budget", dict(MODEL, data_records=records, budget=150.0, n_grid=3)),
        ("optimize", dict(MODEL, data_records=records, outcome_goal=25.0)),
    ]))
    assert not sweep.isError and not budget.isError
    assert [p[0] for p in sweep_progress] == [1.0, 2.0, 3.0]
    assert all(p[1] == 3.0 for p in sweep_progress)
    assert sweep_progress[-1][2] == "run 3 of 3"
    assert len(budget_progress) > 3
    assert all(p[1] is None for p in budget_progress)
    assert budget_progress[0][2] == "budget search: 1 run(s) done"
    # one optimization is quick and has no runs to count
    assert optimize_progress == []
