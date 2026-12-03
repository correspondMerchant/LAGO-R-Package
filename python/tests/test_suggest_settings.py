"""Tests for suggest_settings: starting arguments read from the data."""
import asyncio
import os

import pytest

if os.environ.get("LAGO_REQUIRE_R") != "1":
    pytest.importorskip("mcp.server.fastmcp", reason="mcp SDK not installed")

import lago  # noqa: E402
from lago import mcp_server as S  # noqa: E402


@pytest.fixture
def mtcars(ro):
    import rpy2.robjects.pandas2ri  # noqa: F401
    with (ro.default_converter + ro.pandas2ri.converter).context():
        return ro.conversion.get_conversion().rpy2py(ro.r["mtcars"])


def test_the_suggestion_has_bounds_and_a_goal_range(mtcars):
    out = lago.suggest_settings(mtcars, "mpg", intervention_components=["gear", "qsec"])
    args = out["arguments"]
    assert args["outcome_type"] == "continuous"
    assert args["intervention_upper_bounds"] == {"gear": 5, "qsec": 22.9}
    assert out["goal_range"]["lowest_reachable"] < out["goal_range"]["highest_reachable"]
    assert out["summary"].startswith("Suggested start")
    assert len(out["needed"]) == 2


def test_the_suggestion_runs_once_costs_and_goal_are_added(mtcars):
    args = lago.suggest_settings(mtcars, "mpg", intervention_components=["gear", "qsec"])["arguments"]
    chk = lago.check_settings(
        data=mtcars, outcome_name=args["outcome_name"], outcome_type=args["outcome_type"],
        intervention_components=args["intervention_components"],
        intervention_lower_bounds=list(args["intervention_lower_bounds"].values()),
        intervention_upper_bounds=list(args["intervention_upper_bounds"].values()),
        cost_list=[[0, 4], [4, 6]], outcome_goal=25,
    )
    assert chk["ok"] is True


def test_the_mcp_tool(mtcars):
    records = mtcars.reset_index(drop=True).to_dict("records")
    out = S.suggest_settings(outcome_name="mpg", data_records=records, intervention_components=["gear", "qsec"])
    assert out["arguments"]["outcome_type"] == "continuous"
    bad = S.suggest_settings(outcome_name="nope", data_records=records)
    assert bad["code"] == "column_not_found"
    tools = asyncio.run(S.mcp.list_tools())
    tool = next(t for t in tools if t.name == "suggest_settings")
    assert "goal_range" in tool.description
