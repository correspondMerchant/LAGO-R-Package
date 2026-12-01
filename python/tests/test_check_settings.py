"""Tests for check_settings: a fast check of the arguments of optimize."""
import asyncio
import json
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


BASE = dict(
    outcome_name="mpg", outcome_type="continuous",
    intervention_components=["gear", "qsec"],
    intervention_lower_bounds=[3, 14], intervention_upper_bounds=[5, 23],
    cost_list=[[0, 4], [4, 6]], outcome_goal=25,
)


def test_good_settings_are_ready(mtcars):
    out = lago.check_settings(data=mtcars, **BASE)
    assert out["ok"] is True
    assert out["problem"] is None
    assert out["settings"]["family"] == "gaussian"
    assert out["settings"]["n_rows_fitted"] == 32
    assert out["summary"].startswith("The settings are ready to run")


def test_a_problem_is_returned_not_raised(mtcars):
    args = dict(BASE, intervention_lower_bounds=[5, 14], intervention_upper_bounds=[3, 23])
    out = lago.check_settings(data=mtcars, **args)
    assert out["ok"] is False
    assert out["problem"]["code"] == "bounds_order"
    assert out["problem"]["argument"] == "intervention_upper_bounds"
    assert out["problem"]["fix"]
    assert out["settings"] is None


def test_without_the_fit(mtcars):
    out = lago.check_settings(data=mtcars, fit_model=False, **BASE)
    assert out["ok"] is True
    assert "n_rows_fitted" not in out["settings"]


def _call(name, args):
    return asyncio.run(S.mcp.call_tool(name, args))


def test_the_mcp_tool_is_listed_and_documented():
    tools = asyncio.run(S.mcp.list_tools())
    tool = next(t for t in tools if t.name == "check_settings")
    assert "fit_model" in tool.inputSchema["properties"]
    assert "before the search" in tool.description


def test_the_mcp_tool_reports_a_problem(mtcars):
    records = mtcars.reset_index(drop=True).to_dict("records")
    common = dict(
        data_records=records, outcome_name="mpg", outcome_type="continuous",
        intervention_components=["gear", "qsec"], cost_list_of_vectors=[[0, 4], [4, 6]],
        outcome_goal=25,
    )
    good = S.check_settings(intervention_lower_bounds=[3, 14], intervention_upper_bounds=[5, 23], **common)
    assert good["ok"] is True
    assert good["summary"].startswith("The settings are ready")
    bad = S.check_settings(intervention_lower_bounds=[5, 14], intervention_upper_bounds=[3, 23], **common)
    assert bad["ok"] is False
    assert bad["problem"]["code"] == "bounds_order"
    broken = S.check_settings(
        intervention_lower_bounds=[3, 14], intervention_upper_bounds=[5, 23],
        **dict(common, data_records=None),
    )
    assert "error" in broken
    res = _call("check_settings", dict(common, intervention_lower_bounds=[3, 14], intervention_upper_bounds=[5, 23]))
    payload = res.structured_content if hasattr(res, "structured_content") else None
    text = json.dumps(payload) if payload else str(res)
    assert "ready to run" in text
