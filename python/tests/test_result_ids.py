"""Results by id: optimize returns a result_id, and sensitivity_from_result
and budget_from_result run from it, without the data and the arguments."""
import asyncio
import json

import pytest

pytest.importorskip("mcp")

from lago import mcp_server as S  # noqa: E402

ROWS = [
    {"mpg": 21.0, "gear": 4, "qsec": 16.46}, {"mpg": 21.0, "gear": 4, "qsec": 17.02},
    {"mpg": 22.8, "gear": 4, "qsec": 18.61}, {"mpg": 21.4, "gear": 3, "qsec": 19.44},
    {"mpg": 18.7, "gear": 3, "qsec": 17.02}, {"mpg": 18.1, "gear": 3, "qsec": 20.22},
    {"mpg": 14.3, "gear": 3, "qsec": 15.84}, {"mpg": 24.4, "gear": 4, "qsec": 20.0},
    {"mpg": 22.8, "gear": 4, "qsec": 22.9}, {"mpg": 19.2, "gear": 4, "qsec": 18.3},
    {"mpg": 17.8, "gear": 4, "qsec": 18.9}, {"mpg": 16.4, "gear": 3, "qsec": 17.4},
    {"mpg": 32.4, "gear": 4, "qsec": 19.47}, {"mpg": 30.4, "gear": 5, "qsec": 16.9},
    {"mpg": 15.8, "gear": 5, "qsec": 14.5}, {"mpg": 19.7, "gear": 5, "qsec": 15.5},
    {"mpg": 26.0, "gear": 5, "qsec": 16.7}, {"mpg": 10.4, "gear": 3, "qsec": 17.98},
]
MODEL = dict(
    data_records=ROWS, outcome_name="mpg", outcome_type="continuous",
    intervention_components=["gear", "qsec"], intervention_lower_bounds=[3.0, 14.0],
    intervention_upper_bounds=[5.0, 23.0], unit_costs=[4.0, 6.0],
    glm_family="gaussian", link="identity",
)


def _optimized():
    out = S.optimize(**MODEL, outcome_goal=22.0, include_confidence_set=False)
    assert "error" not in out, out
    return out


def test_optimize_returns_a_result_id_the_tools_run_from():
    out = _optimized()
    assert out["result_id"].startswith("res_")
    swept = S.sensitivity_from_result(out["result_id"], parameter="outcome_goal", values=[21.0, 23.0])
    direct = S.sensitivity(**MODEL, outcome_goal=22.0, parameter="outcome_goal", values=[21.0, 23.0])
    assert "error" not in swept, swept
    assert swept["runs"] == direct["runs"]
    assert "lago_sensitivity(" in swept["r_code"]
    assert swept["about"]["package"] == "LAGOtrials"
    bought = S.budget_from_result(out["result_id"], budget=150.0, n_grid=5)
    direct = S.budget(**MODEL, budget=150.0, n_grid=5)
    assert "error" not in bought, bought
    for name in ("feasible", "binding", "rec_int", "rec_int_cost", "est_outcome", "frontier"):
        assert bought[name] == direct[name], name


def test_a_result_id_the_server_does_not_keep_gives_result_unknown():
    out = S.sensitivity_from_result("res_000000000000", parameter="outcome_goal", values=[21.0])
    assert out["code"] == "result_unknown"
    assert out["argument"] == "result_id"
    assert "optimize" in out["fix"]
    out = S.budget_from_result("res_000000000000", budget=100.0)
    assert out["code"] == "result_unknown"


def test_the_server_keeps_the_20_results_used_last(monkeypatch):
    monkeypatch.setattr(S, "_RESULTS", type(S._RESULTS)())
    ids = [S._keep_result(object()) for _ in range(21)]
    assert len(set(ids)) == 21
    assert ids[0] not in S._RESULTS
    S._kept_result(ids[1])
    S._keep_result(object())
    assert ids[1] in S._RESULTS and ids[2] not in S._RESULTS


def test_a_plot_of_a_sweep_from_a_result():
    out = _optimized()
    swept = S.sensitivity_from_result(out["result_id"], parameter="outcome_goal", values=[21.0, 23.0], include_plot=True)
    assert "_plot_png" in swept or "plot_note" in swept


def test_through_the_server_the_id_works_across_calls_to_the_worker():
    async def go():
        opt = await S.mcp.call_tool("optimize", dict(MODEL, outcome_goal=22.0, include_confidence_set=False))
        assert not opt.isError
        result_id = opt.structuredContent["result_id"]
        swept = await S.mcp.call_tool("sensitivity_from_result", {
            "result_id": result_id, "parameter": "outcome_goal", "values": [21.0, 23.0],
        })
        assert not swept.isError, swept
        assert len(swept.structuredContent["runs"]) == 2
        unknown = await S.mcp.call_tool("budget_from_result", {"result_id": "res_x", "budget": 1.0})
        assert unknown.isError
        assert json.loads(unknown.content[0].text)["code"] == "result_unknown"
        # an argument the tool does not take is refused, as for every tool
        extra = await S.mcp.call_tool("budget_from_result", {"result_id": result_id, "budget": 1.0, "data_records": ROWS})
        assert extra.isError
        return result_id

    assert asyncio.run(go()).startswith("res_")
