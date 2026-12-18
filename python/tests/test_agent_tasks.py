"""Agent tasks: realistic jobs an AI agent does with the MCP server.

Each test is one task a user could give an agent, done the way the server's
instructions tell an agent to do it, through the same ``call_tool`` boundary
an MCP client uses. Each checks the answer against an oracle computed apart
from the package (a dense grid over the bounds, ``glm()`` and ``predict()``),
and checks that what the agent reads (codes, fixes, warnings, summaries) is
enough to act on. No language model is called, so the tasks are deterministic
and free to run. When one fails, a change made the server harder or wrong for
an agent to use.
"""
import asyncio
import json
import os

import numpy as np
import pytest

if os.environ.get("LAGO_REQUIRE_R") != "1":
    pytest.importorskip("mcp.server.fastmcp", reason="mcp SDK not installed")

from lago import mcp_server as S  # noqa: E402


def tool(name, args):
    """Call a tool as an MCP client does. Returns (payload, is_error)."""
    result = asyncio.run(S.mcp.call_tool(name, args))
    is_error = bool(getattr(result, "isError", False))
    content = getattr(result, "content", None)
    if content is None:
        content = result[0] if isinstance(result, tuple) else result
    text = next(item.text for item in content if getattr(item, "text", None) is not None)
    return json.loads(text), is_error


@pytest.fixture(scope="module")
def mtcars(ro):
    from rpy2.robjects import pandas2ri
    from rpy2.robjects.conversion import localconverter

    with localconverter(ro.default_converter + pandas2ri.converter):
        df = ro.conversion.get_conversion().rpy2py(ro.r("mtcars"))
    return df.reset_index(drop=True)


@pytest.fixture(scope="module")
def records(mtcars):
    return mtcars[["mpg", "gear", "qsec", "wt", "vs"]].to_dict(orient="records")


@pytest.fixture(scope="module")
def fit(ro, mtcars):
    """The oracle's own model: mpg ~ gear + qsec by least squares."""
    X = np.column_stack([np.ones(len(mtcars)), mtcars["gear"], mtcars["qsec"]])
    beta, *_ = np.linalg.lstsq(X, mtcars["mpg"].to_numpy(), rcond=None)
    return beta


COSTS = [[0.0, 4.0], [4.0, 6.0]]


def cheapest_on_grid(beta, lo, up, goal, n=801):
    """The cheapest point of a dense grid whose predicted mpg reaches the goal."""
    g = np.linspace(lo[0], up[0], n)
    q = np.linspace(lo[1], up[1], n)
    G, Q = np.meshgrid(g, q)
    pred = beta[0] + beta[1] * G + beta[2] * Q
    cost = COSTS[0][1] * G + COSTS[1][0] + COSTS[1][1] * Q
    cost = np.where(pred >= goal, cost, np.inf)
    i = np.unravel_index(np.argmin(cost), cost.shape)
    return cost[i], (G[i], Q[i])


def test_task_find_the_cheapest_plan_for_a_goal(records, fit):
    """'What is the cheapest gear and qsec that reaches 25 mpg?'"""
    described, err = tool("describe_data", {"data_records": records})
    assert not err
    assert {c["name"] for c in described["columns"]} >= {"mpg", "gear", "qsec"}

    suggested, err = tool("suggest_settings", {
        "data_records": records, "outcome_name": "mpg",
        "intervention_components": ["gear", "qsec"],
    })
    assert not err
    args = suggested["arguments"]
    rng = suggested["goal_range"]
    assert rng["lowest_reachable"] < 25 < rng["highest_reachable"]
    assert any("cost" in need for need in suggested["needed"])

    call = {
        "data_records": records, "outcome_name": "mpg", "outcome_type": args["outcome_type"],
        "intervention_components": args["intervention_components"],
        "intervention_lower_bounds": list(args["intervention_lower_bounds"].values()),
        "intervention_upper_bounds": list(args["intervention_upper_bounds"].values()),
        "cost_list_of_vectors": COSTS, "outcome_goal": 25.0,
    }
    checked, err = tool("check_settings", call)
    assert not err and checked["ok"], checked

    out, err = tool("optimize", call)
    assert not err
    assert out["shrinking_method_used"] is False
    assert out["est_outcome_goal"] == pytest.approx(25.0, abs=1e-4)
    oracle_cost, _ = cheapest_on_grid(fit, call["intervention_lower_bounds"], call["intervention_upper_bounds"], 25.0)
    # the grid can only be as cheap as its spacing allows, never cheaper
    assert out["rec_int_cost"] <= oracle_cost + 1e-6
    assert out["rec_int_cost"] == pytest.approx(oracle_cost, rel=1e-3)
    assert out["summary"].startswith("The cheapest intervention estimated to bring mpg to at least 25")


def test_task_fix_a_mistake_from_the_code_and_the_fix(records):
    """The agent swaps the bounds by mistake, reads the problem, and fixes it."""
    call = {
        "data_records": records, "outcome_name": "mpg", "outcome_type": "continuous",
        "intervention_components": ["gear", "qsec"],
        "intervention_lower_bounds": [5.0, 14.5], "intervention_upper_bounds": [3.0, 22.9],
        "cost_list_of_vectors": COSTS, "outcome_goal": 25.0,
    }
    checked, err = tool("check_settings", call)
    assert not err and checked["ok"] is False
    problem = checked["problem"]
    assert problem["code"] == "bounds_order"
    assert problem["argument"] in call
    assert "upper bound" in problem["fix"]
    # the fix the server gave, applied
    lo, up = call["intervention_lower_bounds"], call["intervention_upper_bounds"]
    call["intervention_lower_bounds"] = [min(a, b) for a, b in zip(lo, up)]
    call["intervention_upper_bounds"] = [max(a, b) for a, b in zip(lo, up)]
    checked, _ = tool("check_settings", call)
    assert checked["ok"] is True


def test_task_every_refusal_has_a_listed_code_and_a_fix(ro, records):
    """Whatever an agent gets wrong, the error says what to change."""
    codes = set(ro.r("LAGOtrials::lago_error_codes()$code"))
    base = {
        "data_records": records, "outcome_name": "mpg", "outcome_type": "continuous",
        "intervention_components": ["gear", "qsec"],
        "intervention_lower_bounds": [3.0, 14.5], "intervention_upper_bounds": [5.0, 22.9],
        "cost_list_of_vectors": COSTS, "outcome_goal": 25.0,
    }
    mistakes = [
        {"data_records": None},
        {"unit_costs": [1.0, 2.0]},
        {"goal": 25.0},
        {"intervention_components": ["gear", "nope"]},
        {"intervention_lower_bounds": [-1.0, 14.5]},
        {"intervention_lower_bounds": [3.0]},
        {"cost_list_of_vectors": None},
        {"outcome_goal": None},
        {"outcome_type": "binary"},
        {"link": "probit"},
        {"glm_family": "poisson"},
    ]
    for change in mistakes:
        out, err = tool("optimize", dict(base, **change))
        assert err, change
        assert out.get("code") in codes, (change, out)
        assert out.get("fix"), (change, out)


def test_task_say_so_when_the_goal_is_out_of_reach(records):
    """A goal above what the model can reach must be reported as missed."""
    suggested, _ = tool("suggest_settings", {
        "data_records": records, "outcome_name": "mpg", "intervention_components": ["gear", "qsec"],
    })
    too_high = suggested["goal_range"]["highest_reachable"] + 5
    out, err = tool("optimize", {
        "data_records": records, "outcome_name": "mpg", "outcome_type": "continuous",
        "intervention_components": ["gear", "qsec"],
        "intervention_lower_bounds": [3.0, 14.5], "intervention_upper_bounds": [5.0, 22.9],
        "cost_list_of_vectors": COSTS, "outcome_goal": too_high,
    })
    assert not err
    assert out["shrinking_method_used"] is True
    assert out["est_outcome_goal"] < too_high
    assert "not estimated to be reachable" in out["summary"]
    assert "confidence_set" not in out


def test_task_a_binary_outcome_is_a_probability(records, ro):
    """'What raises the chance of vs = 1 to 0.6?' The answer is a probability."""
    out, err = tool("optimize", {
        "data_records": records, "outcome_name": "vs", "outcome_type": "binary",
        "intervention_components": ["qsec"],
        "intervention_lower_bounds": [14.5], "intervention_upper_bounds": [22.9],
        "cost_list_of_vectors": [[0.0, 1.0]], "outcome_goal": 0.6,
    })
    assert not err
    assert 0 <= out["est_outcome_ci"]["lower"] <= out["est_outcome_goal"] <= out["est_outcome_ci"]["upper"] <= 1
    # the oracle: glm()'s own prediction at the recommendation
    p = ro.r(f"""local({{
      m <- glm(vs ~ qsec, family = binomial, data = mtcars)
      unname(predict(m, data.frame(qsec = {out['rec_int'][0]!r}), type = "response"))
    }})""")[0]
    assert out["est_outcome_goal"] == pytest.approx(p, abs=1e-6)
    assert out["est_outcome_goal"] == pytest.approx(0.6, abs=1e-4)


def test_task_the_best_outcome_a_budget_buys(records, fit):
    """'With 160 to spend, how high can mpg go?'"""
    out, err = tool("budget", {
        "data_records": records, "outcome_name": "mpg", "outcome_type": "continuous",
        "intervention_components": ["gear", "qsec"],
        "intervention_lower_bounds": [3.0, 14.5], "intervention_upper_bounds": [5.0, 22.9],
        "cost_list_of_vectors": COSTS, "budget": 160.0, "n_grid": 10,
    })
    assert not err
    assert out["feasible"] is True
    assert out["rec_int_cost"] <= 160.0 + 1e-9
    # the oracle: the best predicted mpg on a dense grid within the budget
    g = np.linspace(3.0, 5.0, 401)
    q = np.linspace(14.5, 22.9, 401)
    G, Q = np.meshgrid(g, q)
    pred = fit[0] + fit[1] * G + fit[2] * Q
    cost = 4.0 * G + 4.0 + 6.0 * Q
    best = pred[cost <= 160.0].max()
    assert out["est_outcome"] >= best - 1e-3
    assert out["summary"].startswith("Within the budget of 160")


def test_task_show_how_the_cost_moves_with_the_goal(records):
    """'How much more does each mpg of goal cost?' A higher goal costs more."""
    out, err = tool("sensitivity", {
        "data_records": records, "outcome_name": "mpg", "outcome_type": "continuous",
        "intervention_components": ["gear", "qsec"],
        "intervention_lower_bounds": [3.0, 14.5], "intervention_upper_bounds": [5.0, 22.9],
        "cost_list_of_vectors": COSTS, "outcome_goal": 25.0,
        "parameter": "outcome_goal", "values": [22.0, 24.0, 26.0, 28.0],
    })
    assert not err
    costs = [run["rec_int_cost"] for run in out["runs"]]
    assert all(run["status"] == "ok" for run in out["runs"])
    assert costs == sorted(costs)
    assert out["summary"].startswith("The sweep varied outcome_goal over 4 values")


def test_task_a_null_goal_is_explained(records):
    """JSON has no NaN, so an agent that sends one gets null and must be told."""
    out, err = tool("optimize", {
        "data_records": records, "outcome_name": "mpg", "outcome_type": "continuous",
        "intervention_components": ["gear", "qsec"],
        "intervention_lower_bounds": [3.0, 14.5], "intervention_upper_bounds": [5.0, 22.9],
        "cost_list_of_vectors": COSTS, "outcome_goal": None,
    })
    assert err
    assert "NaN" in out["error"]


def test_task_an_unknown_argument_names_the_tool(records):
    """A misspelled argument is refused, not dropped without a word."""
    out, err = tool("optimize", {
        "data_records": records, "outcome_name": "mpg", "outcome_type": "continuous",
        "intervention_components": ["gear", "qsec"],
        "intervention_lower_bounds": [3.0, 14.5], "intervention_upper_bounds": [5.0, 22.9],
        "cost_list_of_vectors": COSTS, "outcome_goal": 25.0, "goal": 25.0,
    })
    assert err
    assert "`goal` is not an argument of optimize" in out["error"]


def test_task_the_instructions_name_the_tools_in_order():
    """The server tells an agent which tool comes first, and every tool exists."""
    text = S.mcp.instructions
    order = [text.index(name) for name in ("load_data", "describe_data", "suggest_settings", "check_settings", "optimize")]
    assert order == sorted(order)
    tools = {t.name for t in asyncio.run(S.mcp.list_tools())}
    assert tools == {"load_data", "describe_data", "suggest_settings", "check_settings", "optimize", "sensitivity", "budget", "sensitivity_from_result", "budget_from_result"}
