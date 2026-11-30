"""Tests for the error codes an agent can act on.

A refusal of the R package is a condition of class "lago_error" with a code,
an argument and a fix. Python raises it as lago.LagoError, the sensitivity
runs and the budget search carry the code, and an MCP error result has it as
fields. The tests make their own refusals with the "internal" code, so they do
not depend on the codes of single refusals.
"""
import asyncio
import json
import os
import pickle

import pytest

if os.environ.get("LAGO_REQUIRE_R") != "1":
    pytest.importorskip("mcp.server.fastmcp", reason="mcp SDK not installed")

import lago  # noqa: E402
from lago import _bridge  # noqa: E402
from lago import mcp_server as S  # noqa: E402


@pytest.fixture
def r_function(ro):
    """Put a tiny R function in the cache of call_lago under a name, and take it out after."""
    added = []

    def add(name, code):
        _bridge._ensure()["rfuncs"][name] = ro.r(code)
        added.append(name)

    yield add
    for name in added:
        _bridge._ensure()["rfuncs"].pop(name, None)


def _mtcars_records(ro):
    from rpy2.robjects import pandas2ri
    from rpy2.robjects.conversion import localconverter

    with localconverter(ro.default_converter + pandas2ri.converter):
        mt = ro.conversion.get_conversion().rpy2py(ro.r("mtcars"))
    return mt[["mpg", "gear", "qsec"]].to_dict(orient="records")


def _args(**extra):
    args = dict(
        outcome_name="mpg",
        outcome_type="continuous",
        intervention_components=["gear", "qsec"],
        intervention_lower_bounds=[0.0, 0.0],
        intervention_upper_bounds=[10.0, 350.0],
        cost_list_of_vectors=[[0.0, 4.0], [4.0, 6.0]],
        glm_family="gaussian",
        link="identity",
    )
    args.update(extra)
    return args


# --------------------------------------------------------------------------
# LagoError
# --------------------------------------------------------------------------
def test_lago_error_is_exported_and_is_an_rruntimeerror(ro):
    from rpy2.rinterface_lib.embedded import RRuntimeError

    assert "LagoError" in lago.__all__
    assert lago.LagoError is _bridge.LagoError
    assert issubclass(lago.LagoError, RRuntimeError)
    from lago import LagoError

    assert LagoError is lago.LagoError


def test_the_codes_r_lists_include_internal(ro):
    codes = list(ro.r("LAGOtrials::lago_error_codes()$code"))
    assert "internal" in codes


def test_a_lago_error_carries_its_code_argument_and_fix(r_function):
    r_function(
        "_test_refusal",
        'function(...) LAGOtrials:::lago_abort("internal", "Something broke.", '
        'argument = "budget", fix = "Give a positive budget.")',
    )
    with pytest.raises(lago.LagoError) as caught:
        _bridge.call_lago("_test_refusal", {})
    err = caught.value
    assert err.code == "internal"
    assert err.argument == "budget"
    assert err.fix == "Give a positive budget."
    assert "Something broke." in str(err)


def test_a_lago_error_without_argument_or_fix_has_none(r_function):
    r_function("_test_bare", 'function(...) LAGOtrials:::lago_abort("internal", "Bare.")')
    with pytest.raises(lago.LagoError) as caught:
        _bridge.call_lago("_test_bare", {})
    assert caught.value.code == "internal"
    assert caught.value.argument is None
    assert caught.value.fix is None


def test_an_r_error_without_a_code_has_none(r_function):
    r_function("_test_plain", 'function(...) stop("A plain R error.")')
    with pytest.raises(lago.LagoError, match="A plain R error.") as caught:
        _bridge.call_lago("_test_plain", {})
    assert (caught.value.code, caught.value.argument, caught.value.fix) == (None, None, None)


def test_the_message_and_fix_get_the_python_hint(r_function):
    r_function(
        "_test_hint",
        'function(...) LAGOtrials:::lago_abort("internal", "Names given, remove them with unname().", '
        'fix = "Names given, remove them with unname().")',
    )
    with pytest.raises(lago.LagoError) as caught:
        _bridge.call_lago("_test_hint", {})
    assert "unname" not in str(caught.value)
    assert "plain list" in caught.value.fix


def test_the_warnings_come_before_a_lago_error(r_function):
    import warnings

    r_function(
        "_test_warn_then_fail",
        'function(...) { warning("first a warning"); LAGOtrials:::lago_abort("internal", "then an error") }',
    )
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        with pytest.raises(lago.LagoError):
            _bridge.call_lago("_test_warn_then_fail", {})
    assert any("first a warning" in str(w.message) for w in caught)


def test_a_lago_error_pickles(ro):
    err = lago.LagoError("msg", code="internal", argument="x", fix="Do y.")
    back = pickle.loads(pickle.dumps(err))
    assert type(back) is lago.LagoError
    assert (str(back), back.code, back.argument, back.fix) == ("msg", "internal", "x", "Do y.")


def test_a_real_refusal_raises_a_lago_error(ro):
    with pytest.raises(lago.LagoError) as caught:
        lago.optimize(
            data=None, outcome_name="y", outcome_type="binary",
            intervention_components=["a"], intervention_lower_bounds=[0],
            intervention_upper_bounds=[1], cost_list=[[0, 1]], outcome_goal=0.5,
        )
    assert caught.value.code is None or isinstance(caught.value.code, str)


# --------------------------------------------------------------------------
# sensitivity and budget
# --------------------------------------------------------------------------
def _sweep_frame(ro, codes):
    """An R lago_sensitivity result with two runs, the second failed."""
    return ro.r(
        """function(codes) {
          df <- data.frame(value = c(1, 2), a = c(0.5, NA), rec_int_cost = c(1, NA),
                           est_outcome_goal = c(0.3, NA), status = c("ok", "error"))
          attr(df, "error_messages") <- c("2" = "It failed.")
          if (!is.null(codes)) attr(df, "error_codes") <- codes
          class(df) <- c("lago_sensitivity", "data.frame")
          df
        }"""
    )(codes)


def test_sensitivity_has_an_error_code_column(ro):
    out = _bridge.r_sensitivity_to_df(_sweep_frame(ro, ro.r('c("2" = "internal")')))
    assert list(out["error_code"]) == [None, "internal"]
    assert list(out["error_message"]) == [None, "It failed."]
    cols = list(out.columns)
    assert cols.index("error_code") == cols.index("error_message") + 1


def test_sensitivity_error_code_is_none_without_codes(ro):
    out = _bridge.r_sensitivity_to_df(_sweep_frame(ro, ro.NULL))
    assert list(out["error_code"]) == [None, None]
    # an NA code is a failed run whose error had no code
    out = _bridge.r_sensitivity_to_df(_sweep_frame(ro, ro.r('c("2" = NA_character_)')))
    assert list(out["error_code"]) == [None, None]


def test_a_real_sweep_has_the_error_code_column(ro):
    import pandas as pd

    data = pd.DataFrame(_mtcars_records(ro))
    args = _args()
    out = lago.sensitivity(
        data=data, outcome_name="mpg", outcome_type="continuous",
        intervention_components=args["intervention_components"],
        intervention_lower_bounds=args["intervention_lower_bounds"],
        intervention_upper_bounds=args["intervention_upper_bounds"],
        cost_list=args["cost_list_of_vectors"], glm_family="gaussian", link="identity",
        parameter="outcome_goal", values=[30.0, 35.0],
    )
    assert "error_code" in out.columns
    assert all(c is None for c, s in zip(out["error_code"], out["status"]) if s == "ok")


def test_budget_has_run_error_code(r_function):
    r_function(
        "lago_budget",
        'function(...) list(budget = 1, feasible = FALSE, binding = FALSE, '
        'run_error = "Every run failed.", run_error_code = "internal")',
    )
    out = lago.budget(
        data=None, outcome_name="y", outcome_type="binary", intervention_components=["a"],
        intervention_lower_bounds=[0], intervention_upper_bounds=[1], budget=1, n_grid=2,
    )
    assert out["run_error"] == "Every run failed."
    assert out["run_error_code"] == "internal"


def test_budget_run_error_code_is_none_without_an_error(r_function):
    r_function("lago_budget", "function(...) list(budget = 1, feasible = TRUE, binding = FALSE)")
    out = lago.budget(
        data=None, outcome_name="y", outcome_type="binary", intervention_components=["a"],
        intervention_lower_bounds=[0], intervention_upper_bounds=[1], budget=1, n_grid=2,
    )
    assert out["run_error"] is None
    assert out["run_error_code"] is None


# --------------------------------------------------------------------------
# MCP
# --------------------------------------------------------------------------
def test_mcp_error_payload_has_the_code_argument_and_fix(ro):
    err = lago.LagoError("Error in f() :\n  Bad budget.", code="internal", argument="budget", fix="Do y.")
    out = S._error(err, ["w"])
    # the text is as before codes, and the code is in its own fields
    assert out == {
        "error": "RRuntimeError: Bad budget.",
        "warnings": ["w"],
        "code": "internal",
        "argument": "budget",
        "fix": "Do y.",
    }
    # an error without a code, and a Python error, have no code fields
    assert "code" not in S._error(lago.LagoError("plain"))
    assert "code" not in S._error(ValueError("x"))


def test_mcp_error_result_is_structured(ro):
    out = S._error(lago.LagoError("Bad.", code="internal", fix="Do y."))
    result = S._error_result(out)
    assert result.isError is True
    assert result.structuredContent == out
    assert json.loads(result.content[0].text) == out


def test_mcp_sweep_where_every_run_failed_has_the_code():
    out = S._sweep_result({
        "runs": [{"status": "error", "error_message": "x", "error_code": "internal"}],
        "warnings": [],
    })
    assert out["code"] == "internal"


def test_mcp_tool_descriptions_name_the_fields():
    tools = asyncio.run(S.mcp.list_tools())
    docs = {t.name: t.description for t in tools}
    for name in ("optimize", "sensitivity", "budget"):
        assert "`code`" in docs[name] and "`fix`" in docs[name]
    assert "error_code" in docs["sensitivity"]
    assert "run_error_code" in docs["budget"]


def test_mcp_real_refusal_and_runs(ro):
    records = _mtcars_records(ro)
    bad = asyncio.run(S.mcp.call_tool(
        "optimize", dict(data_records=records, outcome_goal=30.0,
                         **_args(intervention_lower_bounds=[10.0, 0.0], intervention_upper_bounds=[0.0, 350.0])),
    ))
    assert bad.isError is True
    body = json.loads(bad.content[0].text)
    assert "error" in body
    assert body.get("code") is None or isinstance(body["code"], str)
    assert bad.structuredContent == body

    ok = asyncio.run(S.mcp.call_tool(
        "sensitivity", dict(data_records=records, parameter="outcome_goal", values=[30.0, 35.0], **_args()),
    ))
    from mcp.types import CallToolResult

    assert not (isinstance(ok, CallToolResult) and ok.isError)
    content = ok[0] if isinstance(ok, tuple) else ok
    runs = json.loads(content[0].text)["runs"]
    assert all("error_code" in r and r["error_code"] is None for r in runs)
