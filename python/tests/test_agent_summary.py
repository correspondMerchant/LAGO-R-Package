"""Tests for the plain-language summary and the JSON result an agent can read."""
import json
import os

import pandas as pd
import pytest

if os.environ.get("LAGO_REQUIRE_R") != "1":
    pytest.importorskip("mcp.server.fastmcp", reason="mcp SDK not installed")

import lago  # noqa: E402
from lago import _bridge  # noqa: E402
from lago import mcp_server as S  # noqa: E402


def _mtcars(ro):
    with (ro.default_converter + ro.pandas2ri.converter).context():
        return ro.conversion.get_conversion().rpy2py(ro.r["mtcars"])


@pytest.fixture
def mtcars(ro):
    import rpy2.robjects.pandas2ri  # noqa: F401
    return _mtcars(ro)


BASE = dict(
    outcome_name="mpg", outcome_type="continuous",
    intervention_components=["gear", "qsec"],
    intervention_lower_bounds=[3, 14], intervention_upper_bounds=[5, 23],
    cost_list=[[0, 4], [4, 6]],
)


def test_optimize_has_a_summary(mtcars):
    res = lago.optimize(data=mtcars, outcome_goal=25, glm_family="gaussian", link="identity", **BASE)
    assert res["summary"].startswith("The cheapest intervention estimated to bring mpg to at least 25")


def test_sensitivity_keeps_its_summary(mtcars):
    df = lago.sensitivity(
        data=mtcars, outcome_goal=25, parameter="outcome_goal", values=[24, 25],
        include_confidence_set=False, **BASE,
    )
    assert df.attrs["summary"].startswith("The sweep varied outcome_goal over 2 values")


def test_budget_has_a_summary(mtcars):
    res = lago.budget(data=mtcars, budget=120, n_grid=3, **BASE)
    assert res["summary"].startswith("Within the budget of 120")


def test_a_summary_r_cannot_give_is_none(ro):
    assert _bridge.summary_text(ro.r("1")) is None


def test_mcp_results_carry_the_summary(mtcars):
    records = mtcars.reset_index(drop=True).to_dict("records")
    common = dict(
        data_records=records, outcome_name="mpg", outcome_type="continuous",
        intervention_components=["gear", "qsec"],
        intervention_lower_bounds=[3, 14], intervention_upper_bounds=[5, 23],
        cost_list_of_vectors=[[0, 4], [4, 6]],
    )
    out = S.optimize(outcome_goal=25, **common)
    assert out["summary"].startswith("The cheapest intervention")
    sweep = S.sensitivity(outcome_goal=25, parameter="outcome_goal", values=[24, 25], **common)
    assert sweep["summary"].startswith("The sweep varied")
    b = S.budget(budget=120, n_grid=3, **common)
    assert b["summary"].startswith("Within the budget of 120")


def test_the_json_of_r_follows_the_schema(ro):
    jsonschema = pytest.importorskip("jsonschema")
    schema_path = str(ro.r('system.file("schema", "lago-result.schema.json", package = "LAGOtrials")')[0])
    with open(schema_path) as f:
        schema = json.load(f)
    text = ro.r("""
      local({
        r <- suppressWarnings(LAGOtrials::lago_optimization(
          data = mtcars, outcome_name = "mpg", outcome_type = "continuous",
          glm_family = "gaussian", link = "identity",
          intervention_components = c("gear", "qsec"),
          intervention_lower_bounds = c(3, 14), intervention_upper_bounds = c(5, 23),
          cost_list_of_vectors = list(c(0, 4), c(4, 6)), outcome_goal = 25,
          confidence_set_grid_step_size = c(1, 1), quiet = TRUE))
        s <- suppressWarnings(LAGOtrials::lago_sensitivity(r, parameter = "outcome_goal", values = c(24, 60)))
        b <- suppressWarnings(LAGOtrials::lago_budget(r, budget = 120, n_grid = 3))
        c(LAGOtrials::lago_to_json(r), LAGOtrials::lago_to_json(s), LAGOtrials::lago_to_json(b))
      })
    """)
    for doc in text:
        jsonschema.validate(json.loads(str(doc)), schema)
