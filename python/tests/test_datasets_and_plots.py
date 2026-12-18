"""Tests for load_data with dataset_id, and for plots returned as images."""
import asyncio
import base64
import json
import os

import pytest

if os.environ.get("LAGO_REQUIRE_R") != "1":
    pytest.importorskip("mcp.server.fastmcp", reason="mcp SDK not installed")

from lago import mcp_server as S  # noqa: E402

PNG = b"\x89PNG\r\n\x1a\n"


def call(name, args):
    """Call a tool as a client does. Returns (payload, images, is_error)."""
    result = asyncio.run(S.mcp.call_tool(name, args))
    is_error = bool(getattr(result, "isError", False))
    content = getattr(result, "content", None)
    if content is None:
        content = result[0] if isinstance(result, tuple) else result
    text = next(c.text for c in content if getattr(c, "type", None) == "text")
    images = [base64.b64decode(c.data) for c in content if getattr(c, "type", None) == "image"]
    return json.loads(text), images, is_error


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


def test_load_data_gives_an_id_and_the_description(records):
    loaded, _, err = call("load_data", {"data_records": records})
    assert not err
    assert loaded["dataset_id"].startswith("ds_")
    described, _, _ = call("describe_data", {"data_records": records})
    assert {k: v for k, v in loaded.items() if k != "dataset_id"} == described
    again, _, _ = call("load_data", {"data_records": records})
    assert again["dataset_id"] == loaded["dataset_id"]


def test_a_dataset_id_gives_the_same_answer_as_the_rows(records):
    dataset_id = call("load_data", {"data_records": records})[0]["dataset_id"]
    by_id, _, err = call("optimize", dict(MODEL, dataset_id=dataset_id, outcome_goal=25.0))
    assert not err
    by_rows, _, _ = call("optimize", dict(MODEL, data_records=records, outcome_goal=25.0))
    # each result has an id of its own
    assert by_id.pop("result_id") != by_rows.pop("result_id")
    assert by_id == by_rows
    for name, extra in (
        ("describe_data", {}),
        ("suggest_settings", {"outcome_name": "mpg", "intervention_components": ["gear", "qsec"]}),
        ("check_settings", dict(MODEL, outcome_goal=25.0)),
        ("sensitivity", dict(MODEL, outcome_goal=25.0, parameter="outcome_goal", values=[24.0, 26.0])),
        ("budget", dict(MODEL, budget=150.0, n_grid=3)),
    ):
        out, _, err = call(name, dict(extra, dataset_id=dataset_id))
        assert not err, (name, out)


def test_an_unknown_id_or_two_ways_of_data_are_refused(records):
    out, _, err = call("optimize", dict(MODEL, dataset_id="ds_nope", outcome_goal=25.0))
    assert err and out["code"] == "dataset_unknown" and out["fix"]
    dataset_id = call("load_data", {"data_records": records})[0]["dataset_id"]
    out, _, err = call("optimize", dict(MODEL, dataset_id=dataset_id, data_records=records, outcome_goal=25.0))
    assert err and out["code"] == "data_given_twice"
    out, _, err = call("load_data", {})
    assert err and out["code"] == "data_null"


def test_the_server_keeps_only_the_datasets_used_last(records, monkeypatch):
    monkeypatch.setattr(S, "_MAX_DATASETS", 2)
    ids = [call("load_data", {"data_records": records[:n]})[0]["dataset_id"] for n in (10, 11, 12)]
    assert ids[0] not in S._DATASETS
    assert ids[1] in S._DATASETS and ids[2] in S._DATASETS


def test_include_plot_returns_a_png_beside_the_json(records):
    out, images, err = call("optimize", dict(MODEL, data_records=records, outcome_goal=25.0, include_plot=True))
    assert not err
    assert len(images) == 1 and images[0].startswith(PNG)
    assert "_plot_png" not in out and out["summary"]
    _, none, _ = call("optimize", dict(MODEL, data_records=records, outcome_goal=25.0))
    assert none == []
    _, images, err = call("sensitivity", dict(MODEL, data_records=records, outcome_goal=25.0,
                                              parameter="outcome_goal", values=[24.0, 26.0], include_plot=True))
    assert not err and images[0].startswith(PNG)
    _, images, err = call("budget", dict(MODEL, data_records=records, budget=150.0, n_grid=3, include_plot=True))
    assert not err and images[0].startswith(PNG)


def test_nothing_to_plot_gives_a_note_instead_of_an_image():
    rows = [{"x": x / 10, "y": 2 + 3 * x / 10 + (0.1 if x % 2 else -0.1)} for x in range(30)]
    out, images, err = call("optimize", {
        "data_records": rows, "outcome_name": "y", "outcome_type": "continuous",
        "intervention_components": ["x"], "intervention_lower_bounds": [0.0],
        "intervention_upper_bounds": [3.0], "cost_list_of_vectors": [[0.0, 1.0]],
        "outcome_goal": 5.0, "include_plot": True,
    })
    assert not err
    assert images == []
    assert "plot" in out["plot_note"].lower()
