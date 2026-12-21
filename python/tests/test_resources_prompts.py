"""The tool annotations, the prompts and the resources of the MCP server."""
import asyncio
import json
import os

import pytest

# The MCP server needs the optional `mcp` package. It is skipped without it, but
# not in CI (LAGO_REQUIRE_R=1), where it must be there.
if os.environ.get("LAGO_REQUIRE_R") != "1":
    pytest.importorskip("mcp", reason="the MCP server tests need the `mcp` package")

from lago import mcp_server as S  # noqa: E402


def test_every_tool_has_a_title_and_only_reads():
    tools = asyncio.run(S.mcp.list_tools())
    assert {t.name for t in tools} == set(S._TOOL_TITLES)
    for t in tools:
        a = t.annotations
        assert a.title == S._TOOL_TITLES[t.name]
        assert (a.readOnlyHint, a.idempotentHint, a.openWorldHint) == (True, True, False)
        if "title" in type(t).model_fields:
            assert t.title == a.title


def test_the_prompts_take_their_arguments_and_name_the_tools():
    prompts = {p.name: p for p in asyncio.run(S.mcp.list_prompts())}
    assert set(prompts) == {"design_next_stage", "check_my_settings", "explore_result"}
    assert {a.name: a.required for a in prompts["explore_result"].arguments} == {"result_id": True, "question": False}
    for p in prompts.values():
        assert p.description
        assert all(a.description for a in p.arguments)

    def text(name, arguments=None):
        return asyncio.run(S.mcp.get_prompt(name, arguments or {})).messages[0].content.text

    design = text("design_next_stage", {"data": "/data/trial.csv", "goal": "a success rate of 0.8"})
    assert "Data: /data/trial.csv." in design
    assert "Goal: a success rate of 0.8." in design
    assert "check it with me" in design
    for tool in ("load_data", "check_settings", "optimize", "sensitivity_from_result", "budget_from_result"):
        assert tool in design
    assert "Do not run optimize." in text("check_my_settings")
    assert "result_id res_0123456789ab" in text("explore_result", {"result_id": "res_0123456789ab"})


def test_the_resources_are_listed():
    uris = [str(r.uri) for r in asyncio.run(S.mcp.list_resources())]
    assert uris == (
        ["lago://examples"]
        + [f"lago://examples/{name}" for name in S._EXAMPLES]
        + [f"lago://help/{topic}" for topic in S._HELP_TOPICS]
        + ["lago://error-codes"]
    )


def _read(uri):
    (content,) = asyncio.run(S.mcp.read_resource(uri))
    return content.content


def test_the_examples_resource_lists_every_example_dataset_of_the_package(ro):
    items = ro.r('utils::data(package = "LAGOtrials", lib.loc = dirname(find.package("LAGOtrials")))$results[, "Item"]')
    in_r = [str(v) for v in items]
    assert list(S._EXAMPLES) == in_r
    examples = json.loads(_read("lago://examples"))
    assert [e["name"] for e in examples] == in_r
    bb = examples[0]
    assert (bb["n_rows"], bb["n_columns"]) == (6124, 21)
    assert "coaching_updt" in bb["columns"]
    assert bb["uri"] == "lago://examples/BB_data"
    assert bb["load"] == {"tool": "load_data", "arguments": {"example": "BB_data"}}


def test_an_example_resource_gives_its_help_and_first_rows(ro):
    text = _read("lago://examples/BB_data")
    assert text.startswith('Example dataset BB_data of the LAGOtrials R package. To use it, call load_data with example="BB_data"')
    assert "BetterBirth" in text
    rows = text.split("Its first 10 rows, as CSV:\n\n")[1].strip().splitlines()
    assert len(rows) == 11
    assert rows[0].startswith('"coaching_updt"')


def test_the_help_and_error_code_resources(ro):
    help_text = _read("lago://help/lago_budget")
    assert help_text.startswith("Budget-constrained LAGO optimization")
    assert "Usage:" in help_text
    # plain quotes, not the curly quotes of a UTF-8 console
    assert "\u2018" not in help_text
    codes = json.loads(_read("lago://error-codes"))
    assert {"code": "result_unknown"}.items() <= next(c for c in codes if c["code"] == "result_unknown").items()
    assert all(set(c) == {"code", "description"} for c in codes)


def test_a_resource_the_worker_cannot_read_is_an_error(monkeypatch):
    monkeypatch.setattr(S, "_RESOURCE_TEXT", {})
    monkeypatch.setattr(S._WORKER, "call", lambda name, kwargs: {"error": "no resource of kind x"})
    with pytest.raises(RuntimeError, match="no resource of kind x"):
        S._read_resource("x")
    monkeypatch.setattr(S._WORKER, "call", lambda name, kwargs: None)
    with pytest.raises(RuntimeError, match="the R worker gave no text"):
        S._read_resource("x")


def test_load_data_loads_an_example_dataset(ro):
    out = asyncio.run(S.mcp.call_tool("load_data", {"example": "main_pulesa_data"}))
    loaded = out.structuredContent
    assert loaded["dataset_id"].startswith("ds_")
    assert loaded["n_rows"] == 192
    df = S._dataset(loaded["dataset_id"])
    assert list(df.columns)[:2] == ["Clinic", "Period"]


def test_load_data_refuses_an_example_with_other_data_or_an_unknown_name():
    out = S.load_data(example="BB_data", data_records=[{"y": 1}])
    assert out["code"] == "data_given_twice"
    assert out["argument"] == "example"
    out = S.load_data(example="mtcars")
    assert out["code"] == "argument_invalid"
    assert "BB_data, BB_proportions, main_pulesa_data, new_pulesa_data." in out["error"]
    res = asyncio.run(S.mcp.call_tool("load_data", {"example": "mtcars"}))
    assert res.isError
    assert json.loads(res.content[0].text)["code"] == "argument_invalid"
