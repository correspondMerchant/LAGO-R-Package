"""The output schemas of the MCP server: listed with each tool, kept in step
with the JSON Schema of the R package, and met by the structured content of
a result that succeeds. Each result the other tests get is also checked
against its schema, by a fixture in conftest.py."""
import asyncio
import json
import pathlib

import jsonschema
import pytest

pytest.importorskip("mcp")

from lago import mcp_server as S  # noqa: E402
from lago.output_schemas import OUTPUT_SCHEMAS  # noqa: E402

ROWS = [
    {"mpg": 21.0, "gear": 4, "qsec": 16.46}, {"mpg": 22.8, "gear": 4, "qsec": 18.61},
    {"mpg": 21.4, "gear": 3, "qsec": 19.44}, {"mpg": 18.7, "gear": 3, "qsec": 17.02},
    {"mpg": 14.3, "gear": 3, "qsec": 15.84}, {"mpg": 24.4, "gear": 4, "qsec": 20.0},
    {"mpg": 32.4, "gear": 4, "qsec": 19.47}, {"mpg": 30.4, "gear": 5, "qsec": 16.9},
    {"mpg": 15.8, "gear": 5, "qsec": 14.5}, {"mpg": 19.7, "gear": 5, "qsec": 15.5},
    {"mpg": 26.0, "gear": 5, "qsec": 16.7}, {"mpg": 10.4, "gear": 3, "qsec": 17.98},
]


def test_every_tool_lists_its_output_schema():
    tools = asyncio.run(S.mcp.list_tools())
    assert {t.name for t in tools} == set(OUTPUT_SCHEMAS)
    for t in tools:
        assert t.outputSchema == OUTPUT_SCHEMAS[t.name]
        assert t.outputSchema["type"] == "object"
        jsonschema.Draft202012Validator.check_schema(t.outputSchema)
        # the input schema is still strict
        assert t.inputSchema["additionalProperties"] is False


def test_the_schemas_of_check_and_suggest_follow_the_r_package():
    path = pathlib.Path(__file__).resolve().parents[2] / "inst" / "schema" / "lago-result.schema.json"
    if not path.exists():
        pytest.skip("the R package source is not beside the Python package")
    r_schema = json.loads(path.read_text())
    branches = {b["properties"]["kind"]["const"]: b for b in r_schema["oneOf"]}
    for tool, kind in (("check_settings", "lago_check"), ("suggest_settings", "lago_suggestion")):
        branch = branches[kind]
        ours = OUTPUT_SCHEMAS[tool]
        for name, prop in branch["properties"].items():
            if name == "kind":
                continue
            assert name in ours["properties"], (tool, name)
            assert ours["properties"][name].get("type") == prop.get("type"), (tool, name)
            assert ours["properties"][name].get("properties") == prop.get("properties"), (tool, name)
        assert set(branch["required"]) <= set(ours["required"]), tool
    # about has the same shape as in the R schema
    assert OUTPUT_SCHEMAS["optimize"]["properties"]["about"]["properties"] == r_schema["properties"]["about"]["properties"]


def test_a_result_that_succeeds_is_structured_content_that_fits_its_schema():
    async def go():
        loaded = await S.mcp.call_tool("load_data", {"data_records": ROWS})
        assert not loaded.isError
        jsonschema.validate(loaded.structuredContent, OUTPUT_SCHEMAS["load_data"])
        # the text is the same JSON
        assert json.loads(loaded.content[0].text) == loaded.structuredContent
        return loaded.structuredContent["dataset_id"]

    dataset_id = asyncio.run(go())
    assert dataset_id.startswith("ds_")


def test_an_error_result_is_marked_and_keeps_its_error_fields():
    result = asyncio.run(S.mcp.call_tool("load_data", {}))
    assert result.isError
    assert "error" in result.structuredContent
    with pytest.raises(jsonschema.ValidationError):
        jsonschema.validate(result.structuredContent, OUTPUT_SCHEMAS["load_data"])


def test_the_schemas_refuse_a_result_without_its_fields():
    with pytest.raises(jsonschema.ValidationError):
        jsonschema.validate({"rec_int": [1.0]}, OUTPUT_SCHEMAS["optimize"])
    with pytest.raises(jsonschema.ValidationError):
        jsonschema.validate({"runs": [{"value": 1, "status": "maybe"}], "summary": None, "warnings": []},
                            OUTPUT_SCHEMAS["sensitivity"])
