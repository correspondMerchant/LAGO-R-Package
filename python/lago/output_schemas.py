"""The output schema of each tool of the MCP server.

Each tool lists its schema as ``outputSchema``, so a client and a model know
the fields of a result before they call the tool, and the client can check
the result against it. A result that succeeds is sent as structured content
that fits the schema, with the same JSON as text. An error result, marked
with ``isError``, has the error fields instead, as the MCP clients expect,
and is not checked against the schema.

The schemas of ``check_settings`` and ``suggest_settings`` follow the shapes
of the R package in ``inst/schema/lago-result.schema.json``, without
``schema_version`` and ``kind``, and a test checks that the two agree. A
field not listed here may be added later, so the schemas allow other fields.
"""

from __future__ import annotations

_NUMBER = {"type": ["number", "null"]}
_TEXT = {"type": ["string", "null"]}
_TEXTS = {"type": "array", "items": {"type": "string"}}
_WARNINGS = {
    "type": "array",
    "items": {"type": "string"},
    "description": "The warnings of the R package, each once. Report them with the numbers.",
}
_SUMMARY = {"type": ["string", "null"], "description": "A short summary of the result in plain words."}
_R_CODE = {
    "type": "string",
    "description": "The R code that computes the same result again with the R package. It uses a data frame named data, the data of the call.",
}
_ABOUT = {
    "type": "object",
    "description": "Where the result came from: the package, its version, and the text to cite the software and the method paper.",
    "properties": {
        "package": {"const": "LAGOtrials"},
        "version": {"type": "string"},
        "cite": {
            "type": "object",
            "properties": {"software": {"type": "string"}, "method": {"type": "string"}},
            "required": ["software", "method"],
        },
    },
    "required": ["package", "version", "cite"],
}
_PLOT_NOTE = {
    "type": "string",
    "description": "With include_plot, why there is no plot, such as for an empty confidence set.",
}
_ROWS = {"type": "array", "items": {"type": "object"}}

_COLUMN = {
    "type": "object",
    "properties": {
        "name": {"type": "string"},
        "type": {"enum": ["numeric", "logical", "text"]},
        "n_missing": {"type": "integer"},
        "n_distinct": {"type": "integer"},
        "binary": {"type": "boolean"},
        "min": _NUMBER,
        "max": _NUMBER,
    },
    "required": ["name", "type", "n_missing", "n_distinct", "binary"],
}

_DESCRIPTION = {
    "n_rows": {"type": "integer"},
    "columns": {"type": "array", "items": _COLUMN},
    "warnings": _WARNINGS,
}


def _object(properties, required):
    return {"type": "object", "properties": properties, "required": required}


OUTPUT_SCHEMAS = {
    "load_data": _object(
        {"dataset_id": {"type": "string", "pattern": "^ds_[0-9a-f]{12}$"}, **_DESCRIPTION},
        ["dataset_id", "n_rows", "columns", "warnings"],
    ),
    "describe_data": _object(dict(_DESCRIPTION), ["n_rows", "columns", "warnings"]),
    "suggest_settings": _object(
        {
            "summary": _SUMMARY,
            "arguments": {
                "type": "object",
                "description": "Suggested arguments of optimize, without the costs and the goal.",
            },
            "goal_range": {
                "type": ["object", "null"],
                "properties": {
                    "observed_mean": {"type": "number"},
                    "lowest_reachable": {"type": "number"},
                    "highest_reachable": {"type": "number"},
                },
            },
            "special_columns": _TEXTS,
            "needed": _TEXTS,
            "notes": _TEXTS,
            "about": _ABOUT,
        },
        ["summary", "arguments", "goal_range", "needed", "notes"],
    ),
    "check_settings": _object(
        {
            "summary": _SUMMARY,
            "ok": {"type": "boolean"},
            "problem": {
                "type": ["object", "null"],
                "properties": {
                    "code": _TEXT,
                    "argument": _TEXT,
                    "fix": _TEXT,
                    "message": {"type": "string"},
                },
            },
            "warnings": _WARNINGS,
            "notes": _TEXTS,
            "settings": {
                "type": ["object", "null"],
                "description": "The settings optimize would use, after it fills in its defaults.",
            },
            "about": _ABOUT,
        },
        ["summary", "ok", "problem", "warnings", "notes", "settings"],
    ),
    "optimize": _object(
        {
            "rec_int": {
                "type": "array",
                "items": _NUMBER,
                "description": "The recommended value of each component, in the order of intervention_components.",
            },
            "rec_int_cost": _NUMBER,
            "est_outcome_goal": {**_NUMBER, "description": "The estimated outcome at the recommendation."},
            "effective_outcome_goal": {**_NUMBER, "description": "With a power goal, the goal used, which the power goal can raise."},
            "shrinking_method_used": {
                "type": "boolean",
                "description": "True when the goal cannot be reached within the bounds, so the recommendation falls short of it.",
            },
            "est_outcome_ci": {
                "type": "object",
                "properties": {"lower": _NUMBER, "upper": _NUMBER},
                "required": ["lower", "upper"],
            },
            "confidence_level": {"type": "number"},
            "confidence_set_size_percentage": _NUMBER,
            "confidence_set": {**_ROWS, "description": "The interventions whose interval includes the goal, one row each."},
            "summary": _SUMMARY,
            "warnings": _WARNINGS,
            "r_code": _R_CODE,
            "about": _ABOUT,
            "plot_note": _PLOT_NOTE,
            "result_id": {
                "type": "string",
                "pattern": "^res_[0-9a-f]{12}$",
                "description": "The id of this result, for sensitivity_from_result and budget_from_result.",
            },
        },
        ["rec_int", "rec_int_cost", "est_outcome_goal", "shrinking_method_used", "summary", "warnings", "result_id"],
    ),
    "sensitivity": _object(
        {
            "runs": {
                "type": "array",
                "description": "One run per swept value, with the value, the recommended value of each component, the cost and the estimated outcome.",
                "items": {
                    "type": "object",
                    "properties": {
                        "status": {"enum": ["ok", "error"]},
                        "rec_int_cost": _NUMBER,
                        "est_outcome_goal": _NUMBER,
                        "shrinking_method_used": {"type": ["boolean", "null"]},
                        "effective_outcome_goal": _NUMBER,
                        "error_message": _TEXT,
                        "error_code": _TEXT,
                    },
                    "required": ["value", "status"],
                },
            },
            "summary": _SUMMARY,
            "warnings": _WARNINGS,
            "r_code": _R_CODE,
            "about": _ABOUT,
            "plot_note": _PLOT_NOTE,
        },
        ["runs", "summary", "warnings"],
    ),
    "budget": _object(
        {
            "budget": _NUMBER,
            "feasible": {"type": "boolean", "description": "Whether any reachable intervention fits the budget."},
            "binding": {"type": "boolean", "description": "Whether a better outcome would cost more than the budget."},
            "rec_int": {"type": "array", "items": _NUMBER},
            "rec_int_cost": _NUMBER,
            "est_outcome": _NUMBER,
            "outcome_goal": _NUMBER,
            "frontier": {**_ROWS, "description": "The goals searched, with their cost and outcome."},
            "run_error": {**_TEXT, "description": "Set when every run of the search failed."},
            "run_error_code": _TEXT,
            "summary": _SUMMARY,
            "warnings": _WARNINGS,
            "r_code": _R_CODE,
            "about": _ABOUT,
            "plot_note": _PLOT_NOTE,
        },
        [
            "budget", "feasible", "binding", "rec_int", "rec_int_cost", "est_outcome",
            "outcome_goal", "frontier", "run_error", "run_error_code", "summary", "warnings",
        ],
    ),
}

# the tools that run from a result take other arguments, and give the same result
OUTPUT_SCHEMAS["sensitivity_from_result"] = OUTPUT_SCHEMAS["sensitivity"]
OUTPUT_SCHEMAS["budget_from_result"] = OUTPUT_SCHEMAS["budget"]
