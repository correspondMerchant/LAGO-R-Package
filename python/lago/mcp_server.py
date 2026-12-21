"""MCP (Model Context Protocol) server exposing LAGOtrials as callable tools.

This server lets any MCP-aware agent run LAGO optimizations without writing any
code. It is a thin front end over the existing :mod:`lago` Python wrapper (which
itself bridges to the ``LAGOtrials`` R package via rpy2), so it performs NO LAGO
math of its own and adds ZERO impact to the R package: everything lives under
``python/``.

Because it reuses :mod:`lago`, this server EMBEDS R via rpy2. A working R
installation and the ``LAGOtrials`` R package are REQUIRED at runtime. It is not
an R-free install. See ``python/README.md``.

Tools exposed
-------------
``describe_data`` -> the columns of a dataset, to choose the arguments from
``suggest_settings`` -> :func:`lago.suggest_settings` (starting arguments from the data)
``check_settings`` -> :func:`lago.check_settings` (check the optimize arguments, fast)
``optimize``      -> :func:`lago.optimize`   (a single LAGO optimization)
``sensitivity``   -> :func:`lago.sensitivity` (sweep one input, report the move)
``budget``        -> :func:`lago.budget`      (the best outcome a budget buys)

The model tools take the model arguments of ``lago_optimization()``:
``optimize`` takes all of them, ``sensitivity`` all but the confidence set ones,
which it does not compute, and ``budget`` all but the goals, which it sweeps,
the confidence set and the previous stage. The columns the
package reads by a fixed name (``group``, ``center``, ``period``, and for
center level data ``proportion`` and ``center_sample_size``) can be built from
columns the caller names, as ``lago_app()`` does.

Every result has a ``warnings`` list with the warnings of the R package, such as
a recommendation for a center outside the centers in the data, so an agent can
pass them on instead of reporting a number without its caveats. A tool that
fails returns ``{"error": "...", "warnings": [...]}`` as a tool result marked
as an error (``isError`` true), as text and as structured content. When R
refused the inputs, the payload also has ``code`` (a stable name of the
problem, listed by R's ``lago_error_codes()``), and when R gives them
``argument`` (the argument to change) and ``fix`` (one sentence on how to fix
it). An error result also holds the warnings R gave before it
failed, an argument that does not fit the tool, such as one of the wrong
type or one the tool does not take, and a call to a tool the server does not
have.

JSON has no NaN or Infinity. The MCP SDK turns a NaN or an Infinity into null
before a tool sees it, so the server cannot tell it from null. For an optional
argument, null means the argument was not given, and the default is used. A
null where a value is needed is an error, and its message says that a NaN or an
Infinity would have become null, in case the client sent one. So does the
error R gives when neither goal is given, when the call sent a goal as null,
and so does the message of each sensitivity run that failed for that reason.

Deliberately NOT exposed
------------------------
``visualize_cost`` and ``lago_app`` open interactive browser apps and BLOCK
until the user closes them, which is a poor fit for an autonomous tool call.
``lago_report`` writes an HTML file to disk as a side effect. None of them maps
cleanly onto a request/response tool, so they are intentionally left out.

Run it
------
``python -m lago.mcp_server`` (or the ``lago-mcp`` console script). FastMCP's
``run()`` uses the stdio transport by default, so an MCP client launches this as
a subprocess and speaks JSON-RPC over stdin/stdout.
"""

from __future__ import annotations

import collections
import contextvars
import functools
import json
import math
from typing import Annotated, Any, Literal

import anyio

from mcp.server.fastmcp import Context, FastMCP
from pydantic import Field

import lago
from lago import _bridge
from lago._bridge import collect_warnings

INSTRUCTIONS = """\
Tools for LAGO (Learn-As-you-GO) adaptive trials, from the LAGOtrials R package.
They fit an outcome model to the data of the stages so far and recommend the
cheapest intervention package for the next stage that is expected to reach an
outcome goal or a power goal.

How to use them well:
1. Call load_data once with the data, and pass the `dataset_id` it returns to
   every later tool instead of the rows. To try the tools without data of
   your own, call load_data with `example`, one of the example datasets the
   resource lago://examples lists. Then call describe_data, and
   suggest_settings for starting arguments:
   bounds from the data, grid steps, and the range of goals the model can
   reach. Choose the outcome, the components and their bounds, and any center
   characteristic value, from what they report. A value outside the data is
   an extrapolation. Ask the user for the costs and the goal.
2. Call check_settings with the arguments you plan to give optimize. It is
   fast, and returns the first problem with a `code` and a `fix`. Fix it and
   check again until `ok` is true.
3. Call optimize for the recommendation. Use sensitivity to show how it moves
   when one input changes, and budget to find the best outcome a budget buys.
   optimize returns a `result_id`: give it to sensitivity_from_result or
   budget_from_result to run from that result without sending the data and
   the arguments again.
4. Report every entry of `warnings` together with the numbers. They are the
   package's own caveats, such as a model component with no clear effect or a
   recommendation outside the data. Do not report a number without them.
5. On the logit link, a binary outcome's estimated outcome and interval are
   probabilities, and the interval is cut off at 0 and 1. An interval from 0
   to 1 means the data cannot pin the outcome down there. On the identity
   link the estimate can leave 0 to 1, and the warnings say so.
6. `shrinking_method_used: true` means the goal cannot be reached within the
   bounds, and the recommendation falls short of it. Say so.
7. The results of optimize, sensitivity and budget have `r_code`, the R code
   that computes them again, and `about`, the package version and how to cite
   it. Give both to the user with the numbers, so they can run the analysis
   themselves and cite it.
"""

class _StrictFastMCP(FastMCP):
    """FastMCP that checks the arguments of its tools before it runs them.

    FastMCP drops an argument a tool does not take without a word, and reports
    an argument of the wrong type as plain text. Here both are an error result
    with the JSON payload every other error has, and each tool's schema says
    that no other argument is allowed. A call to a tool the server does not
    have gets the same error result. Only the public `call_tool` and
    `list_tools` methods are overridden, so no private part of the SDK is used.
    """

    def __init__(self, *args, **kwargs):
        super().__init__(*args, **kwargs)
        # tool name -> pydantic model of its arguments, filled by strict_tool()
        self._strict_models = {}

    def strict_tool(self, fn, run, title):
        """Register `run` as the tool `fn.__name__`, checked against `fn`'s signature.

        Every tool only reads: it changes nothing outside the server, gives the
        same answer to the same call, and reaches no network. The annotations
        say so, so a client may let the tools run without asking each time.
        """
        from mcp.types import ToolAnnotations

        annotations = ToolAnnotations(title=title, readOnlyHint=True, idempotentHint=True, openWorldHint=False)
        self.tool(name=fn.__name__, annotations=annotations)(run)
        self._strict_models[fn.__name__] = _argument_model(fn)

    async def list_tools(self):
        from .output_schemas import OUTPUT_SCHEMAS

        tools = await super().list_tools()
        for t in tools:
            if t.name in self._strict_models:
                t.inputSchema = {**t.inputSchema, "additionalProperties": False}
            # the title at the top level too, where MCP 2025-06-18 puts it
            # (a version of the SDK before 1.10 has no field for it)
            if t.annotations is not None and t.annotations.title and "title" in type(t).model_fields:
                t.title = t.annotations.title
            # the fields of a result that succeeds, see output_schemas.py
            if t.name in OUTPUT_SCHEMAS:
                t.outputSchema = OUTPUT_SCHEMAS[t.name]
        return tools

    async def call_tool(self, name, arguments):
        model = self._strict_models.get(name)
        if model is None:
            # FastMCP answers an unknown tool with plain text, so it gets the
            # JSON error result of every other error here
            known = [t.name for t in await super().list_tools()]
            if name not in known:
                return _error_result(_error(_Refusal(
                    "unknown_tool",
                    f"`{name}` is not a tool of this server. Its tools are {', '.join(known)}.",
                    None, "Call one of the tools the server lists.",
                )))
        else:
            from pydantic import ValidationError

            refused = _refuse_booleans(arguments or {})
            if refused:
                return _error_result(_error(_Refusal(
                    "argument_invalid", refused[1], refused[0], "Send a label, a number or a weight, not true or false.",
                )))
            try:
                model.model_validate(_parse_json_strings(model, arguments or {}))
            except ValidationError as exc:
                return _error_result(_error(_Refusal(
                    "argument_invalid", _validation_message(exc, name), _first_location(exc),
                    "Send only the arguments the tool lists, with the types its schema gives.",
                )))
        # the goals sent as null, which a NaN or an Infinity becomes, so an
        # error about missing goals can say so
        token = _null_goals.set([g for g in ("outcome_goal", "power_goal") if g in (arguments or {}) and arguments[g] is None])
        try:
            return await super().call_tool(name, arguments)
        finally:
            _null_goals.reset(token)


# The goals the current tool call sent as null. FastMCP runs the tool in the
# task of call_tool(), so the tool sees the value call_tool() set.
_null_goals: contextvars.ContextVar = contextvars.ContextVar("lago_null_goals", default=[])

# The arguments that name one center or one period, where pydantic would read
# JSON true as 1 and false as 0
_LABEL_ARGUMENTS = ("center_effects_optimization_values", "time_effect_optimization_value")


def _refuse_booleans(arguments):
    """The argument and the error message for a center, a period or a weight sent as true or false, else None."""
    for name in _LABEL_ARGUMENTS:
        if isinstance(arguments.get(name), bool):
            return name, (
                f"`{name}` must be a label or a number, not {json.dumps(arguments[name])}. "
                "Give the center or the period as it is written in its column."
            )
    # pydantic would read true as the weight 1 and false as 0
    weights = arguments.get("center_weights_for_outcome_goal")
    given = weights.values() if isinstance(weights, dict) else weights if isinstance(weights, list) else []
    flag = next((w for w in given if isinstance(w, bool)), None)
    if flag is not None:
        return "center_weights_for_outcome_goal", (
            f"`center_weights_for_outcome_goal` must hold numbers, not {json.dumps(flag)}. "
            "Give one weight per center, such as 0.25."
        )
    return None


def _null_goal_text(message):
    """The message with the NaN hint added, when it is about missing goals and a goal was sent as null."""
    nulls = _null_goals.get()
    if nulls and isinstance(message, str) and "'outcome_goal' and 'power_goal' are NULL" in message:
        sent = " and ".join(f"`{g}`" for g in nulls)
        message += (
            f" The call sent {sent} as null. If you sent NaN or Infinity, note that JSON has no NaN "
            "or Infinity, and the server reads them as null."
        )
    return message


def _null_goal_hint(out):
    """Add the NaN hint to an error about missing goals when a goal was sent as null."""
    return dict(out, error=_null_goal_text(out["error"]))


def _sweep_result(out):
    """A sensitivity result with the NaN hint in the messages of its failed runs.

    When every run failed, the sweep has no result to report, so it is an
    error payload that gives the message of the first run and keeps the runs.
    """
    runs = [dict(r, error_message=_null_goal_text(r.get("error_message"))) for r in out["runs"]]
    out = dict(out, runs=runs)
    if runs and all(r.get("status") == "error" for r in runs):
        failed = {
            "error": "RuntimeError: every run of the sweep failed. The first run failed with: "
            + str(runs[0].get("error_message")),
            "warnings": out.get("warnings", []),
            "runs": runs,
        }
        # the code of the error of the first run, as a refusal has
        if runs[0].get("error_code") is not None:
            failed["code"] = runs[0]["error_code"]
        return failed
    return out


def _argument_model(fn):
    """A pydantic model of `fn`'s arguments that refuses any other argument."""
    import inspect

    from pydantic import ConfigDict, create_model

    fields = {}
    for name, param in inspect.signature(fn).parameters.items():
        annotation = Any if param.annotation is inspect.Parameter.empty else param.annotation
        default = ... if param.default is inspect.Parameter.empty else param.default
        fields[name] = (annotation, default)
    return create_model(f"{fn.__name__}Arguments", __config__=ConfigDict(extra="forbid"), **fields)


def _parse_json_strings(model, arguments):
    """Read a list or object sent as JSON text, as FastMCP does, before checking it."""
    out = dict(arguments)
    for name, value in arguments.items():
        field = model.model_fields.get(name)
        if field is None or not isinstance(value, str) or field.annotation is str:
            continue
        try:
            parsed = json.loads(value)
        except ValueError:
            continue
        if isinstance(parsed, (list, dict)):
            out[name] = parsed
    return out


mcp = _StrictFastMCP("lago", instructions=INSTRUCTIONS)


# --------------------------------------------------------------------------
# Shared helpers
# --------------------------------------------------------------------------
# The datasets load_data() keeps, by id, in the server process. The oldest
# goes when a new one would make more than _MAX_DATASETS.
_DATASETS: "collections.OrderedDict[str, Any]" = collections.OrderedDict()
_MAX_DATASETS = 20
# the example datasets of the R package, as utils::data(package = "LAGOtrials")
# lists them
_Example = Literal["BB_data", "BB_proportions", "main_pulesa_data", "new_pulesa_data"]
_EXAMPLES = _Example.__args__


def _dataset(dataset_id):
    """The DataFrame kept under ``dataset_id``, or a refusal naming the ids kept."""
    if dataset_id not in _DATASETS:
        kept = ", ".join(_DATASETS) or "none"
        raise _Refusal(
            "dataset_unknown",
            f"`dataset_id` {dataset_id!r} is not a dataset this server keeps. It keeps: {kept}.",
            "dataset_id", "Call load_data again and use the dataset_id it returns.",
        )
    _DATASETS.move_to_end(dataset_id)
    return _DATASETS[dataset_id]


def _resolve_data(data_csv, data_records, dataset_id=None):
    """Return a pandas DataFrame from EXACTLY ONE of the data inputs.

    Exactly one of ``data_csv`` (a path to a CSV file), ``data_records`` (a
    list of row dicts) or ``dataset_id`` (from load_data) must be supplied;
    giving more or none raises a clear error naming the problem. The server
    swaps a ``dataset_id`` for its DataFrame before the R worker runs the
    tool, so the worker gets the DataFrame as ``data_records``.
    """
    import pandas as pd

    if isinstance(data_records, pd.DataFrame) and data_csv is None and dataset_id is None:
        return data_records.copy()
    given = [
        name
        for name, val in (("data_csv", data_csv), ("data_records", data_records), ("dataset_id", dataset_id))
        if val is not None
    ]
    if not given:
        raise _Refusal(
            "data_null",
            "provide exactly one of `data_csv` (a path to a CSV file), "
            "`data_records` (a list of row dicts) or `dataset_id` (from load_data); none was given.",
            "data_records", "Give dataset_id from load_data, data_records, a list of row dicts, or data_csv, a path to a CSV file.",
        )
    if len(given) > 1:
        raise _Refusal(
            "data_given_twice",
            "provide exactly one of `data_csv`, `data_records` or `dataset_id`; "
            + " and ".join(f"`{g}`" for g in given) + " were given.",
            given[0], "Give the data one way only.",
        )
    if dataset_id is not None:
        return _dataset(dataset_id).copy()
    if data_csv is not None:
        return pd.read_csv(data_csv)
    if not isinstance(data_records, list) or not data_records:
        raise _Refusal(
            "data_empty", "`data_records` must be a non-empty list of row dicts.",
            "data_records", "Give data_records as a list with one dict per row.",
        )
    return pd.DataFrame.from_records(data_records)


def _column(df, name, role):
    if name not in df.columns:
        raise _Refusal(
            "column_not_found", f"the {role} column {name!r} is not a column of the data.",
            f"{role}_column" if role in ("group", "center", "period", "successes", "proportion", "total", "weights") else None,
            "Name a column of the data, as describe_data lists them.",
        )
    return df[name]


def _arm(arm, name, treatment_value):
    """The group column the package reads: "treatment" or "control" per row.

    A number and a text value are compared as the column holds them, so a
    treatment value of 1 matches a column of 1s whether it arrives as 1, 1.0 or
    "1". A row with no arm is refused, as R refuses it.
    """
    import numpy as np
    import pandas as pd

    if treatment_value is None:
        raise _Refusal(
            "treatment_value_missing", "`group_column` needs `treatment_value`, the value that marks treated rows.",
            "treatment_value", "Give treatment_value, the value of the group column that marks treated rows.",
        )
    missing = int(arm.isna().sum())
    if missing:
        raise _Refusal(
            "group_values_invalid",
            f"the group column {name!r} has {missing} rows with no value. Give every row an arm, or leave those rows out.",
            "group_column", "Give every row an arm, or leave the rows with no arm out of the data.",
        )
    if pd.api.types.is_bool_dtype(arm):
        # JSON true arrives as 1.0 through the schema, and a CSV gives TRUE
        text = str(treatment_value).strip().lower()
        if text not in ("true", "false", "1", "0", "1.0", "0.0"):
            raise _Refusal(
                "group_values_invalid",
                f"`treatment_value` {treatment_value!r} is not true or false, while the group column {name!r} holds true and false.",
                "treatment_value", "Set treatment_value to true or false.",
            )
        treated = arm == (text in ("true", "1", "1.0"))
    elif pd.api.types.is_numeric_dtype(arm):
        try:
            treated = arm.astype(float) == float(treatment_value)
        except (TypeError, ValueError):
            raise _Refusal(
                "group_values_invalid",
                f"`treatment_value` {treatment_value!r} is not a number, while the group column {name!r} holds numbers.",
                "treatment_value", "Set treatment_value to the number that marks treated rows.",
            ) from None
    else:
        wanted = {str(treatment_value)}
        if isinstance(treatment_value, float) and treatment_value.is_integer():
            wanted.add(str(int(treatment_value)))
        treated = arm.astype(str).isin(wanted)
    values = sorted({str(v) for v in arm.unique()})
    if not treated.any():
        raise _Refusal(
            "group_values_invalid",
            f"`treatment_value` {treatment_value!r} is not a value of the group column {name!r}, whose values are {', '.join(values[:10])}.",
            "treatment_value", "Set treatment_value to one of the values of the group column.",
        )
    if treated.all():
        raise _Refusal(
            "group_arm_empty",
            f"every row of the group column {name!r} has the treatment value, so there is no control arm.",
            "treatment_value", "Check treatment_value, or add the control rows to the data.",
        )
    return pd.Series(np.where(treated, "treatment", "control"), index=arm.index)


def _prepare_data(df, p):
    """Build the columns the package reads by a fixed name, from named columns.

    Returns the data and the outcome name to use. A column the package reads is
    only replaced when the caller names a different column for it.
    """
    import pandas as pd

    df = df.copy()
    outcome_name = p["outcome_name"]
    if p.get("group_column"):
        df["group"] = _arm(_column(df, p["group_column"], "group"), p["group_column"], p.get("treatment_value"))
    # copied as they are, so R orders numbered centers and periods as numbers,
    # as it does for a column already named center or period. A pandas
    # Categorical would reach R as text, ordering 10 before 2.
    if p.get("center_column") and p["center_column"] != "center":
        df["center"] = _column(df, p["center_column"], "center").to_numpy()
    if p.get("period_column") and p["period_column"] != "period":
        df["period"] = _column(df, p["period_column"], "period").to_numpy()
    # an interaction term "a:b" is the product of its two components
    for term in p.get("intervention_components") or []:
        parts = term.split(":")
        if len(parts) > 1 and term not in df.columns and all(c in df.columns for c in parts):
            product = df[parts[0]].astype(float)
            for c in parts[1:]:
                product = product * df[c].astype(float)
            df[term] = product
    center_level_columns = [n for n in ("successes_column", "proportion_column", "total_column") if p.get(n)]
    if center_level_columns and p.get("input_data_structure") != "center_level":
        raise _Refusal(
            "center_level_columns_without_structure",
            f"{', '.join('`' + n + '`' for n in center_level_columns)} describe center level data. "
            'Also give `input_data_structure="center_level"`.',
            "input_data_structure", 'Set input_data_structure to "center_level".',
        )
    if p.get("input_data_structure") == "center_level":
        total = p.get("total_column")
        if p.get("successes_column"):
            if not total:
                raise _Refusal(
                    "total_column_missing", "`successes_column` needs `total_column`, the number of patients of each row.",
                    "total_column", "Give total_column, the column with the number of patients of each row.",
                )
            df["proportion"] = _column(df, p["successes_column"], "successes") / _column(df, total, "total")
        else:
            # without either column, the outcome named is the proportion
            share = p.get("proportion_column") or outcome_name
            if share != "proportion":
                df["proportion"] = _column(df, share, "proportion")
        if total and total != "center_sample_size":
            df["center_sample_size"] = _column(df, total, "total")
        outcome_name = "proportion"
    return df, outcome_name


def _model_kwargs(p, df):
    """The lago_optimization() arguments of a tool call, from its parameters.

    An argument left at None keeps the package default. Exactly one of the cost
    list and the unit costs must be given.
    """
    import numpy as np

    if (p.get("cost_list_of_vectors") is None) == (p.get("unit_costs") is None):
        neither = p.get("cost_list_of_vectors") is None
        raise _Refusal(
            "costs_missing" if neither else "costs_given_twice",
            "give exactly one of `cost_list_of_vectors` or `unit_costs`.",
            "cost_list_of_vectors",
            "Ask the user for the costs, and give them as cost_list_of_vectors or unit_costs." if neither
            else "Drop one of cost_list_of_vectors and unit_costs.",
        )
    # a JSON NaN or Infinity would otherwise reach R as an unclear error
    for name in ("intervention_lower_bounds", "intervention_upper_bounds", "unit_costs", "cost_list_of_vectors",
                 "outcome_goal", "power_goal", "budget"):
        value = p.get(name)
        flat = [x for v in value for x in (v if isinstance(v, (list, tuple)) else [v])] if isinstance(value, (list, tuple)) else [value]
        if any(isinstance(x, float) and not math.isfinite(x) for x in flat if x is not None):
            raise _Refusal(
                "value_not_finite", f"`{name}` must hold finite numbers, with no NaN or Infinity.",
                name, f"Give {name} as finite numbers.",
            )
    names = [
        "outcome_goal_intention", "input_data_structure", "power_goal", "num_centers_in_next_stage",
        "patients_per_center_in_next_stage", "power_goal_approach", "icc", "power_goal_cluster_id",
        "unit_costs", "default_cost_fxn_type", "unit_cost_doses", "center_characteristics",
        "center_characteristics_optimization_values", "additional_covariates", "include_center_effects",
        "center_effects_optimization_values", "center_weights_for_outcome_goal", "include_time_effects",
        "time_effect_optimization_value", "include_interaction_terms", "main_components",
        "optimization_method", "optimization_grid_search_step_size", "prev_recommended_interventions",
    ]
    extra = {n: p[n] for n in names if p.get(n) is not None}
    center = extra.get("center_effects_optimization_values")
    if isinstance(center, (int, float)) and not isinstance(center, bool):
        # a center is named by its label, which is text in R, and R writes a
        # number such as 2 as "2", with up to 15 significant digits
        extra["center_effects_optimization_values"] = format(center, ".15g")
    for n in ("glm_family", "link"):
        if p.get(n) not in (None, "default"):
            extra[n] = p[n]
    if p.get("weights_column"):
        name = p["weights_column"]
        column = _column(df, name, "weights")
        # a missing weight stays missing, and R leaves its row out of the fit
        missing = [v is None or (isinstance(v, float) and v != v) for v in column]
        # true and false are not weights, though float() reads them as 1 and 0
        bad = [v for v, m in zip(column, missing) if not m and (isinstance(v, (bool, np.bool_)) or not _is_number(v))]
        if bad:
            raise _Refusal(
                "not_numeric", f"the weights column {name!r} must hold numbers, and it holds {bad[0]!r}.",
                "weights_column", "Use a weights column that holds numbers, with an empty cell for a missing weight.",
            )
        # None reaches R as NA, where NaN would stay NaN
        extra["weights"] = [None if m else float(v) for v, m in zip(column, missing)]
    return extra


def _is_number(v):
    """True when float() can read the value."""
    try:
        float(v)
    except (TypeError, ValueError):
        return False
    return True


class _Refusal(ValueError):
    """A refusal of the server itself, before R runs, with the fields of a LAGO error.

    Its code is one of ``lago_error_codes()`` in R, so an agent reads every
    refusal the same way.
    """

    def __init__(self, code, message, argument=None, fix=None):
        super().__init__(message)
        self.code = code
        self.argument = argument
        self.fix = fix


def _error(exc: Exception, warned=None) -> dict:
    """A clean one-line error payload (never a raw rpy2 traceback dump)."""
    lines = [ln.strip() for ln in str(exc).strip().splitlines() if ln.strip()]
    # An R error starts with a line naming the call, such as "Error in
    # (function (data, ...) :", and gives its message on the lines after it.
    # Keep the message, joined into one line, so the agent can act on it.
    if len(lines) > 1 and lines[0].startswith("Error in ") and lines[0].endswith(":"):
        lines = lines[1:]
    message = " ".join(lines) if lines else str(exc)
    # a LagoError is named RRuntimeError here, as before it had codes, so the
    # text of an error stays the same and the code is in its own fields
    name = {"LagoError": "RRuntimeError", "_Refusal": "ValueError"}.get(type(exc).__name__, type(exc).__name__)
    # every result has a warnings list, an error before R is reached too
    out = {"error": "{}: {}".format(name, message), "warnings": list(warned or [])}
    # a refusal of the R package also says what is wrong, which argument to
    # change and how, so an agent can act without reading the message
    for field in ("code", "argument", "fix"):
        value = getattr(exc, field, None) if type(exc).__name__ in ("LagoError", "_Refusal") else None
        if value is not None:
            out[field] = value
    return out


def _finite(x):
    """Coerce to a JSON-safe float: NaN/Inf become None.

    Strict JSON (RFC 8259) has no NaN/Infinity tokens, and the MCP serializer
    would emit invalid JSON for them. The DataFrame paths below already map
    non-finite values to null via _records. This keeps the scalar fields
    consistent so a pathological R result can never produce invalid JSON.
    """
    if x is None:
        return None
    f = float(x)
    return f if math.isfinite(f) else None


def _json_value(v):
    """A table cell as a JSON-safe Python value, numbers at full precision."""
    import numpy as np
    import pandas as pd

    if isinstance(v, np.generic):
        v = v.item()
    if isinstance(v, float):
        return _finite(v)
    if v is None or isinstance(v, (bool, int, str)):
        return v
    # pandas.NA or NaT for a missing cell, and text for anything else
    return None if pd.isna(v) else str(v)


def _records(df):
    """A pandas DataFrame as a list of row dicts of plain Python values.

    ``DataFrame.to_json()`` rounds every number to 10 decimal places by
    default, so a cost in small units became 0. This keeps every digit, as
    the fields of ``optimize`` do.
    """
    return [{str(k): _json_value(v) for k, v in row.items()} for row in df.to_dict(orient="records")]


# The model arguments every model tool takes, explained once for the agent.
MODEL_ARGS_DOC = """
    Data: EXACTLY ONE of `dataset_id` (from load_data, best when you call
    more than one tool), `data_csv` (a path to a CSV file the server reads)
    or `data_records` (a list of row dicts, one per row).
{plot}
    Costs: EXACTLY ONE of `cost_list_of_vectors` (one list of polynomial
    coefficients per component, [c0, c1, ...] for c0 + c1 x + ...) or
    `unit_costs` (one cost per unit per component) with
    `default_cost_fxn_type` ("linear" or "cubic", the package default) and,
    for a cubic cost, optionally `unit_cost_doses`.

    Columns the package reads by name can be built from your columns:
    {group}`center_column`
    (for center effects), `period_column` (for time effects), and for center
    level data (`input_data_structure="center_level"`, one row per center and
    period, binary outcome) `successes_column` or `proportion_column` with
    `total_column`. Without either, `outcome_name` is the proportion column. `weights_column` names a column of glm() weights.

    Model: `glm_family` and `link` ("logit" or "identity"),
    `center_characteristics` with `center_characteristics_optimization_values`,
    `additional_covariates`, `include_center_effects` with either
    `center_effects_optimization_values` (one center to plan for, by its
    label or number) or
    `center_weights_for_outcome_goal` (one weight per center, summing to 1,
    best as an object such as {{"north": 0.6, "south": 0.4}}, which is
    matched to the centers by name. A list is matched to the centers in the
    order R sorts them: numbers from small to large, and text in the sort
    order of R's locale, which can differ from a plain sort of the
    characters), `include_time_effects` with
    `time_effect_optimization_value` (one period, by its number or its label),
    and `include_interaction_terms` with the
    products listed in `intervention_components` as "a:b" and the mains in
    `main_components`. The server builds the column of a product "a:b" from
    the columns a and b when the data has none. Optimizer: `optimization_method` ("numerical" or
    "grid_search") with `optimization_grid_search_step_size`.{shrink}

    An argument the tool does not take is an error. JSON has no NaN or
    Infinity, and the server reads them as null, which for an optional
    argument means not given.
"""


# what an error result says beyond its text, in each tool's description
REFUSAL_DOC = (
    "When R refused the inputs, the error result also has `code` (a stable "
    "name of the problem, such as \"internal\", from R's `lago_error_codes()`), "
    "and when R gives them `argument` (the argument to change) and `fix` (one "
    "sentence on how to fix it). Act on `code` and `fix`, not on the text."
)


def _model_doc(fn):
    """The shared model arguments, as far as the tool ``fn`` takes them."""
    import inspect

    params = inspect.signature(fn).parameters
    group = "`group_column` with `treatment_value` (for a power goal), " if "group_column" in params else ""
    shrink = (
        " Shrinking method: `prev_recommended_interventions`."
        if "prev_recommended_interventions" in params else ""
    )
    plot = (
        "\n    Plot: `include_plot` true also returns the plot of the result as a PNG\n"
        "    image beside the JSON, for a user who can see images. When there is\n"
        "    nothing to plot, such as an empty confidence set, the result field\n"
        "    plot_note says why.\n"
        if "include_plot" in params else ""
    )
    return MODEL_ARGS_DOC.format(group=group, shrink=shrink, plot=plot)


def _with_model_doc(fn):
    """Put the shared model arguments into a tool's description.

    Only the arguments the tool takes are described. It runs before
    ``mcp.tool()``, which reads the description from the docstring when it
    registers the tool.
    """
    fn.__doc__ = fn.__doc__.format(model=_model_doc(fn), refusal=REFUSAL_DOC)
    return fn


# --------------------------------------------------------------------------
# Tool 0: describe_data
# --------------------------------------------------------------------------
def describe_data(
    data_csv: str | None = None, data_records: list[dict] | None = None, dataset_id: str | None = None,
) -> Any:
    """Describe the columns of a dataset, to choose the arguments of the other tools.

    Provide EXACTLY ONE of `data_csv` (a path to a CSV file), `data_records`
    (a list of row dicts) or `dataset_id` (from load_data). Returns `n_rows`
    and one entry per column with its
    `type` ("numeric", "logical" for true and false, or "text"), `n_missing`,
    `n_distinct`, whether it is `binary` (only 0 and 1, or true and false), and
    for a numeric column its `min` and `max`, and an empty `warnings` list.
    Use the ranges for the bounds of the components and for any center
    characteristic value. On a bad input it returns
    `{"error": "...", "warnings": []}` as an error result.
    """
    try:
        return _describe(_resolve_data(data_csv, data_records, dataset_id))
    except Exception as exc:  # noqa: BLE001 - surface a clean message, not a crash
        return _error(exc)


def _describe(df):
    """The description of a DataFrame that describe_data and load_data return."""
    import pandas as pd

    cols = []
    for name in df.columns:
        col = df[name]
        logical = pd.api.types.is_bool_dtype(col) or (
            col.dtype == object and len(col.dropna()) > 0 and all(isinstance(v, bool) for v in col.dropna())
        )
        numeric = pd.api.types.is_numeric_dtype(col) and not logical
        values = col.dropna()
        entry = {
            "name": str(name),
            "type": "logical" if logical else "numeric" if numeric else "text",
            "n_missing": int(col.isna().sum()),
            "n_distinct": int(values.nunique()),
            # a true/false column works as a binary outcome too
            "binary": bool(logical or (numeric and len(values) > 0 and set(values.unique()) <= {0, 1})),
        }
        if numeric and len(values):
            entry["min"] = _finite(values.min())
            entry["max"] = _finite(values.max())
        cols.append(entry)
    return {"n_rows": int(len(df)), "columns": cols, "warnings": []}


# --------------------------------------------------------------------------
# Tool: load_data
# --------------------------------------------------------------------------
def load_data(
    data_csv: str | None = None, data_records: list[dict] | None = None, example: _Example | None = None,
) -> Any:
    """Load a dataset once, and get a `dataset_id` to use in place of the data.

    Provide EXACTLY ONE of `data_csv` (a path to a CSV file), `data_records`
    (a list of row dicts) or `example` (the name of an example dataset of the
    package, which the resource lago://examples describes). The server keeps
    the data while it runs, so every
    later tool call can pass `dataset_id` instead of sending the rows again,
    which saves tokens and time. Loading the same data again gives the same id.
    The server keeps the 20 datasets used last. Returns `dataset_id`, and the
    description describe_data gives: `n_rows`, one entry per column, and
    `warnings`. {refusal}
    """
    import hashlib

    try:
        if example is None:
            df = _resolve_data(data_csv, data_records)
        else:
            given = [name for name, val in (("data_csv", data_csv), ("data_records", data_records)) if val is not None]
            if given:
                raise _Refusal(
                    "data_given_twice",
                    "provide exactly one of `data_csv`, `data_records` or `example`; `example` and "
                    + " and ".join(f"`{g}`" for g in given) + " were given.",
                    "example", "Give the data one way only.",
                )
            df = _example_frame(example)
        digest = hashlib.sha256(df.to_csv(index=False).encode("utf-8")).hexdigest()[:12]
        dataset_id = f"ds_{digest}"
        _DATASETS[dataset_id] = df
        _DATASETS.move_to_end(dataset_id)
        while len(_DATASETS) > _MAX_DATASETS:
            _DATASETS.popitem(last=False)
        return {"dataset_id": dataset_id, **_describe(df)}
    except Exception as exc:  # noqa: BLE001 - surface a clean message, not a crash
        return _error(exc)


load_data.__doc__ = load_data.__doc__.format(refusal=REFUSAL_DOC)


# --------------------------------------------------------------------------
# Tool 1: optimize
# --------------------------------------------------------------------------
@_with_model_doc
def optimize(
    outcome_name: str,
    outcome_type: str,
    intervention_components: list[str],
    intervention_lower_bounds: list[float],
    intervention_upper_bounds: list[float],
    cost_list_of_vectors: list[list[float]] | None = None,
    data_csv: str | None = None,
    data_records: list[dict] | None = None,
    dataset_id: str | None = None,
    outcome_goal: float | None = None,
    power_goal: float | None = None,
    outcome_goal_intention: str = "maximize",
    glm_family: str = "default",
    link: str = "default",
    center_characteristics: list[str] | None = None,
    center_characteristics_optimization_values: list[float] | None = None,
    num_centers_in_next_stage: int | None = None,
    patients_per_center_in_next_stage: int | None = None,
    power_goal_approach: str | None = None,
    icc: list[float] | float | None = None,
    power_goal_cluster_id: str | None = None,
    confidence_set_grid_step_size: list[float] | None = None,
    include_confidence_set: bool = True,
    confidence_set_alpha: float | None = None,
    unit_costs: list[float] | None = None,
    default_cost_fxn_type: str | None = None,
    unit_cost_doses: list[float] | None = None,
    input_data_structure: str | None = None,
    group_column: str | None = None,
    treatment_value: str | float | None = None,
    center_column: str | None = None,
    period_column: str | None = None,
    successes_column: str | None = None,
    proportion_column: str | None = None,
    total_column: str | None = None,
    weights_column: str | None = None,
    additional_covariates: list[str] | None = None,
    include_center_effects: bool | None = None,
    center_effects_optimization_values: str | float | None = None,
    center_weights_for_outcome_goal: list[float] | dict[str, float] | None = None,
    include_time_effects: bool | None = None,
    time_effect_optimization_value: float | str | None = None,
    include_interaction_terms: bool | None = None,
    main_components: list[str] | None = None,
    optimization_method: str | None = None,
    optimization_grid_search_step_size: list[float] | None = None,
    prev_recommended_interventions: list[float] | None = None,
    include_plot: bool = False,
) -> dict:
    """Run one LAGO optimization and return the recommended intervention.

    Supply the outcome column, the intervention component columns with their
    lower and upper bounds, the costs, and at least one of `outcome_goal` or
    `power_goal`. A `power_goal` needs a binary outcome, a group column (see
    `group_column`), `num_centers_in_next_stage` and
    `patients_per_center_in_next_stage`, and can take `power_goal_approach`
    ("unconditional" or "conditional"), `icc` (one value, or control and
    treatment values) and `power_goal_cluster_id`. `confidence_set_alpha` sets
    the level of the interval and the confidence set (0.05 gives 95%).
    {model}
    Returns `rec_int` (the recommended value per component), `rec_int_cost`,
    `est_outcome_goal` (the estimated outcome there), with a power goal
    `effective_outcome_goal` (the goal used, which a power goal can raise),
    `shrinking_method_used` (True when the goal cannot be reached within the
    bounds, so no confidence set is computed), and with a confidence set `est_outcome_ci`
    (lower/upper), `confidence_level`, `confidence_set_size_percentage` and
    `confidence_set`. `warnings` lists the warnings of the R package. On a bad
    input or optimization error it returns `{{"error": "...", "warnings": [...]}}`
    as an error result. {refusal}
    """
    p = dict(locals())
    try:
        data, outcome = _prepare_data(_resolve_data(data_csv, data_records, dataset_id), p)
        extra = _model_kwargs(p, data)
        extra["include_confidence_set"] = include_confidence_set
        if confidence_set_grid_step_size is not None:
            extra["confidence_set_grid_step_size"] = confidence_set_grid_step_size
        if confidence_set_alpha is not None:
            extra["confidence_set_alpha"] = confidence_set_alpha
        with collect_warnings() as warned:
            res = lago.optimize(
                data=data,
                outcome_name=outcome,
                outcome_type=outcome_type,
                intervention_components=intervention_components,
                intervention_lower_bounds=intervention_lower_bounds,
                intervention_upper_bounds=intervention_upper_bounds,
                outcome_goal=outcome_goal,
                cost_list=cost_list_of_vectors,
                quiet=True,
                **extra,
            )

        out: dict[str, Any] = {
            "rec_int": [_finite(v) for v in res["rec_int"]],
            "rec_int_cost": _finite(res["rec_int_cost"]),
            "est_outcome_goal": _finite(res["est_outcome_goal"]),
            # True when the goal could not be reached, so no confidence set
            "shrinking_method_used": bool(res.get("shrinking_method_used", False)),
        }
        if res.get("effective_outcome_goal") is not None:
            out["effective_outcome_goal"] = _finite(res["effective_outcome_goal"])
        ci = res.get("est_outcome_ci")
        if isinstance(ci, dict):
            out["est_outcome_ci"] = {k: _finite(v) for k, v in ci.items()}
            # rounded, so an alpha of 0.07 gives 0.93 and not 0.9299999999999999
            alpha = confidence_set_alpha if confidence_set_alpha is not None else 0.05
            out["confidence_level"] = float(f"{1 - alpha:.12g}")
        csp = res.get("confidence_set_size_percentage")
        if csp is not None:
            out["confidence_set_size_percentage"] = _finite(csp)
        cs = res.get("cs")
        if cs is not None and hasattr(cs, "to_dict"):
            out["confidence_set"] = _records(cs)
        out["summary"] = res.get("summary")
        out["warnings"] = warned
        out["result_id"] = _keep_result(res["_r_object"])
        out.update(_bridge.provenance(res["_r_object"]))
        if include_plot:
            _add_plot(out, res["_r_object"])
        return out
    except Exception as exc:  # noqa: BLE001 - surface a clean message, not a crash
        return _error(exc, locals().get("warned"))


# --------------------------------------------------------------------------
# Tool: suggest_settings
# --------------------------------------------------------------------------
def suggest_settings(
    outcome_name: str,
    data_csv: str | None = None,
    data_records: list[dict] | None = None,
    dataset_id: str | None = None,
    outcome_type: str | None = None,
    intervention_components: list[str] | None = None,
) -> dict:
    """Suggest starting arguments for `optimize`, read from the data.

    Provide EXACTLY ONE of `dataset_id`, `data_csv` or `data_records`, and the outcome
    column. `outcome_type` ("binary" or "continuous") and
    `intervention_components` are read from the data when left out. Returns
    `arguments` (the outcome type, the components, their bounds from the data
    and their grid steps), `goal_range` (`observed_mean`, `lowest_reachable`
    and `highest_reachable`: pick a goal inside that range, or null when the
    model does not fit), `special_columns`, `needed` (what you still need,
    always the costs and the goal, from the user), `notes` and `summary`. The
    bounds are the range of the data: ask the user what the next stage can
    deliver. Then call check_settings with the full arguments. {refusal}
    """
    try:
        data = _resolve_data(data_csv, data_records, dataset_id)
        return lago.suggest_settings(
            data=data, outcome_name=outcome_name, outcome_type=outcome_type,
            intervention_components=intervention_components,
        )
    except Exception as exc:  # noqa: BLE001 - surface a clean message, not a crash
        return _error(exc)


suggest_settings.__doc__ = suggest_settings.__doc__.format(refusal=REFUSAL_DOC)


# --------------------------------------------------------------------------
# Tool: check_settings
# --------------------------------------------------------------------------
@_with_model_doc
def check_settings(
    outcome_name: str,
    outcome_type: str,
    intervention_components: list[str],
    intervention_lower_bounds: list[float],
    intervention_upper_bounds: list[float],
    cost_list_of_vectors: list[list[float]] | None = None,
    data_csv: str | None = None,
    data_records: list[dict] | None = None,
    dataset_id: str | None = None,
    outcome_goal: float | None = None,
    power_goal: float | None = None,
    outcome_goal_intention: str = "maximize",
    glm_family: str = "default",
    link: str = "default",
    center_characteristics: list[str] | None = None,
    center_characteristics_optimization_values: list[float] | None = None,
    num_centers_in_next_stage: int | None = None,
    patients_per_center_in_next_stage: int | None = None,
    power_goal_approach: str | None = None,
    icc: list[float] | float | None = None,
    power_goal_cluster_id: str | None = None,
    confidence_set_grid_step_size: list[float] | None = None,
    include_confidence_set: bool = True,
    confidence_set_alpha: float | None = None,
    unit_costs: list[float] | None = None,
    default_cost_fxn_type: str | None = None,
    unit_cost_doses: list[float] | None = None,
    input_data_structure: str | None = None,
    group_column: str | None = None,
    treatment_value: str | float | None = None,
    center_column: str | None = None,
    period_column: str | None = None,
    successes_column: str | None = None,
    proportion_column: str | None = None,
    total_column: str | None = None,
    weights_column: str | None = None,
    additional_covariates: list[str] | None = None,
    include_center_effects: bool | None = None,
    center_effects_optimization_values: str | float | None = None,
    center_weights_for_outcome_goal: list[float] | dict[str, float] | None = None,
    include_time_effects: bool | None = None,
    time_effect_optimization_value: float | str | None = None,
    include_interaction_terms: bool | None = None,
    main_components: list[str] | None = None,
    optimization_method: str | None = None,
    optimization_grid_search_step_size: list[float] | None = None,
    prev_recommended_interventions: list[float] | None = None,
    fit_model: bool = True,
) -> dict:
    """Check the arguments of `optimize` without running it, fast.

    Takes the same arguments as `optimize`, plus `fit_model` (default true:
    also fit the outcome model). It checks them as `optimize` would, but stops
    before the search for the recommendation, which is the slow part, so call
    it first. It stops at the first problem: fix it and call again.
    {model}
    Returns `ok` (true when `optimize` would run with these arguments),
    `problem` (null, or `code`, `argument`, `fix` and `message`), `warnings`,
    `notes` (how the inputs were read), `settings` (when `ok`, what `optimize`
    would use after it fills in its defaults, such as the family, the link and
    the cost coefficients) and `summary`, one sentence in plain words. A
    problem with the arguments is in `problem`, not an error result. {refusal}
    """
    p = dict(locals())
    try:
        data, outcome = _prepare_data(_resolve_data(data_csv, data_records, dataset_id), p)
        extra = _model_kwargs(p, data)
        extra["include_confidence_set"] = include_confidence_set
        if confidence_set_grid_step_size is not None:
            extra["confidence_set_grid_step_size"] = confidence_set_grid_step_size
        if confidence_set_alpha is not None:
            extra["confidence_set_alpha"] = confidence_set_alpha
        with collect_warnings() as warned:
            out = lago.check_settings(
                data=data,
                outcome_name=outcome,
                outcome_type=outcome_type,
                intervention_components=intervention_components,
                intervention_lower_bounds=intervention_lower_bounds,
                intervention_upper_bounds=intervention_upper_bounds,
                outcome_goal=outcome_goal,
                cost_list=cost_list_of_vectors,
                fit_model=fit_model,
                **extra,
            )
        out["warnings"] = list(out.get("warnings") or []) + [w for w in warned if w not in (out.get("warnings") or [])]
        return out
    except Exception as exc:  # noqa: BLE001 - surface a clean message, not a crash
        return _error(exc, locals().get("warned"))


# --------------------------------------------------------------------------
# Tool 2: sensitivity
# --------------------------------------------------------------------------
@_with_model_doc
def sensitivity(
    outcome_name: str,
    outcome_type: str,
    intervention_components: list[str],
    intervention_lower_bounds: list[float],
    intervention_upper_bounds: list[float],
    parameter: str,
    values: list[float],
    cost_list_of_vectors: list[list[float]] | None = None,
    data_csv: str | None = None,
    data_records: list[dict] | None = None,
    dataset_id: str | None = None,
    outcome_goal: float | None = None,
    power_goal: float | None = None,
    outcome_goal_intention: str = "maximize",
    glm_family: str = "default",
    link: str = "default",
    center_characteristics: list[str] | None = None,
    center_characteristics_optimization_values: list[float] | None = None,
    num_centers_in_next_stage: int | None = None,
    patients_per_center_in_next_stage: int | None = None,
    power_goal_approach: str | None = None,
    icc: list[float] | float | None = None,
    power_goal_cluster_id: str | None = None,
    unit_costs: list[float] | None = None,
    default_cost_fxn_type: str | None = None,
    unit_cost_doses: list[float] | None = None,
    input_data_structure: str | None = None,
    group_column: str | None = None,
    treatment_value: str | float | None = None,
    center_column: str | None = None,
    period_column: str | None = None,
    successes_column: str | None = None,
    proportion_column: str | None = None,
    total_column: str | None = None,
    weights_column: str | None = None,
    additional_covariates: list[str] | None = None,
    include_center_effects: bool | None = None,
    center_effects_optimization_values: str | float | None = None,
    center_weights_for_outcome_goal: list[float] | dict[str, float] | None = None,
    include_time_effects: bool | None = None,
    time_effect_optimization_value: float | str | None = None,
    include_interaction_terms: bool | None = None,
    main_components: list[str] | None = None,
    optimization_method: str | None = None,
    optimization_grid_search_step_size: list[float] | None = None,
    prev_recommended_interventions: list[float] | None = None,
    include_plot: bool = False,
) -> Any:
    """Sweep one LAGO input and report how the recommendation moves.

    Takes the same arguments as `optimize`, plus `parameter` and `values`.
    `parameter` is either the name of a scalar numeric optimization argument
    that affects the recommendation (for example `"outcome_goal"`,
    `"power_goal"`, `"icc"`, `"num_centers_in_next_stage"` or
    `"time_effect_optimization_value"`) or the special string
    `"cost_multiplier"` (each run scales every cost coefficient of
    `cost_list_of_vectors` by one element of `values`, or with `unit_costs`
    scales the unit costs, which scales the cost built from them in the same
    way. All values must be positive.) `values` is a non-empty list of finite
    numbers, one run per element. The confidence set is not computed.
    {model}
    Returns `{{"runs": [...], "warnings": [...]}}`. `runs` has one record per
    swept value, each with `value` (the swept value), one entry per
    intervention component (its recommended value that run), `rec_int_cost`,
    `est_outcome_goal`, `status` (`"ok"` or `"error"`),
    `shrinking_method_used` (true when the goal of that run could not be
    reached within the bounds), `effective_outcome_goal` (with a power goal,
    the goal that run used, which the power goal can raise, and null
    otherwise), `error_message` (why a run failed, and null for a run that
    did not fail) and `error_code` (the code of that error, and null for a
    run that did not fail or an error without a code). A failed run has null for `shrinking_method_used` and
    `effective_outcome_goal`. `warnings` lists
    the warnings of the R package, each once. On a bad input or setup error it
    returns `{{"error": "...", "warnings": [...]}}` as an error result.
    {refusal} When every run failed, it returns an error result too, which also has the
    `runs`, and the `code` of the first run when it has one.
    """
    p = dict(locals())
    try:
        data, outcome = _prepare_data(_resolve_data(data_csv, data_records, dataset_id), p)
        extra = _model_kwargs(p, data)
        with collect_warnings() as warned:
            df = lago.sensitivity(
                data=data,
                outcome_name=outcome,
                outcome_type=outcome_type,
                intervention_components=intervention_components,
                intervention_lower_bounds=intervention_lower_bounds,
                intervention_upper_bounds=intervention_upper_bounds,
                parameter=parameter,
                values=values,
                outcome_goal=outcome_goal,
                cost_list=cost_list_of_vectors,
                quiet=True,
                **extra,
            )
        return _sensitivity_out(df, warned, include_plot)
    except Exception as exc:  # noqa: BLE001 - surface a clean message, not a crash
        return _error(exc, locals().get("warned"))


# --------------------------------------------------------------------------
# Tool 3: budget
# --------------------------------------------------------------------------
@_with_model_doc
def budget(
    outcome_name: str,
    outcome_type: str,
    intervention_components: list[str],
    intervention_lower_bounds: list[float],
    intervention_upper_bounds: list[float],
    budget: float,
    cost_list_of_vectors: list[list[float]] | None = None,
    n_grid: int = 25,
    data_csv: str | None = None,
    data_records: list[dict] | None = None,
    dataset_id: str | None = None,
    outcome_goal_intention: str = "maximize",
    glm_family: str = "default",
    link: str = "default",
    center_characteristics: list[str] | None = None,
    center_characteristics_optimization_values: list[float] | None = None,
    unit_costs: list[float] | None = None,
    default_cost_fxn_type: str | None = None,
    unit_cost_doses: list[float] | None = None,
    input_data_structure: str | None = None,
    center_column: str | None = None,
    period_column: str | None = None,
    successes_column: str | None = None,
    proportion_column: str | None = None,
    total_column: str | None = None,
    weights_column: str | None = None,
    additional_covariates: list[str] | None = None,
    include_center_effects: bool | None = None,
    center_effects_optimization_values: str | float | None = None,
    center_weights_for_outcome_goal: list[float] | dict[str, float] | None = None,
    include_time_effects: bool | None = None,
    time_effect_optimization_value: float | str | None = None,
    include_interaction_terms: bool | None = None,
    main_components: list[str] | None = None,
    optimization_method: str | None = None,
    optimization_grid_search_step_size: list[float] | None = None,
    include_plot: bool = False,
) -> Any:
    """Find the best outcome a budget can buy, and the intervention that buys it.

    Takes the same data and model arguments as `optimize`, without a goal,
    which the search sweeps. `budget` is the most the intervention may cost,
    in the units of the costs. `n_grid` is how many outcome goals the first
    pass tries (a second pass tries as many again near the budget). Fewer goals
    are faster, and more give an answer closer to the best.
    {model}
    Returns `feasible` (whether any reachable intervention fits the budget),
    `binding` (whether a better outcome would cost more than the budget),
    `rec_int` (one level per component), `rec_int_cost`, `est_outcome`,
    `outcome_goal`, `frontier` (the goals searched, with their cost and
    outcome), `run_error` (set when every run failed), `run_error_code` (the
    code of that error, or null) and `warnings` (the warnings of the R
    package). On a bad input or setup error it returns
    `{{"error": "...", "warnings": [...]}}` as an error result. {refusal}
    """
    p = dict(locals())
    try:
        data, outcome = _prepare_data(_resolve_data(data_csv, data_records, dataset_id), p)
        extra = _model_kwargs(p, data)
        with collect_warnings() as warned:
            res = lago.budget(
                data=data,
                outcome_name=outcome,
                outcome_type=outcome_type,
                intervention_components=intervention_components,
                intervention_lower_bounds=intervention_lower_bounds,
                intervention_upper_bounds=intervention_upper_bounds,
                budget=budget,
                n_grid=n_grid,
                cost_list=cost_list_of_vectors,
                quiet=True,
                **extra,
            )
        return _budget_out(res, warned, include_plot)
    except Exception as exc:  # noqa: BLE001 - surface a clean message, not a crash
        return _error(exc, locals().get("warned"))


def _budget_out(res, warned, include_plot):
    """The result of budget and budget_from_result, from the dict of lago.budget()."""
    frontier = res.get("frontier")
    out = {
        "budget": _finite(res["budget"]),
        "feasible": bool(res["feasible"]),
        "binding": bool(res["binding"]),
        "rec_int": [_finite(v) for v in res["rec_int"]],
        "rec_int_cost": _finite(res["rec_int_cost"]),
        "est_outcome": _finite(res["est_outcome"]),
        "outcome_goal": _finite(res["outcome_goal"]),
        "frontier": _records(frontier) if hasattr(frontier, "to_dict") else [],
        "run_error": res.get("run_error"),
        "summary": res.get("summary"),
        "run_error_code": res.get("run_error_code"),
        "warnings": warned,
    }
    out.update(_bridge.provenance(_bridge.last_result()))
    if include_plot:
        _add_plot(out, _bridge.last_result())
    return out


def _sensitivity_out(df, warned, include_plot):
    """The result of sensitivity and sensitivity_from_result, from the DataFrame of the sweep."""
    out = {"runs": _records(df), "summary": df.attrs.get("summary"), "warnings": warned}
    out.update(_bridge.provenance(_bridge.last_result()))
    if include_plot:
        _add_plot(out, _bridge.last_result())
    return out


# --------------------------------------------------------------------------
# Results by id: optimize keeps its R result in the R worker, and the tools
# below run from it, so the data and the arguments are not sent again. The
# oldest goes when a new one would make more than _MAX_RESULTS. A worker that
# stops, as after a cancelled call, keeps none.
# --------------------------------------------------------------------------
_RESULTS: "collections.OrderedDict[str, Any]" = collections.OrderedDict()
_MAX_RESULTS = 20


def _keep_result(result):
    """Keep an R result of lago_optimization() and give its id."""
    import uuid

    result_id = f"res_{uuid.uuid4().hex[:12]}"
    _RESULTS[result_id] = result
    while len(_RESULTS) > _MAX_RESULTS:
        _RESULTS.popitem(last=False)
    return result_id


def _kept_result(result_id):
    """The R result kept under ``result_id``, or a refusal naming the ids kept."""
    if result_id not in _RESULTS:
        kept = ", ".join(_RESULTS) or "none"
        raise _Refusal(
            "result_unknown",
            f"`result_id` {result_id!r} is not a result this server keeps. It keeps: {kept}.",
            "result_id", "Call optimize again and use the result_id it returns.",
        )
    _RESULTS.move_to_end(result_id)
    return _RESULTS[result_id]


def sensitivity_from_result(
    result_id: str,
    parameter: str,
    values: list[float],
    include_plot: bool = False,
) -> Any:
    """Sweep one input of a result of optimize, without sending the data and the arguments again.

    `result_id` is the id optimize returned. The sweep uses the data and the
    arguments of that result, and `parameter` and `values` as sensitivity
    takes them. It returns what sensitivity returns. `include_plot` true also
    returns the plot of the sweep as a PNG image. The server keeps the 20
    results made last, while its R worker runs. An id it does not keep gives
    the error code `result_unknown`: call optimize again. {refusal}
    """
    try:
        obj = _kept_result(result_id)
        with collect_warnings() as warned:
            df = lago._sensitivity_call({"object": obj, "parameter": parameter, "values": values, "quiet": True})
        return _sensitivity_out(df, warned, include_plot)
    except Exception as exc:  # noqa: BLE001 - surface a clean message, not a crash
        return _error(exc, locals().get("warned"))


def budget_from_result(
    result_id: str,
    budget: float,
    n_grid: int = 25,
    include_plot: bool = False,
) -> Any:
    """Find the best outcome a budget can buy for a result of optimize, without sending the data and the arguments again.

    `result_id` is the id optimize returned. The search uses the data and the
    arguments of that result, with `budget` and `n_grid` as budget takes them,
    and returns what budget returns. `include_plot` true also returns the plot
    of the frontier as a PNG image. The server keeps the 20 results made
    last, while its R worker runs. An id it does not keep gives the error
    code `result_unknown`: call optimize again. {refusal}
    """
    try:
        obj = _kept_result(result_id)
        with collect_warnings() as warned:
            res = lago._budget_call({
                "object": obj, "budget": budget, "n_grid": lago._whole_number(n_grid, "n_grid"), "quiet": True,
            })
        return _budget_out(res, warned, include_plot)
    except Exception as exc:  # noqa: BLE001 - surface a clean message, not a crash
        return _error(exc, locals().get("warned"))


sensitivity_from_result.__doc__ = sensitivity_from_result.__doc__.format(refusal=REFUSAL_DOC)
budget_from_result.__doc__ = budget_from_result.__doc__.format(refusal=REFUSAL_DOC)


# --------------------------------------------------------------------------
# Resources: the example datasets, help pages and error codes of the package
# --------------------------------------------------------------------------
# the help pages served as resources, those of the functions the tools run
_HELP_TOPICS = ("lago_optimization", "lago_check_settings", "lago_suggest_settings", "lago_sensitivity", "lago_budget")

# The text of one resource, from the installed R package: a help page as plain
# text, an example dataset or its first rows as CSV, or JSON of the example
# datasets or of the error codes.
_RESOURCE_R = """function(kind, name) {
  op <- options(useFancyQuotes = FALSE, width = 80)
  on.exit(options(op))
  # only the library of the package, so an empty library on the path gives no warning
  lib <- dirname(find.package("LAGOtrials"))
  example <- function(name) {
    e <- new.env()
    utils::data(list = name, package = "LAGOtrials", lib.loc = lib, envir = e)
    e[[name]]
  }
  csv <- function(x) {
    paste(utils::capture.output(utils::write.csv(x, row.names = FALSE)), collapse = "\\n")
  }
  switch(kind,
    help = {
      rd <- tools::Rd_db("LAGOtrials")[[paste0(name, ".Rd")]]
      text <- utils::capture.output(tools::Rd2txt(rd, out = "", options = list(underline_titles = FALSE)))
      paste(text, collapse = "\\n")
    },
    csv = csv(example(name)),
    preview = csv(utils::head(example(name), 10)),
    examples = {
      items <- utils::data(package = "LAGOtrials", lib.loc = lib)$results
      jsonlite::toJSON(lapply(seq_len(nrow(items)), function(i) {
        x <- example(items[i, "Item"])
        list(
          name = items[i, "Item"], title = items[i, "Title"],
          n_rows = nrow(x), n_columns = ncol(x), columns = I(names(x))
        )
      }), auto_unbox = TRUE)
    },
    error_codes = jsonlite::toJSON(lago_error_codes()),
    stop("no resource of kind ", kind)
  )
}"""


@_bridge.in_r_context
def _resource_text(kind, name=""):
    """The text of one resource, from R. The worker runs it."""
    s = _bridge._ensure()
    if "resource_text" not in s:
        s["resource_text"] = s["ro"].r(_RESOURCE_R)
    return str(s["resource_text"](kind, name)[0])


# the text of each resource read so far, by (kind, name): the package does not
# change while the server runs
_RESOURCE_TEXT: dict = {}


def _read_resource(kind, name=""):
    """The text of one resource, which the R worker reads the first time."""
    key = (kind, name)
    if key not in _RESOURCE_TEXT:
        out = _WORKER.call("_resource_text", {"kind": kind, "name": name})
        if not isinstance(out, str):
            raise RuntimeError((out or {}).get("error") or "the R worker gave no text")
        _RESOURCE_TEXT[key] = out
    return _RESOURCE_TEXT[key]


def _example_frame(name):
    """An example dataset of the package as a DataFrame, read as a CSV file of it would be."""
    import io

    import pandas as pd

    if name not in _EXAMPLES:
        raise _Refusal(
            "argument_invalid",
            f"`example` {name!r} is not an example dataset of the package. They are: {', '.join(_EXAMPLES)}.",
            "example", "Give the name of one of the example datasets.",
        )
    return pd.read_csv(io.StringIO(_read_resource("csv", name)))


def _examples_json():
    """The example datasets: each one's name, title, size and columns, and how to load it."""
    items = json.loads(_read_resource("examples"))
    for item in items:
        item["uri"] = f"lago://examples/{item['name']}"
        item["load"] = {"tool": "load_data", "arguments": {"example": item["name"]}}
    return json.dumps(items, indent=2)


def _example_text(name):
    """One example dataset: how to load it, its help page, and its first rows."""
    return (
        f"Example dataset {name} of the LAGOtrials R package. To use it, call load_data with "
        f'example="{name}", and pass the dataset_id it returns to the other tools.\n\n'
        + _read_resource("help", name)
        + "\n\nIts first 10 rows, as CSV:\n\n"
        + _read_resource("preview", name)
        + "\n"
    )


def _add_resources(server):
    """Register the resources: the example datasets, the help pages and the error codes."""

    def reader(name, text, *args):
        # FastMCP names the reader after its function, and reads it from a thread
        async def read():
            return await anyio.to_thread.run_sync(text, *args)

        read.__name__ = name
        return read

    server.resource(
        "lago://examples", name="examples", mime_type="application/json",
        description="The example datasets of the package: the name, title, size and columns of each, and how to load it.",
    )(reader("examples", _examples_json))
    for name in _EXAMPLES:
        server.resource(
            f"lago://examples/{name}", name=name, mime_type="text/plain",
            description=f"The example dataset {name}: its help page, with what each column holds, and its first 10 rows.",
        )(reader(name, _example_text, name))
    for topic in _HELP_TOPICS:
        server.resource(
            f"lago://help/{topic}", name=topic, mime_type="text/plain",
            description=f"The help page of the R function {topic}(), with every argument and what it returns.",
        )(reader(topic, _read_resource, "help", topic))
    server.resource(
        "lago://error-codes", name="error_codes", mime_type="application/json",
        description="Every error code the package and the server give, with what each one means.",
    )(reader("error_codes", _read_resource, "error_codes"))


# --------------------------------------------------------------------------
# Prompts: the usual tasks, step by step, for a user to pick in the client
# --------------------------------------------------------------------------
_DataArg = Annotated[str, Field(description="The data: the path of a CSV file, or the name of an example dataset. Leave it out to be asked.")]
_OutcomeArg = Annotated[str, Field(description="The name of the outcome column. Leave it out to choose it from the data.")]


def design_next_stage(
    data: _DataArg = "",
    outcome: _OutcomeArg = "",
    goal: Annotated[str, Field(description="The outcome goal or the power goal, in words. Leave it out to be asked.")] = "",
) -> str:
    """Recommend the intervention package for the next stage of a LAGO trial, from the data of the stages so far."""
    return f"""Use the lago tools to recommend the intervention package for the next stage of my LAGO trial.

Data: {data or "ask me for it. To try the tools, I can use an example dataset that lago://examples lists"}.
Outcome: {outcome or "choose it from what describe_data reports, and check it with me"}.
Goal: {goal or "ask me for the outcome goal or the power goal"}.

1. Call load_data once, and use the dataset_id it returns from then on. Then call describe_data and suggest_settings.
2. Ask me for the cost of each component, and for anything else you cannot read from the data. Do not make costs up.
3. Call check_settings with the arguments you plan to give optimize. Fix what it reports, and check again until `ok` is true.
4. Call optimize. Report the recommended package, its cost, the estimated outcome with its interval, and every entry of `warnings`. Say so if `shrinking_method_used` is true.
5. Give me `r_code` and `about`, so I can run the analysis myself and cite it.
6. Offer to show how the recommendation moves with sensitivity_from_result, or what a budget buys with budget_from_result, using the result_id."""


def check_my_settings(data: _DataArg = "", outcome: _OutcomeArg = "") -> str:
    """Choose and check the settings of a LAGO analysis, without running the optimization yet."""
    return f"""Use the lago tools to help me choose the settings of a LAGO analysis. Do not run optimize.

Data: {data or "ask me for it"}.
Outcome: {outcome or "choose it from what describe_data reports, and check it with me"}.

1. Call load_data once, and use the dataset_id it returns from then on. Then call describe_data and suggest_settings.
2. Explain each setting suggest_settings gives, and ask me for the costs and the goal.
3. Call check_settings, explain each problem it reports with its `fix`, and check again until `ok` is true.
4. Show me the final arguments, ready for optimize."""


def explore_result(
    result_id: Annotated[str, Field(description="The result_id that optimize returned.")],
    question: Annotated[str, Field(description="What to find out, such as a change of one input or a budget. Leave it out to be asked.")] = "",
) -> str:
    """Answer a what-if question about a recommendation that optimize gave, from its result_id."""
    return f"""Use the lago tools to answer a what-if question about the recommendation with result_id {result_id}.

Question: {question or "ask me what I want to find out"}.

- For a change of one input, such as the outcome goal or a cost, call sensitivity_from_result with the result_id, the parameter and its values.
- For the best outcome a budget buys, call budget_from_result with the result_id and the budget.
- Report the numbers with every entry of `warnings`. If the server no longer keeps the result, call optimize again."""


_PROMPTS = (design_next_stage, check_my_settings, explore_result)


# --------------------------------------------------------------------------
# The R worker: the process that runs the tools for the server
# --------------------------------------------------------------------------
def _watch_parent(parent_pid, interval=1.0):
    """Exit the worker when the server that started it is gone.

    Stopping the server with SIGKILL, or any way that skips its cleanup, would
    otherwise leave a running R call going on its own until it ends. R gives
    up Python's lock while it computes, so this thread runs during a call.
    """
    import os
    import time

    while True:
        time.sleep(interval)
        if os.getppid() != parent_pid:
            os._exit(1)


def _r_console_to_stderr():
    """Send what R prints to stderr: stdout carries the MCP messages.

    The worker inherits the server's stdout, so anything R prints there would
    be read by the client as a broken message.
    """
    import sys

    from rpy2.rinterface_lib import callbacks

    def write(text):
        sys.stderr.write(text)
        sys.stderr.flush()

    callbacks.consolewrite_print = write
    callbacks.consolewrite_warnerror = write


# the progress callback R calls, kept alive here, see _progress_to()
_PROGRESS_CALLBACK = None


def _progress_to(conn):
    """Point R's progress option at ``conn``, so each run of a sweep is reported.

    lago_sensitivity() and lago_budget() call ``getOption("lago.progress")``
    after each run, see R/lago_progress.R. The worker sends it up the pipe as
    a progress message, and the server passes it on to the client.
    """
    import math

    import rpy2.rinterface as ri
    import rpy2.robjects as ro

    @ri.rternalize
    def report(done, total, message):
        total_value = float(total[0])
        conn.send(("progress", float(done[0]), None if math.isnan(total_value) else total_value, str(message[0])))
        # R ignores the value. rpy2 cannot give None or NULL back to R from
        # an rternalized function, and logs an error for each call, so it is
        # TRUE.
        return ri.BoolSexpVector([True])

    # R keeps only a handle to the Python function, so Python must keep the
    # function itself alive, or the first call from R crashes the worker
    global _PROGRESS_CALLBACK
    _PROGRESS_CALLBACK = report
    ro.r["options"](**{"lago.progress": report})


def _worker_main(conn, parent_pid=None):
    """Run tool calls sent over ``conn`` until the pipe closes.

    Each call answers with ``("result", value)``, after any number of
    ``("progress", done, total, message)`` messages.
    """
    _r_console_to_stderr()
    with lago._bridge.r_context():
        _progress_to(conn)
    if parent_pid is not None:
        import threading

        threading.Thread(target=_watch_parent, args=(parent_pid,), daemon=True).start()
    tools = {fn.__name__: fn for fn in (*_WORKER_TOOLS, _resource_text)}
    while True:
        try:
            name, kwargs = conn.recv()
        except (EOFError, OSError):
            return
        try:
            result = tools[name](**kwargs)
        except Exception as exc:  # noqa: BLE001 - the tools return errors, but never crash the worker
            result = _error(exc)
        conn.send(("result", result))


class _Call:
    """One tool call, which the client may cancel before or while it runs."""

    def __init__(self):
        self.cancelled = False


class _RWorker:
    """One worker process that runs the R work of the tools, one call at a time.

    A running R call cannot be interrupted from another thread, so the server
    runs the tools in a process of its own. When a client cancels the call
    that is running, the process is stopped at once, and the next call starts
    a new one. A cancelled call that is still waiting for its turn just never
    runs, so it does not stop the call ahead of it. The server stays free to
    answer pings and cancellations while a call runs.
    """

    def __init__(self):
        import threading

        self._proc = None
        self._conn = None
        # one call at a time. cancel() does not take it, so a cancel never
        # waits for the call it cancels: stopping the process ends that call.
        self._calls = threading.Lock()
        # guards the process and the running call, which cancel() reads from
        # another thread
        self._state = threading.RLock()
        self._running = None

    def start(self):
        with self._state:
            if self._proc is not None and self._proc.is_alive():
                return
            import multiprocessing
            import os

            ctx = multiprocessing.get_context("spawn")
            parent, child = ctx.Pipe()
            self._proc = ctx.Process(target=_worker_main, args=(child, os.getpid()), daemon=True)
            self._proc.start()
            child.close()
            self._conn = parent

    def stop(self):
        with self._state:
            if self._proc is not None:
                self._proc.kill()
                self._proc.join(5)
                self._conn.close()
            self._proc = None
            self._conn = None

    def kill(self):
        """Kill the process now, without waiting for a lock (for a signal handler)."""
        proc = self._proc
        if proc is not None:
            proc.kill()

    def cancel(self, call):
        """Cancel one call: stop the worker only if that call is the one running."""
        with self._state:
            call.cancelled = True
            if self._running is call:
                self.stop()

    def call(self, name, kwargs, call=None, on_progress=None):
        """Run one tool in the worker and wait for its result (blocking).

        Returns None, without running, for a call cancelled while it waited.
        ``on_progress(done, total, message)`` is called for each progress
        message the worker sends before the result.
        """
        call = call or _Call()
        with self._calls:
            with self._state:
                if call.cancelled:
                    return None
                self.start()
                self._running = call
                conn = self._conn
            try:
                conn.send((name, kwargs))
                while True:
                    message = conn.recv()
                    if message[0] == "result":
                        return message[1]
                    if on_progress is not None:
                        on_progress(*message[1:])
            except (EOFError, OSError):
                # the process died. Clear it up now, while no other call can
                # have started a new one.
                if not call.cancelled:
                    self.stop()
                raise
            finally:
                with self._state:
                    self._running = None


_WORKER = _RWorker()


def _error_result(out):
    """An error payload as a tool result marked as an error, with the JSON as its text."""
    from mcp.types import CallToolResult, TextContent

    # the same JSON as structured content too, so a client can read the
    # error, code, argument and fix as fields
    return CallToolResult(
        content=[TextContent(type="text", text=json.dumps(out, indent=2))],
        structuredContent=out,
        isError=True,
    )


def _run_in_worker(fn):
    """The tool as FastMCP runs it: the same function, in the R worker."""

    @functools.wraps(fn)
    async def tool(ctx: Context = None, **kwargs):
        # a dataset the server keeps goes to the worker as its DataFrame
        if kwargs.get("dataset_id") is not None:
            try:
                data = _resolve_data(kwargs.get("data_csv"), kwargs.get("data_records"), kwargs["dataset_id"])
            except Exception as exc:  # noqa: BLE001 - the same JSON error as every other error
                return _error_result(_error(exc))
            kwargs = dict(kwargs, data_csv=None, data_records=data, dataset_id=None)
        call = _Call()

        def on_progress(done, total, message):
            # from the thread that waits for the worker, back to the event loop.
            # A client that asked for no progress gets none, and progress can
            # never break the call.
            if ctx is None:
                return
            try:
                anyio.from_thread.run(ctx.report_progress, done, total, message)
            except Exception:  # noqa: BLE001
                pass

        try:
            out = await anyio.to_thread.run_sync(
                _WORKER.call, fn.__name__, kwargs, call, on_progress, abandon_on_cancel=True
            )
        except anyio.get_cancelled_exc_class():
            # the client cancelled: stop the R work now if it is running, and
            # never start it if it is still waiting
            _WORKER.cancel(call)
            raise
        except (EOFError, OSError) as exc:
            out = _error(RuntimeError(f"the R worker stopped during the call ({exc!r}). Try the call again."))
        if isinstance(out, dict) and isinstance(out.get("runs"), list):
            out = _sweep_result(out)
        if isinstance(out, dict) and "error" in out:
            return _error_result(_null_goal_hint(out))
        if isinstance(out, dict) and "_plot_png" in out:
            return _with_plot(out)
        return _structured(out)

    # FastMCP passes the request context to a parameter annotated Context. The
    # tool's own arguments stay those of `fn`.
    tool.__annotations__ = dict(fn.__annotations__, ctx=Context)
    return tool


def _add_plot(out, result):
    """Put the PNG of a result's plot in ``out``, or a note on why there is none."""
    png, note = _bridge.plot_png(result)
    if png:
        out["_plot_png"] = png
    else:
        out["plot_note"] = note


def _structured(out):
    """A result that succeeds, as structured content that fits the tool's output schema, and as JSON text."""
    from mcp.types import CallToolResult, TextContent

    return CallToolResult(content=[TextContent(type="text", text=json.dumps(out, indent=2))], structuredContent=out)


def _with_plot(out):
    """A tool result with its plot as a PNG image beside the JSON."""
    import base64

    from mcp.types import CallToolResult, ImageContent, TextContent

    out = dict(out)
    png = out.pop("_plot_png")
    return CallToolResult(
        content=[
            TextContent(type="text", text=json.dumps(out, indent=2)),
            ImageContent(type="image", data=base64.b64encode(png).decode("ascii"), mimeType="image/png"),
        ],
        structuredContent=out,
    )


async def _run_load_data(**kwargs):
    """load_data as FastMCP runs it: in the server process, which keeps the data.

    It runs in a thread, as an example dataset comes from the R worker.
    """
    out = await anyio.to_thread.run_sync(functools.partial(load_data, **kwargs))
    if isinstance(out, dict) and "error" in out:
        return _error_result(out)
    return _structured(out)


def _first_location(exc):
    """The argument named by the first problem of a pydantic ValidationError, or None."""
    errors = exc.errors()
    return str(errors[0]["loc"][0]) if errors and errors[0]["loc"] else None


def _validation_message(exc, tool_name):
    """The problems of a pydantic ValidationError, in one line an agent can act on."""
    problems = []
    for err in exc.errors():
        name = ".".join(str(part) for part in err["loc"])
        if err["type"] == "extra_forbidden":
            problems.append(f"`{name}` is not an argument of {tool_name}.")
        elif err["type"] == "missing":
            problems.append(f"`{name}` is required.")
        else:
            text = f"`{name}`: {err['msg']}."
            if err.get("input", 0) is None:
                text += " If you sent NaN or Infinity, note that JSON has no NaN or Infinity, and the server reads them as null."
            problems.append(text)
    return f"the arguments do not fit {tool_name}. " + " ".join(problems)


# the title of each tool, for a person to read in the client
_TOOL_TITLES = {
    "load_data": "Load a dataset",
    "describe_data": "Describe a dataset",
    "suggest_settings": "Suggest settings",
    "check_settings": "Check settings",
    "optimize": "Recommend an intervention package",
    "sensitivity": "Sensitivity analysis",
    "budget": "Best outcome within a budget",
    "sensitivity_from_result": "Sensitivity analysis of a kept result",
    "budget_from_result": "Best outcome within a budget, from a kept result",
}
mcp.strict_tool(load_data, functools.wraps(load_data)(_run_load_data), _TOOL_TITLES["load_data"])
# the tools the R worker runs
_WORKER_TOOLS = (
    describe_data, suggest_settings, check_settings, optimize, sensitivity, budget,
    sensitivity_from_result, budget_from_result,
)
for _fn in _WORKER_TOOLS:
    mcp.strict_tool(_fn, _run_in_worker(_fn), _TOOL_TITLES[_fn.__name__])
_add_resources(mcp)
for _fn in _PROMPTS:
    mcp.prompt(name=_fn.__name__, description=_fn.__doc__)(_fn)


def _on_sigterm(signum, frame):
    """Stop the R worker, then end the server as SIGTERM would have."""
    import os
    import signal

    _WORKER.kill()
    signal.signal(signum, signal.SIG_DFL)
    os.kill(os.getpid(), signum)


def main():
    """Console entry point: run the stdio MCP server."""
    import signal

    # SIGTERM ends the process without running the finally below
    signal.signal(signal.SIGTERM, _on_sigterm)
    # start the R worker now, so the first call does not wait for R to load
    _WORKER.start()
    try:
        mcp.run()
    finally:
        _WORKER.stop()


if __name__ == "__main__":
    main()
