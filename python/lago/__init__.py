"""lagotrials: a Python wrapper around the LAGOtrials R package.

This package EMBEDS R via rpy2. It does not reimplement any LAGOtrials math; every
function here calls the corresponding exported R function in the installed
``LAGOtrials`` R package and converts inputs/outputs between Python-native types and
R objects.

Requirements at runtime: a working R installation, the ``LAGOtrials`` R package
installed in R, plus rpy2 and pandas on the Python side. This is NOT an R-free
install; it gives Python users LAGOtrials's API in Python syntax.

Exposed functions (mirroring the exported R functions):
    optimize()           -> lago_optimization()
    sensitivity()        -> lago_sensitivity()
    budget()             -> lago_budget()
    get_confidence_set() -> get_confidence_set()
    visualize_cost()     -> visualize_cost()   (opens a browser, BLOCKS)
    lago_report()        -> lago_report()

Not supported: the ``object`` argument of R's ``lago_sensitivity()`` and
``lago_budget()``, which takes a ``lago`` result and reuses the arguments of
the call that made it. Python's :func:`sensitivity` and :func:`budget` take the
optimization arguments directly, so pass them again for each call.

Errors: when R refuses the inputs, a function raises :class:`LagoError`, a
subclass of rpy2's ``RRuntimeError``. Its message is the R message, and its
``code``, ``argument`` and ``fix`` say what went wrong, which argument to
change and how, so a program does not have to read the message. They are None
when R gave an error without a code. R's ``lago_error_codes()`` lists the codes.
"""

from __future__ import annotations

from . import _bridge
from ._bridge import LagoRWarning


def __getattr__(name):
    # LagoError subclasses rpy2's RRuntimeError, and importing that loads R,
    # so the class is made on first use
    if name == "LagoError":
        return _bridge._make_lago_error()
    raise AttributeError(f"module {__name__!r} has no attribute {name!r}")


# Each function issues the warnings of the R package as a LagoRWarning, so they
# can be read with warnings.catch_warnings(record=True).

__all__ = [
    "optimize",
    "check_settings",
    "suggest_settings",
    "sensitivity",
    "budget",
    "get_confidence_set",
    "LagoRWarning",
    "LagoError",
    "visualize_cost",
    "lago_report",
]

__version__ = "0.2.0"


@_bridge.in_r_context
def suggest_settings(data, outcome_name, outcome_type=None, intervention_components=None):
    """Suggest starting settings for a LAGO optimization, read from the data.

    Calls R's ``lago_suggest_settings()``. Returns a dict with ``arguments``
    (suggested arguments of :func:`optimize`: the outcome type, the
    components, their bounds and grid steps, without the costs and the goal),
    ``goal_range`` (the observed mean and the lowest and highest outcome the
    fitted model reaches within the bounds, or None), ``special_columns``,
    ``needed`` (what is still needed before a run), ``notes`` and
    ``summary``. The bounds are the range of the data, so set them to what the
    next stage can deliver.
    """
    import json

    call_kwargs = dict(data=data, outcome_name=outcome_name)
    if outcome_type is not None:
        call_kwargs["outcome_type"] = outcome_type
    if intervention_components is not None:
        call_kwargs["intervention_components"] = intervention_components
    result = _bridge.call_lago("lago_suggest_settings", call_kwargs)
    out = json.loads(str(_bridge._get_rfunc("lago_to_json")(result)[0]))
    for name in ("schema_version", "kind"):
        out.pop(name, None)
    return out


@_bridge.in_r_context
def check_settings(
    data,
    outcome_name,
    outcome_type,
    intervention_components,
    intervention_lower_bounds,
    intervention_upper_bounds,
    outcome_goal=None,
    cost_list=None,
    fit_model=True,
    **kwargs,
):
    """Check the settings of a LAGO optimization without running it.

    Calls R's ``lago_check_settings()``. It takes the arguments of
    :func:`optimize` and checks them as ``lago_optimization()`` would, but
    stops before the search for the recommendation, which is the slow part.
    With ``fit_model=True`` (the default) it also fits the outcome model. It
    does not raise on a problem with the settings: the problem is in the
    result. The check stops at the first problem, so fix it and check again.

    Returns a dict with ``ok`` (True when the settings would run), ``problem``
    (None, or a dict with ``code``, ``argument``, ``fix`` and ``message``),
    ``warnings``, ``notes``, ``settings`` (the settings with the defaults
    filled in, when ``ok``) and ``summary``, a sentence in plain words.
    """
    import json

    call_kwargs = dict(
        data=data,
        outcome_name=outcome_name,
        outcome_type=outcome_type,
        intervention_components=intervention_components,
        intervention_lower_bounds=intervention_lower_bounds,
        intervention_upper_bounds=intervention_upper_bounds,
        fit_model=fit_model,
    )
    if outcome_goal is not None:
        call_kwargs["outcome_goal"] = outcome_goal
    if cost_list is not None:
        call_kwargs["cost_list_of_vectors"] = cost_list
    call_kwargs.update(kwargs)
    result = _bridge.call_lago("lago_check_settings", call_kwargs)
    out = json.loads(str(_bridge._get_rfunc("lago_to_json")(result)[0]))
    for name in ("schema_version", "kind"):
        out.pop(name, None)
    return out


@_bridge.in_r_context
def optimize(
    data,
    outcome_name,
    outcome_type,
    intervention_components,
    intervention_lower_bounds,
    intervention_upper_bounds,
    outcome_goal=None,
    cost_list=None,
    quiet=True,
    **kwargs,
):
    """Run a LAGO optimization by calling R's ``lago_optimization()``.

    Parameters
    ----------
    data : pandas.DataFrame
        The input dataset. Converted to an R ``data.frame``.
    outcome_name : str
        Name of the outcome column.
    outcome_type : str
        ``"binary"`` or ``"continuous"``.
    intervention_components : list[str]
        Names of the intervention component columns.
    intervention_lower_bounds, intervention_upper_bounds : list[float]
        Per-component bounds.
    outcome_goal : float, optional
        The desired outcome level. At least one of ``outcome_goal`` or
        ``power_goal`` (via kwargs) must be given.
    cost_list : list[list[float]] or dict[str, list[float]], optional
        The cost-function coefficients per component, as a Python list of
        lists, or as a dict of lists keyed by component, which R matches to
        the components by name. Maps to R's ``cost_list_of_vectors`` (a list
        of numeric vectors). Either this or ``unit_costs`` must be supplied.
    quiet : bool, default True
        Suppress R's paced console output. Defaults to True for programmatic
        use; the returned value is identical either way.
    **kwargs
        Any other argument of ``lago_optimization()`` is passed through
        verbatim (e.g. ``glm_family``, ``link``, ``center_characteristics``,
        ``center_characteristics_optimization_values``,
        ``confidence_set_grid_step_size``, ``power_goal``, ``unit_costs``,
        ``outcome_goal_intention``, ``include_confidence_set``, ...).

    Returns
    -------
    dict
        Result fields converted to Python-native types:
        ``rec_int`` (list of floats), ``est_outcome_goal`` (float),
        ``rec_int_cost`` (float), ``est_outcome_ci`` (dict lower/upper when
        present), ``confidence_set_size_percentage`` (float when present),
        ``cs`` (pandas.DataFrame when a non-empty confidence set exists, else
        None, whose index holds the number of each row in the grid of
        interventions R searched, as text, such as "11"), plus echoed
        metadata. The fitted ``model`` is returned as the
        raw rpy2 glm object (it does not convert cleanly). The underlying R
        result object is kept under ``"_r_object"`` for use with
        :func:`lago_report`.
    """
    call_kwargs = dict(
        data=data,
        outcome_name=outcome_name,
        outcome_type=outcome_type,
        intervention_components=intervention_components,
        intervention_lower_bounds=intervention_lower_bounds,
        intervention_upper_bounds=intervention_upper_bounds,
        quiet=quiet,
    )
    if outcome_goal is not None:
        call_kwargs["outcome_goal"] = outcome_goal
    if cost_list is not None:
        call_kwargs["cost_list_of_vectors"] = cost_list
    call_kwargs.update(kwargs)

    result = _bridge.call_lago("lago_optimization", call_kwargs)
    out = _bridge.lago_result_to_dict(result)
    # R leaves these out when no confidence set is computed, which also
    # happens when the shrinking method is used. They are None then, so
    # result["cs"] never raises a KeyError.
    for name in ("cs", "est_outcome_ci", "confidence_set_size_percentage"):
        out.setdefault(name, None)
    # what to do and how sure the estimate is, in plain words
    out["summary"] = _bridge.summary_text(result)
    return out


@_bridge.in_r_context
def sensitivity(
    data,
    outcome_name,
    outcome_type,
    intervention_components,
    intervention_lower_bounds,
    intervention_upper_bounds,
    parameter,
    values,
    outcome_goal=None,
    cost_list=None,
    quiet=True,
    **kwargs,
):
    """Run a LAGO sensitivity sweep by calling R's ``lago_sensitivity()``.

    This mirrors :func:`optimize`'s argument handling (same baseline
    optimization arguments, same ``cost_list`` -> ``cost_list_of_vectors``
    mapping, same ``**kwargs`` pass-through) and adds the two arguments that
    describe the sweep: ``parameter`` and ``values``. Each swept value triggers
    one full ``lago_optimization()`` run (with the confidence set forced off on
    the R side for speed), and the recommendation, its cost, and the estimated
    outcome are reported per run.

    Parameters
    ----------
    data : pandas.DataFrame
        The input dataset. Converted to an R ``data.frame``.
    outcome_name : str
        Name of the outcome column.
    outcome_type : str
        ``"binary"`` or ``"continuous"``.
    intervention_components : list[str]
        Names of the intervention component columns.
    intervention_lower_bounds, intervention_upper_bounds : list[float]
        Per-component bounds.
    parameter : str
        What to vary. Either the name of a scalar numeric argument of
        ``lago_optimization()`` that affects the recommendation (for example
        ``"outcome_goal"``, ``"power_goal"``, ``"icc"``) or the
        special string ``"cost_multiplier"``. Each run of a cost multiplier
        multiplies every coefficient of ``cost_list`` by one element of
        ``values``, or, when ``unit_costs`` is given instead, multiplies the
        unit costs, which scales the linear or cubic cost built from them in
        the same way. It needs ``cost_list`` or ``unit_costs``, and all
        ``values`` must be positive.
    values : list[float]
        A non-empty list of finite numbers. One run per element. For
        ``parameter="time_effect_optimization_value"`` it can also hold period
        labels or dates.
    outcome_goal : float, optional
        The desired outcome level, forwarded as the baseline for every run.
        When sweeping ``parameter="outcome_goal"`` it is overridden per run, so
        it need not be supplied in that case.
    cost_list : list[list[float]], optional
        The cost-function coefficients per component, as a Python list of
        lists. Maps to R's ``cost_list_of_vectors``. Either this or
        ``unit_costs`` must be supplied.
    quiet : bool, default True
        Suppress R's paced console output. Forwarded to each run.
    **kwargs
        Any other argument of ``lago_optimization()`` is passed through
        verbatim as a baseline argument (e.g. ``glm_family``, ``link``,
        ``center_characteristics``, ``power_goal``,
        ``outcome_goal_intention``, ...).

    Returns
    -------
    pandas.DataFrame
        One row per element of ``values``, with the default index 0, 1, 2 and so on,
        matching R's ``lago_sensitivity()`` ``data.frame``: a ``value`` column, one numeric column per intervention
        component (named by the component) holding its recommended value, a
        ``rec_int_cost`` column, an ``est_outcome_goal`` column, a
        ``status`` column (``"ok"`` for a successful run, ``"error"``
        otherwise), a ``shrinking_method_used`` column (True when the goal of
        that run could not be reached within the bounds), an
        ``effective_outcome_goal`` column (with a power goal, the goal that
        run used, which the power goal can raise, and None otherwise), an
        ``error_message`` column (why a run failed, and None for a run that
        did not fail) and an ``error_code`` column (the code of that error,
        from R's ``lago_error_codes()``, and None for a run that did not fail
        or an error that has no code). A failed run has None for ``shrinking_method_used``
        and ``effective_outcome_goal``. Returning a ``pandas.DataFrame`` is consistent with how
        :func:`optimize` surfaces R ``data.frame`` fields (e.g. the confidence
        set ``cs``) via :func:`_bridge.r_to_py`.
    """
    call_kwargs = dict(
        data=data,
        outcome_name=outcome_name,
        outcome_type=outcome_type,
        intervention_components=intervention_components,
        intervention_lower_bounds=intervention_lower_bounds,
        intervention_upper_bounds=intervention_upper_bounds,
        quiet=quiet,
    )
    if outcome_goal is not None:
        call_kwargs["outcome_goal"] = outcome_goal
    if cost_list is not None:
        call_kwargs["cost_list_of_vectors"] = cost_list
    call_kwargs.update(kwargs)
    # parameter/values name the sweep. They match lago_sensitivity()'s named
    # formals (they follow `...` in the R signature but are supplied by exact
    # name, so R binds them to the formals rather than swallowing them into the
    # forwarded baseline `...`).
    call_kwargs["parameter"] = parameter
    call_kwargs["values"] = values
    return _sensitivity_call(call_kwargs)


@_bridge.in_r_context
def _sensitivity_call(call_kwargs):
    """``lago_sensitivity()`` called with ``call_kwargs``, as a DataFrame.

    The MCP server calls it with ``object``, a result of
    ``lago_optimization()``, in place of the data and the arguments.
    """
    result = _bridge.call_lago("lago_sensitivity", call_kwargs)
    df = _bridge.r_sensitivity_to_df(result)
    # the sweep in plain words, kept with the frame
    df.attrs["summary"] = _bridge.summary_text(result)
    return df


@_bridge.in_r_context
def budget(
    data,
    outcome_name,
    outcome_type,
    intervention_components,
    intervention_lower_bounds,
    intervention_upper_bounds,
    budget,
    n_grid=25,
    cost_list=None,
    quiet=True,
    **kwargs,
):
    """Find the best outcome a budget can buy, by calling R's ``lago_budget()``.

    It takes the same baseline optimization arguments as :func:`optimize`,
    without ``outcome_goal``, which the search sweeps, and adds ``budget`` and
    ``n_grid``.

    Parameters
    ----------
    budget : float
        The most the intervention may cost, in the units of the costs.
    n_grid : int, default 25
        How many outcome goals the first pass tries. A second pass tries as
        many again near the budget. It must be a whole number, such as 25,
        25.0 or ``Decimal("25")``. A fraction, text or true and false raises a ``TypeError``, and R
        refuses a number below 2.
    cost_list : list[list[float]], optional
        The cost-function coefficients per component. Maps to R's
        ``cost_list_of_vectors``.
    **kwargs
        Any other argument of ``lago_optimization()``, passed through as a
        baseline argument.

    Returns
    -------
    dict
        ``budget``, ``feasible`` (whether a reachable intervention fits the
        budget), ``binding`` (whether a better outcome would cost more),
        ``rec_int`` (the intervention, a list), ``rec_int_cost``,
        ``est_outcome``, ``outcome_goal``, ``frontier`` (a
        ``pandas.DataFrame`` of the goals searched, with the default index
        0, 1, 2 and so on), ``component_names``,
        ``intention``, ``run_error`` (the error of the runs when every run
        failed, else ``None``) and ``run_error_code`` (the code of that
        error, from R's ``lago_error_codes()``, or ``None`` when there is no
        error or it has no code).

    Raises
    ------
    LagoError
        When R refuses the inputs. See :class:`LagoError`.
    """
    call_kwargs = dict(
        data=data,
        outcome_name=outcome_name,
        outcome_type=outcome_type,
        intervention_components=intervention_components,
        intervention_lower_bounds=intervention_lower_bounds,
        intervention_upper_bounds=intervention_upper_bounds,
        quiet=quiet,
    )
    if cost_list is not None:
        call_kwargs["cost_list_of_vectors"] = cost_list
    call_kwargs.update(kwargs)
    call_kwargs["budget"] = budget
    call_kwargs["n_grid"] = _whole_number(n_grid, "n_grid")
    return _budget_call(call_kwargs)


@_bridge.in_r_context
def _budget_call(call_kwargs):
    """``lago_budget()`` called with ``call_kwargs``, as a dict.

    The MCP server calls it with ``object``, a result of
    ``lago_optimization()``, in place of the data and the arguments.
    """
    result = _bridge.call_lago("lago_budget", call_kwargs)
    out = _bridge.scalarize_dict(_bridge.r_to_py(result))
    if isinstance(out.get("rec_int"), dict):
        out["rec_int"] = list(out["rec_int"].values())
    if hasattr(out.get("frontier"), "reset_index"):
        # R numbers the rows 1, 2, ..., which rpy2 makes a text index
        out["frontier"] = out["frontier"].reset_index(drop=True)
    # R drops a list element set to NULL, so a search with no failed runs has
    # no run_error at all
    out.setdefault("run_error", None)
    # the code of that error, when it has one, as an element or an attribute
    if out.get("run_error_code") is None:
        code = _bridge.r_to_py(_bridge._ensure()["ro"].r["attr"](result, "run_error_code"))
        out["run_error_code"] = code[0] if isinstance(code, list) and code else code
    if out["run_error_code"] is not None and _bridge._is_na(out["run_error_code"]):
        out["run_error_code"] = None
    if out["run_error"] is None:
        out["run_error_code"] = None
    # what the budget buys, in plain words
    out["summary"] = _bridge.summary_text(result)
    return out


def _whole_number(value, name):
    """``value`` as an int, or a ``TypeError`` when it is not a whole number.

    ``int()`` would cut 2.9 to 2 and read the text "30", so a fraction or
    text would run a search the caller did not ask for.
    """
    import decimal
    import numbers

    if isinstance(value, decimal.Decimal):
        # a Decimal is not a numbers.Real, and Decimal("NaN") or "Infinity" is not whole
        if value.is_finite() and value == value.to_integral_value():
            return int(value)
    elif isinstance(value, numbers.Real) and not isinstance(value, bool) and float(value).is_integer():
        return int(value)
    raise TypeError(f"`{name}` must be a whole number, such as 25, and not {value!r}.")


@_bridge.in_r_context
def get_confidence_set(
    predictors_data,
    intervention_components,
    outcome_data,
    fitted_model,
    link,
    outcome_goal,
    outcome_type,
    intervention_lower_bounds,
    intervention_upper_bounds,
    confidence_set_grid_step_size,
    cost_list=None,
    rec_int=None,
    **kwargs,
):
    """Compute a confidence set by calling R's ``get_confidence_set()``.

    ``cost_list`` and ``rec_int`` are required. They keep a default of None
    so that calls that give them by position, or give
    ``cost_list_of_vectors`` by name, keep working. Leaving out both cost
    arguments, or ``rec_int``, raises a ``TypeError``.

    Parameters
    ----------
    predictors_data : pandas.DataFrame
        The predictor columns the model was fitted on. Converted to an R
        ``data.frame``.
    intervention_components : list[str]
    outcome_data : list[float]
        The outcome vector.
    fitted_model : rpy2 object
        A fitted glm model, e.g. ``optimize(...)["model"]``.
    link : str
        ``"logit"`` or ``"identity"``.
    outcome_goal : float
    outcome_type : str
        ``"binary"`` or ``"continuous"``.
    intervention_lower_bounds, intervention_upper_bounds : list[float]
    confidence_set_grid_step_size : list[float]
    cost_list : list[list[float]]
        Required. Cost coefficients per component (maps to
        ``cost_list_of_vectors``, which may be given by that name instead).
    rec_int : list[float]
        Required. The recommended intervention, e.g.
        ``optimize(...)["rec_int"]``.

    **kwargs
        Other ``get_confidence_set()`` arguments (e.g.
        ``center_characteristics``,
        ``center_characteristics_optimization_values``,
        ``confidence_set_alpha``).

    Returns
    -------
    dict
        ``confidence_set_size_percentage`` (float),
        ``rec_int_ci`` (dict lower/upper, or None),
        ``cs`` (pandas.DataFrame, or None when empty, whose index holds the
        number of each row in the grid of interventions R searched, as
        text).
    """
    call_kwargs = dict(
        predictors_data=predictors_data,
        intervention_components=intervention_components,
        outcome_data=outcome_data,
        fitted_model=fitted_model,
        link=link,
        outcome_goal=outcome_goal,
        outcome_type=outcome_type,
        intervention_lower_bounds=intervention_lower_bounds,
        intervention_upper_bounds=intervention_upper_bounds,
        confidence_set_grid_step_size=confidence_set_grid_step_size,
    )
    if cost_list is not None:
        call_kwargs["cost_list_of_vectors"] = cost_list
    elif kwargs.get("cost_list_of_vectors") is None:
        raise TypeError("get_confidence_set() needs `cost_list`, the cost coefficients per component.")
    if rec_int is None:
        raise TypeError("get_confidence_set() needs `rec_int`, the recommended intervention, such as optimize(...)[\"rec_int\"].")
    call_kwargs["rec_int"] = rec_int
    call_kwargs.update(kwargs)

    result = _bridge.call_lago("get_confidence_set", call_kwargs)
    out = _bridge.r_to_py(result)
    # r_to_py no longer scalar-collapses length-1 vectors, so unwrap the
    # genuinely-scalar fields (confidence_set_size_percentage) by name here.
    # rec_int_ci (named c(lower, upper)) stays a dict; cs stays a DataFrame.
    if isinstance(out, dict):
        out = _bridge.scalarize_dict(out)
    return out


@_bridge.in_r_context
def visualize_cost(
    component_names,
    unit_costs,
    default_cost_fxn_type,
    intervention_lower_bounds,
    intervention_upper_bounds,
):
    """Launch the R Shiny + D3 cost-function visualizer (R-side, unchanged).

    .. warning::
        This OPENS A BROWSER and BLOCKS until you close the app. The R Shiny
        app must be closed with its "Return list to R & close" button for the
        cost list to be returned; closing the browser tab returns nothing.

    Python's only role is to trigger the R app and receive the cost list it
    returns. When the app is closed via the button, R returns the current
    cost-function coefficient list; this function converts it to a Python
    list-of-lists (one list of floats per component) and returns it.

    Parameters
    ----------
    component_names : list[str]
    unit_costs : list[float]
    default_cost_fxn_type : str
        ``"linear"`` or ``"cubic"``.
    intervention_lower_bounds, intervention_upper_bounds : list[float]

    Returns
    -------
    list[list[float]]
        The cost-function coefficient list as it stood when the app closed,
        suitable to pass back as ``cost_list`` to :func:`optimize`. May be
        None if the app was closed without returning a list.
    """
    call_kwargs = dict(
        component_names=component_names,
        unit_costs=unit_costs,
        default_cost_fxn_type=default_cost_fxn_type,
        intervention_lower_bounds=intervention_lower_bounds,
        intervention_upper_bounds=intervention_upper_bounds,
    )
    result = _bridge.call_lago("visualize_cost", call_kwargs)
    return _bridge.r_to_py(result)


@_bridge.in_r_context
def lago_report(result, output_file=None, title=None, open=False, **kwargs):
    """Render an HTML report by calling R's ``lago_report()``.

    Parameters
    ----------
    result : dict | rpy2 object
        A result from :func:`optimize` (its ``"_r_object"`` is used), or a raw
        rpy2 "lago" object.
    output_file : str, optional
        Path to write the HTML report to. If None, R uses a temp file.
    title : str, optional
        Report title.
    open : bool, default False
        Whether R should open the report in a browser.
    **kwargs
        Passed through to ``rmarkdown::render()`` via ``lago_report()``.

    Returns
    -------
    str
        The path to the rendered HTML file.
    """
    if isinstance(result, dict):
        x = result.get("_r_object")
        if x is None:
            raise ValueError(
                "result dict has no '_r_object'; pass the dict returned by "
                "lago.optimize(...) or a raw rpy2 'lago' object."
            )
    else:
        x = result  # assume raw rpy2 "lago" object

    call_kwargs = {"x": x, "open": open}
    if output_file is not None:
        call_kwargs["output_file"] = output_file
    if title is not None:
        call_kwargs["title"] = title
    call_kwargs.update(kwargs)

    rendered = _bridge.call_lago("lago_report", call_kwargs)
    path = _bridge.r_to_py(rendered)
    # lago_report returns a length-1 character vector. r_to_py now yields a
    # list (it no longer scalar-collapses), so unwrap to the bare path string.
    if isinstance(path, list) and len(path) == 1:
        path = path[0]
    return path
