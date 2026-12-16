"""Internal rpy2 bridge for the LAGOtrials Python wrapper.

This module embeds R through rpy2 and calls the real ``LAGOtrials`` R functions. It
performs NO LAGOtrials math of its own; it only converts Python-native inputs to R
objects, invokes the exported R functions, and converts their results back to
Python-native types.

R and the installed ``LAGOtrials`` R package are required at runtime. rpy2 must be
able to reach R (``R_HOME`` set to the R installation). See the package README.
"""

from __future__ import annotations

import contextlib
import contextvars
import functools
import json
import threading
import warnings

# Lazy, memoized rpy2 / R initialization so that ``import lago`` does not touch
# R until a wrapper function is actually called.
_state: dict = {}

# One R call at a time, re-entrant as one public function may call another.
_r_lock = threading.RLock()


class LagoRWarning(UserWarning):
    """A warning that the LAGOtrials R package gave, passed on to Python."""


# The list that collects the R warnings of the current context, when a caller
# such as the MCP server asks for them. A context variable keeps calls in
# different threads or tasks apart, which warnings.catch_warnings() does not.
_collected: contextvars.ContextVar = contextvars.ContextVar("lago_r_warnings", default=None)


@contextlib.contextmanager
def collect_warnings():
    """Collect the R warnings of the calls inside, instead of issuing them.

    Yields a list that holds each distinct warning message, in order.
    """
    found: list = []
    token = _collected.set(found)
    try:
        yield found
    finally:
        _collected.reset(token)


@contextlib.contextmanager
def r_context():
    """Run the code inside with rpy2's default conversion rules set.

    rpy2 keeps its conversion rules in a ``contextvars.ContextVar``. A thread,
    or an asyncio task that was not created from the context that first loaded
    rpy2, starts without them, and every conversion then fails with "Conversion
    rules for `rpy2.robjects` appear to be missing". The MCP server runs each
    tool call in a context of its own, so without this only its first call
    worked.

    R runs one call at a time, and rpy2's table of the R objects it keeps alive
    is not safe when two threads change it at once. A lock lets one thread in
    at a time, so every public function can be called from any thread or task.
    """
    import rpy2.robjects as ro
    from rpy2.robjects.conversion import localconverter

    with _r_lock, localconverter(ro.default_converter):
        _ensure()
        yield


def in_r_context(fn):
    """Decorate a public function so its whole body runs in :func:`r_context`."""

    @functools.wraps(fn)
    def wrapper(*args, **kwargs):
        with r_context():
            return fn(*args, **kwargs)

    return wrapper


# Calls an R function with a list of arguments, and returns its value with the
# warnings it gave, so they can be passed on to Python instead of only being
# printed to the R console. An error is caught here too and returned as its
# message, so the warnings R gave before it are not lost. A refusal of the
# package is a condition of class "lago_error", and its code, argument and fix
# are returned too, so a program can act on them without reading the message.
_CALL_WITH_WARNINGS = """function(f, args) {
  warned <- character(0)
  failed <- NULL
  code <- NULL
  argument <- NULL
  fix <- NULL
  value <- tryCatch(
    withCallingHandlers(do.call(f, args), warning = function(w) {
      warned <<- c(warned, conditionMessage(w))
      invokeRestart("muffleWarning")
    }),
    error = function(e) {
      failed <<- conditionMessage(e)
      if (inherits(e, "lago_error")) {
        if (!is.null(e$code)) code <<- as.character(e$code)
        if (!is.null(e$argument)) argument <<- as.character(e$argument)
        if (!is.null(e$fix)) fix <<- paste(as.character(e$fix), collapse = " ")
      }
      NULL
    }
  )
  list(
    value = value, warnings = unique(warned), error = failed,
    code = code, argument = argument, fix = fix
  )
}"""


_lago_error_class: list = []


def _make_lago_error():
    """The LagoError class, made on first use.

    It is a subclass of rpy2's ``RRuntimeError``, and importing that loads the
    R library, so the class is made when it is first needed and not when
    ``lago`` is imported.
    """
    if _lago_error_class:
        return _lago_error_class[0]
    from rpy2.rinterface_lib.embedded import RRuntimeError

    class LagoError(RRuntimeError):
        """An error that the LAGOtrials R package gave.

        Its message is the message of the R error. When the error is a
        refusal of the package (an R condition of class ``"lago_error"``) it
        also has:

        * ``code``: a short stable name of the problem, such as
          ``"bounds_order"``. R's ``lago_error_codes()`` lists them.
        * ``argument``: the argument to change, or None.
        * ``fix``: one sentence on how to fix the problem, or None.

        All three are None when R gave another error. It is a subclass of
        ``RRuntimeError``, so code that catches that still catches it.
        """

        def __init__(self, message, code=None, argument=None, fix=None):
            super().__init__(message)
            self.code = code
            self.argument = argument
            self.fix = fix

        def __reduce__(self):
            return (type(self), (str(self), self.code, self.argument, self.fix))

    # pickle and the help name it as lago.LagoError, which lago gives
    LagoError.__module__ = "lago"
    LagoError.__qualname__ = "LagoError"
    _lago_error_class.append(LagoError)
    return LagoError


def __getattr__(name):
    if name == "LagoError":
        return _make_lago_error()
    raise AttributeError(f"module {__name__!r} has no attribute {name!r}")


def _r_text(value):
    """An R character vector from an R error field as Python text.

    None for NULL or NA, a str for one value and a list of str for more.
    """
    if value is None or _is_null(value):
        return None
    items = [None if _is_na(v) else str(v) for v in value]
    if not items:
        return None
    return items[0] if len(items) == 1 else items


# Result fields that are GENUINELY single-valued and should be presented to the
# caller as a bare Python scalar (float/int/bool/str), not a length-1 list. Any
# result field NOT listed here keeps whatever container r_to_py produced: a
# semantic vector (rec_int, intervention_lower_bounds/upper_bounds, grid step
# sizes, intervention_components, cost_list_of_vectors, ...) stays a Python list
# (or list-of-lists) even when it holds a single value, and a named R vector
# (est_outcome_ci, rec_int_ci) stays a dict. This is the allowlist half of the
# "vectors stay lists, only real scalars collapse" design.
SCALAR_RESULT_FIELDS = frozenset({
    # lago_budget() scalars
    "budget",
    "feasible",
    "binding",
    "est_outcome",
    "intention",
    "run_error",
    "run_error_code",
    # lago_optimization() / get_confidence_set() numeric scalars
    "rec_int_cost",
    "est_outcome_goal",
    "confidence_set_size_percentage",
    # echoed scalar metadata / inputs recap
    "outcome_type",
    "outcome_goal",
    "outcome_goal_intention",
    "power_goal",
    "effective_outcome_goal",
    "shrinking_method_used",
    "outcome_name",
    "family",
    "link",
    "input_nrow",
    "input_ncol",
    "include_center_effects",
    "include_time_effects",
    "include_interaction_terms",
})


def scalarize(name: str, value):
    """Collapse a length-1 list to its element for genuinely-scalar fields.

    Applied per result field by name: only fields in
    :data:`SCALAR_RESULT_FIELDS` are unwrapped, and only when the converted
    value is a length-1 list. Everything else (multi-element lists, dicts,
    DataFrames, None, raw rpy2 objects) is returned unchanged, so semantic
    vector fields keep their list container even at length 1.
    """
    if name in SCALAR_RESULT_FIELDS and isinstance(value, list) and len(value) == 1:
        return value[0]
    return value


def scalarize_dict(d: dict) -> dict:
    """Apply :func:`scalarize` to every entry of a result dict, by key."""
    return {k: scalarize(k, v) for k, v in d.items()}


def _ensure() -> dict:
    """Initialize rpy2, import the LAGOtrials R package, and cache the handles."""
    if _state:
        return _state

    import rpy2.robjects as ro
    import rpy2.rinterface as ri
    from rpy2.robjects.packages import importr
    from rpy2.robjects import pandas2ri
    from rpy2.robjects.conversion import localconverter

    lago = importr("LAGOtrials")

    _state.update(
        ro=ro,
        ri=ri,
        lago=lago,
        pandas2ri=pandas2ri,
        localconverter=localconverter,
        rfuncs={},
    )
    return _state


def _pandas_converter():
    """Combined default + pandas<->R converter."""
    s = _ensure()
    return s["ro"].default_converter + s["pandas2ri"].converter


def _is_na(value) -> bool:
    """True for an R NA of any type, as rpy2 gives it, or a float NaN."""
    ri = _ensure()["ri"]
    if any(value is na for na in (ri.NA_Logical, ri.NA_Integer, ri.NA_Character)):
        return True
    return isinstance(value, float) and value != value


def _is_null(obj) -> bool:
    """True for the R NULL singleton."""
    s = _ensure()
    ri = s["ri"]
    if obj is ri.NULL:
        return True
    null_type = getattr(ri, "NULLType", None)
    if null_type is not None and isinstance(obj, null_type):
        return True
    # Fallback: robjects wraps NULL too.
    return str(type(obj)).endswith("NULLType'>")


def _date_text(value):
    """A date or a time as the text R gives for it, or None for NaT.

    A time at midnight becomes its date, such as "2020-01-01", and any other
    time also gets its time of day, such as "2020-01-01 10:30:00". A time with
    a fraction of a second keeps it, to the microsecond and without trailing
    zeros, such as "2020-01-01 10:30:00.5". That is how R writes the period
    levels of a Date or a date and time column, so the text names the same
    period.
    """
    import datetime

    import pandas as pd

    if value is pd.NaT:
        return None
    if isinstance(value, datetime.datetime):
        if value.time() == datetime.time(0):
            return value.strftime("%Y-%m-%d")
        text = value.strftime("%Y-%m-%d %H:%M:%S")
        if value.microsecond:
            text += ".{:06d}".format(value.microsecond).rstrip("0")
        return text
    return value.strftime("%Y-%m-%d")


def _r_labels(values):
    """The labels as text, written the way R writes the levels of a column.

    A label names a center or a period, as a name of a Series or a dict, or
    as a category. The package labels a numeric center with up to 15
    significant digits and no e notation, so 1.0 is "1" and 100000.0 is
    "100000". A float label is written by R the same way here, and an int
    label as Python writes it, as R does for a whole number column. A date or
    a time is written by :func:`_date_text`, and anything else by ``str()``.
    """
    plain = [_plain(v) for v in values]
    # a whole number too large for R's integers is a double in R
    plain = [float(v) if type(v) is int and abs(v) > 2**31 - 1 else v for v in plain]
    floats = [v for v in plain if isinstance(v, float)]
    if floats:
        from rpy2.robjects.vectors import FloatVector

        label = _ensure()["ro"].r(
            "function(x) vapply(x, format, '', scientific = FALSE, trim = TRUE, digits = 15)"
        )
        as_text = iter(label(FloatVector(floats)))
    return [next(as_text) if isinstance(v, float) else str(v) for v in plain]


def _plain(value):
    """Turn numpy and pandas values into plain Python values.

    A numpy scalar becomes its Python number, bool or str. A numpy array, a
    pandas Series, a pandas Index or a pandas array (such as the
    ``StringArray`` that ``Series.unique()`` gives, or an ``Int64`` array)
    becomes a list (a 2D array a list of lists), and a 0-d array the value it
    holds. A missing value of pandas (``pd.NA`` or ``NaT``) becomes None, and
    a float NaN stays NaN. A categorical value becomes its text, as
    :func:`_r_labels` writes it. A date or a time becomes text, as
    :func:`_date_text` writes it. A time span (``timedelta``, ``Timedelta``
    or ``np.timedelta64``) becomes its number of days, as in a data frame
    column. The elements of a list or tuple are turned
    too. A ``Decimal`` or a ``Fraction`` becomes a float, and a ``range``
    a list. A pandas ``Period`` becomes its text label, such as "2020Q1".
    Anything else is returned unchanged. numpy comes with pandas,
    which the wrapper needs.
    """
    import datetime

    import numpy as np
    import pandas as pd

    import decimal
    import fractions

    if value is None or value is pd.NA or value is pd.NaT:
        return None
    if isinstance(value, np.ndarray) and value.ndim == 0:
        # a 0-d array, such as np.array(5.0), holds one value
        return _plain(value[()])
    if isinstance(value, np.timedelta64):
        return None if np.isnat(value) else pd.Timedelta(value) / pd.Timedelta(days=1)
    if isinstance(value, datetime.timedelta):
        # a time span is its number of days, as in a data frame column
        return value / datetime.timedelta(days=1)
    if isinstance(value, np.datetime64):
        return _date_text(pd.Timestamp(value))
    if isinstance(value, np.generic):
        return value.item()
    if isinstance(value, datetime.date):
        return _date_text(value)
    if isinstance(value, pd.Period):
        return str(value)
    if isinstance(value, (decimal.Decimal, fractions.Fraction)):
        return float(value)
    if isinstance(value, range):
        return list(value)
    if isinstance(value, (pd.Series, pd.Index)):
        value = value.array
    if isinstance(value, pd.Categorical):
        labels = dict(zip(value.categories, _r_labels(value.categories)))
        return [None if pd.isna(el) else labels[el] for el in value]
    if isinstance(value, np.ndarray):
        if value.dtype.kind in "Mm":
            return [_plain(el) for el in value]
        return [_plain(el) for el in value.tolist()]
    if isinstance(value, pd.api.extensions.ExtensionArray):
        return [_plain(el) for el in value]
    if isinstance(value, (list, tuple)):
        return [_plain(el) for el in value]
    return value


def py_to_r(value):
    """Convert a single Python value to the corresponding R object.

    - pandas.DataFrame -> R data.frame, with date, large whole number and
      text columns made ready first (see :func:`_frame_for_r`)
    - bool / list-of-bool -> logical vector
    - int|float / list-of-number -> numeric vector
    - str / list-of-str -> character vector
    - list-of-lists (e.g. cost_list_of_vectors) -> R list of vectors, each
      converted as a list
    - None -> R NULL
    - a missing value on its own (``pd.NA``, ``NaT``) -> R's NA
    - numpy scalars and arrays, pandas Series, Index and arrays, ``Decimal``,
      ``Fraction`` and ``range`` -> as the plain Python values they hold (see
      :func:`_plain`)
    - None in a list -> the R NA of the type of the other elements, and so
      is a float NaN in a list of text or of true and false
    - a pandas Series of numbers whose index is not a ``RangeIndex``, such
      as ``df[components].max()`` -> a named numeric vector, with the index
      labels as its names, so R matches it to the components (or centers)
      by name
    - a dict of numbers, such as ``{"gear": 5, "qsec": 20}`` -> a named
      numeric vector, with the keys as its names
    - a dict of lists, such as the cost list ``{"gear": [0, 4], "qsec": [0,
      6]}`` -> a named R list of vectors, with the keys as its names
    - a name that is a number, such as a center 1.0 in the index of a Series
      -> the text R gives the same center as a level (see :func:`_r_labels`)
    - an existing rpy2 object -> passed through unchanged

    Anything else, such as a set or a dict of text, raises a ``TypeError``
    that names its type.
    """
    s = _ensure()
    ro = s["ro"]
    import pandas as pd
    from rpy2.robjects.vectors import (
        FloatVector,
        StrVector,
        BoolVector,
    )

    if value is None:
        return ro.NULL

    if isinstance(value, pd.DataFrame):
        with s["localconverter"](_pandas_converter()):
            return ro.conversion.get_conversion().py2rpy(_frame_for_r(value))

    if isinstance(value, (set, frozenset)):
        raise TypeError(
            "Cannot convert a set to an R vector, as a set has no order. "
            "Give a list instead: {!r}".format(value)
        )

    if isinstance(value, dict) and value and all(_is_sequence(v) for v in value.values()):
        # a dict of lists, such as a cost list keyed by component, is a named
        # R list, which R matches to the components by name
        out = ro.r["list"](*[py_to_r(list(_plain(v))) for v in value.values()])
        out.names = StrVector(_r_labels(list(value.keys())))
        return out

    named = _named_numbers(value)
    if named is not None:
        names, numbers = named
        vector = FloatVector([ro.NA_Real if v is None else float(v) for v in numbers])
        vector.names = StrVector(names)
        return vector

    value = _plain(value)

    # a missing value on its own, such as pd.NA or NaT, is R's NA
    if value is None:
        return BoolVector([ro.NA_Logical])
    # bool must be checked before int (bool is a subclass of int)
    if isinstance(value, bool):
        return BoolVector([value])
    if isinstance(value, (int, float)):
        return FloatVector([float(value)])
    if isinstance(value, str):
        return StrVector([value])

    if isinstance(value, (list, tuple)):
        seq = list(value)
        if len(seq) > 0 and all(isinstance(el, (list, tuple)) for el in seq):
            # list-of-lists -> unnamed R list of vectors, each converted as
            # a list of its own, so a None in one becomes NA
            return ro.r["list"](*[py_to_r(el) for el in seq])
        # None, from a missing value, becomes the NA of the vector type. A
        # float NaN among text or true and false is missing too, as pandas
        # writes a missing text value as NaN.
        given = [el for el in seq if not _is_missing(el)]
        if seq and all(el is None for el in seq):
            return BoolVector([ro.NA_Logical] * len(seq))
        if given and all(isinstance(el, bool) for el in given):
            return BoolVector([el if isinstance(el, bool) else ro.NA_Logical for el in seq])
        if all(isinstance(el, (int, float)) and not isinstance(el, bool)
               for el in given):
            return FloatVector([ro.NA_Real if el is None else float(el) for el in seq])
        if all(isinstance(el, str) for el in given):
            return StrVector([el if isinstance(el, str) else ro.NA_Character for el in seq])
        kinds = sorted({type(el).__name__ for el in given})
        raise TypeError(
            "Cannot convert a list with elements of type {} to an R vector. "
            "Give a list of numbers, of text, or of true and false values: "
            "{!r}".format(" and ".join(kinds), seq)
        )

    # Already an rpy2 object (escape hatch) -> pass through unchanged.
    if type(value).__module__.split(".")[0] == "rpy2":
        return value
    raise TypeError(
        "Cannot convert a value of type {} to an R object. Give a number, "
        "text, true or false, a date, a list of them, a pandas DataFrame or "
        "None: {!r}".format(type(value).__name__, value)
    )


def _named_numbers(value):
    """The names and numbers of a named numeric value, or None for another value.

    A dict of numbers gives its keys and its values. A pandas Series of
    numbers gives its index labels and its values, unless its index is a
    ``RangeIndex``, the positions pandas gives a Series by default. A missing
    value is None. A dict that holds anything but numbers raises a
    ``TypeError`` that names the types it holds, and a Series that holds
    anything but numbers gives None, so it converts as a plain list.
    """
    import pandas as pd

    if isinstance(value, dict):
        names, values = list(value.keys()), [_plain(v) for v in value.values()]
    elif isinstance(value, pd.Series) and not isinstance(value.index, pd.RangeIndex):
        names, values = list(value.index), _plain(value)
    else:
        return None
    numbers = all(
        _is_missing(v) or (isinstance(v, (int, float)) and not isinstance(v, bool)) for v in values
    )
    if not numbers:
        if isinstance(value, dict):
            kinds = sorted({type(v).__name__ for v in values})
            raise TypeError(
                "Cannot convert a dict with values of type {} to an R object. A "
                "dict must hold numbers, one for each name: {!r}".format(" and ".join(kinds), value)
            )
        return None
    return _r_labels(names), [None if _is_missing(v) else v for v in values]


def _is_sequence(value) -> bool:
    """True for a list, a tuple, a range, or a numpy or pandas array of values."""
    import numpy as np
    import pandas as pd

    if isinstance(value, np.ndarray):
        return value.ndim > 0
    return isinstance(value, (list, tuple, range, pd.Series, pd.Index, pd.api.extensions.ExtensionArray))


def _is_missing(value) -> bool:
    """True for None or a float NaN, the missing values a plain list holds."""
    return value is None or (isinstance(value, float) and value != value)


def _frame_for_r(df):
    """A copy of a DataFrame with its columns in the forms rpy2 converts well.

    rpy2 writes Python dates in a column as day numbers counted from year 1,
    and a column of very large whole numbers as text. So a column of
    ``datetime.date`` or ``datetime`` values, or of numpy datetimes, becomes
    text, as :func:`_date_text` writes it, which is how a date names a period
    elsewhere in the wrapper. A time with a time zone is written in the zone
    of its column, and in a column of such times in more than one zone, each
    is written in the zone of the first, so the same instant names the same
    period. A whole number column with a value that does not fit R's integers
    becomes a float column, as R itself stores such numbers as doubles, and
    an unsigned ``uint32`` or ``uint64`` column, which rpy2 cannot convert,
    becomes an integer column when its values fit R's integers. A column of
    text with missing values, written as None, NaN or ``pd.NA``, becomes text
    with None where a value is missing. A column of true and false values
    with missing values, as ``read_csv`` gives it, becomes a nullable boolean
    column, so R gets ``NA`` where a value is missing. A column of Python
    objects that are all numbers (int, float, numpy numbers, ``Decimal`` or
    ``Fraction``), apart from missing values, becomes a float column. A
    categorical column whose categories are not text, such as numbers or
    dates, becomes a categorical column with the text of each category, as
    :func:`_r_labels` writes it, in the same order. A sparse column is made
    dense first. A column of time spans (``timedelta``) becomes a float column
    of the number of days, so 36 hours is 1.5. A column of pandas ``Period``
    values becomes the text label of each period, such as "2020Q1". A float
    column with a missing value (NaN) becomes a nullable float column, so R
    gets ``NA`` and not ``NaN``. The DataFrame given is not changed.
    """
    import datetime
    import decimal
    import fractions

    import numpy as np
    import pandas as pd

    def missing(v):
        return v is None or v is pd.NA or v is pd.NaT or (isinstance(v, (float, np.floating)) and v != v)

    numbers = (int, float, decimal.Decimal, fractions.Fraction, np.integer, np.floating)
    out = df
    limit = 2**31 - 1  # R's NA integer is -2**31, so this is R's range
    for i in range(df.shape[1]):
        col = df.iloc[:, i]
        new = None
        if isinstance(col.dtype, pd.SparseDtype):
            # rpy2 cannot convert a sparse column, and falls back to text
            col = new = col.sparse.to_dense()
        if isinstance(col.dtype, pd.CategoricalDtype):
            categories = list(col.cat.categories)
            labels = _r_labels(categories)
            # rpy2 converts only text categories, and writes others as text
            if not all(isinstance(c, str) for c in categories) and len(set(labels)) == len(labels):
                new = pd.Series(
                    pd.Categorical.from_codes(col.cat.codes, categories=labels, ordered=col.cat.ordered),
                    index=col.index,
                )
        elif isinstance(col.dtype, pd.PeriodDtype):
            new = pd.Series([None if missing(v) else str(v) for v in col], index=col.index, dtype=object)
        elif pd.api.types.is_timedelta64_dtype(col.dtype):
            new = pd.Series(col / pd.Timedelta(days=1), index=col.index, dtype="float64")
        elif pd.api.types.is_datetime64_any_dtype(col.dtype):
            new = pd.Series([_date_text(v) for v in col], index=col.index, dtype=object)
        elif pd.api.types.is_integer_dtype(col.dtype) and not pd.api.types.is_bool_dtype(col.dtype):
            given = col.dropna()
            if len(given) and (given.max() > limit or given.min() < -limit):
                new = pd.Series(col.to_numpy(dtype="float64", na_value=np.nan), index=col.index)
            elif isinstance(col.dtype, np.dtype) and col.dtype.kind == "u" and col.dtype.itemsize >= 4:
                new = col.astype("int32")
        elif col.dtype == object:
            values = col.tolist()
            given = [v for v in values if not missing(v)]
            if given and all(isinstance(v, datetime.date) for v in given):
                zone = _zone_of(given)
                new = pd.Series(
                    [None if missing(v) else _date_text(_in_zone(v, zone)) for v in values],
                    index=col.index, dtype=object,
                )
            elif given and all(isinstance(v, pd.Period) for v in given):
                new = pd.Series([None if missing(v) else str(v) for v in values], index=col.index, dtype=object)
            elif given and all(isinstance(v, (datetime.timedelta, np.timedelta64)) for v in given):
                days = [np.nan if missing(v) else pd.Timedelta(v) / pd.Timedelta(days=1) for v in values]
                new = pd.Series(days, index=col.index, dtype="float64")
            elif given and all(isinstance(v, (bool, np.bool_)) for v in given):
                # rpy2 reads a NaN among true and false as TRUE
                new = pd.Series(pd.array([None if missing(v) else bool(v) for v in values], dtype="boolean"), index=col.index)
            elif given and all(isinstance(v, numbers) and not isinstance(v, (bool, np.bool_)) for v in given):
                # rpy2 writes a column of Python numbers with a None, or of
                # numpy numbers, as text
                new = pd.Series([np.nan if missing(v) else float(v) for v in values], index=col.index, dtype="float64")
            elif given and len(given) < len(values) and all(isinstance(v, str) for v in given):
                new = pd.Series([None if missing(v) else v for v in values], index=col.index, dtype=object)
        final = col if new is None else new
        if isinstance(final.dtype, np.dtype) and final.dtype.kind == "f":
            # rpy2 passes a NaN on as R's NaN, and R's NA is what is missing
            floats = final.to_numpy(dtype="float64")
            nan = np.isnan(floats)
            if nan.any():
                new = pd.Series(pd.arrays.FloatingArray(floats, nan), index=col.index)
        if new is not None:
            if out is df:
                out = df.copy()
            out.isetitem(i, new)
    return out


def _zone_of(values):
    """The time zone of the first time in ``values`` that has one, or None."""
    import datetime

    for v in values:
        if isinstance(v, datetime.datetime) and v.tzinfo is not None:
            return v.tzinfo
    return None


def _in_zone(value, zone):
    """A time with a time zone moved to ``zone``. Any other value is unchanged."""
    import datetime

    if zone is not None and isinstance(value, datetime.datetime) and value.tzinfo is not None:
        return value.astimezone(zone)
    return value


def r_to_py(obj):
    """Convert an R object to a Python-native value.

    NULL -> None, data.frame -> pandas.DataFrame, named vector -> dict,
    UNNAMED vector -> Python list (ALWAYS, even length 1), R list ->
    dict/list (each element converted recursively, so a list of numeric
    vectors round-trips as a list of lists with its nesting intact).
    A vector or a list whose names are not a key for each element, because a
    name is empty, ``NA`` or used twice, becomes a list of ``(name, value)``
    pairs, so no element is lost. An empty name is ``""`` and an ``NA`` name
    is None there.
    Anything that does not convert cleanly (e.g. a fitted glm model) is
    returned as the raw rpy2 object.

    This function deliberately does NOT collapse a length-1 vector to a bare
    scalar: doing so would corrupt the CONTAINER TYPE of semantic vectors
    (``rec_int``, ``intervention_lower_bounds``/``upper_bounds``, grid step
    sizes, a degree-0 cost component, ...) whenever they happen to hold a
    single value. Unwrapping to a scalar is instead applied field-by-field
    in the result marshaling (see :data:`SCALAR_RESULT_FIELDS` and
    :func:`scalarize`) only for fields that are genuinely single-valued.
    """
    s = _ensure()
    ro = s["ro"]
    ri = s["ri"]
    from rpy2.robjects.vectors import (
        FloatVector,
        IntVector,
        BoolVector,
        StrVector,
        ListVector,
        DataFrame,
        FactorVector,
    )

    if _is_null(obj):
        return None

    if isinstance(obj, DataFrame):
        with s["localconverter"](_pandas_converter()):
            frame = ro.conversion.get_conversion().rpy2py(obj)
        # pandas has no NA for a plain integer or bool column, so rpy2 hands
        # R's NA through as its sentinel, -2147483648 or True. Such columns
        # become nullable ones, with NA where R had NA. A text column gets
        # None where R had NA, instead of rpy2's NA_character_ object.
        is_na = ro.baseenv["is.na"]
        for name, col in zip(list(obj.names), list(obj)):
            if isinstance(col, FactorVector) or not isinstance(col, (IntVector, BoolVector, StrVector)):
                continue
            missing = [bool(m) for m in is_na(col)]
            if not any(missing):
                continue
            import pandas as pd

            values = [None if m else v for v, m in zip(frame[name].tolist(), missing)]
            if isinstance(col, StrVector):
                frame[name] = pd.Series(values, index=frame.index, dtype=object)
            else:
                dtype = "boolean" if isinstance(col, BoolVector) else "Int64"
                frame[name] = pd.array(values, dtype=dtype)
        return frame

    if isinstance(obj, FactorVector):
        levels = list(obj.levels)
        out = []
        for code in list(obj):
            # R factor codes are 1-based; NA shows up as a large negative /
            # NA integer.
            try:
                idx = int(code)
            except (TypeError, ValueError):
                out.append(None)
                continue
            out.append(levels[idx - 1] if 1 <= idx <= len(levels) else None)
        return out

    if isinstance(obj, ListVector):
        names = obj.names
        if _is_null(names):
            # Each element is converted on its own, so a length-1 numeric
            # vector element stays a length-1 list -> the list-of-vectors
            # nesting (e.g. cost_list_of_vectors) is preserved, never
            # flattened.
            return [r_to_py(el) for el in obj]
        return _by_name(names, [r_to_py(el) for el in obj])

    if isinstance(obj, (FloatVector, IntVector, BoolVector, StrVector)):
        vals = list(obj)
        # R's NA in an integer, logical or text vector becomes None. A real
        # NA is already a float NaN.
        if not isinstance(obj, FloatVector):
            missing = list(ro.baseenv["is.na"](obj))
            vals = [None if m else v for v, m in zip(vals, missing)]
        names = obj.names
        if not _is_null(names):
            return _by_name(names, vals)
        # A plain (unnamed) vector ALWAYS becomes a Python list, even length
        # 1. Scalar unwrapping is a result-field concern, not a conversion
        # concern (see scalarize / SCALAR_RESULT_FIELDS).
        return vals

    # Fallback: hand back the raw rpy2 object (e.g. a fitted glm model).
    return obj


def _by_name(names, values):
    """The values of a named R vector or list, keyed by their names.

    This is a dict when every name is a key of its own. When a name is empty,
    ``NA`` or used twice, a dict would lose elements, so it is a list of
    ``(name, value)`` pairs instead, with None for an ``NA`` name.
    """
    is_na = _ensure()["ro"].baseenv["is.na"]
    keys = [None if m else str(n) for n, m in zip(list(names), is_na(names))]
    if None in keys or "" in keys or len(set(keys)) < len(keys):
        return list(zip(keys, values))
    return dict(zip(keys, values))


# The R value of the last call_lago() in this context, so a caller such as the
# MCP server can plot the result of lago.sensitivity() or lago.budget(), which
# return Python values
_last_result = contextvars.ContextVar("lago_last_result", default=None)


def last_result():
    """The R value the last :func:`call_lago` returned in this context, or None."""
    return _last_result.get()


@in_r_context
def provenance(result):
    """``r_code`` and ``about`` of an R LAGO result, from ``lago_to_json()``.

    ``r_code`` is the R code that computes the result again, and ``about`` the
    package version and how to cite it. A field the R package does not give,
    as an older version does not, is left out, so a result is never lost over
    it.
    """
    try:
        listed = json.loads(str(_get_rfunc("lago_to_json")(result, confidence_set_rows=False)[0]))
    except Exception:  # noqa: BLE001 - these fields are extra, not essential
        return {}
    return {name: listed[name] for name in ("r_code", "about") if listed.get(name) is not None}


@in_r_context
def plot_png(result, width=7, height=5, dpi=100):
    """The plot of an R LAGO result as ``(png_bytes, note)``, from its ``plot()`` method.

    The plot is drawn on a PNG device in R's temporary folder, whether it is
    a ggplot or drawn with base graphics, and the file is removed after. When
    there is nothing to plot, such as an empty confidence set, the bytes are
    empty and the note gives the reason R gave.
    """
    s = _ensure()
    if "plot_png" not in s:
        # the PNG device is opened first, so a plot drawn with base graphics,
        # as for one component, lands in the file too, and a ggplot is printed
        # on it
        s["plot_png"] = s["ro"].r("""function(x, w, h, dpi) {
          path <- tempfile(fileext = ".png")
          on.exit(unlink(path))
          note <- character(0)
          # whether the drawing started a page: on Windows the PNG device
          # writes a blank file even when nothing is drawn
          started <- FALSE
          mark <- function(...) started <<- TRUE
          hooks <- list(plot.new = getHook("plot.new"), grid.newpage = getHook("grid.newpage"))
          on.exit(for (name in names(hooks)) setHook(name, hooks[[name]], "replace"), add = TRUE)
          setHook("plot.new", mark)
          setHook("grid.newpage", mark)
          type <- if (isTRUE(capabilities("cairo"))) "cairo" else getOption("bitmapType")
          grDevices::png(path, width = w * dpi, height = h * dpi, res = dpi, type = type)
          tryCatch(
            withCallingHandlers({
              p <- plot(x)
              if (inherits(p, "ggplot")) print(p)
            }, message = function(m) {
              note <<- c(note, trimws(conditionMessage(m)))
              invokeRestart("muffleMessage")
            }),
            finally = grDevices::dev.off()
          )
          png <- if (started && file.exists(path)) readBin(path, "raw", file.info(path)$size) else raw(0)
          list(png = png, note = paste(note, collapse = " "))
        }""")
    out = s["plot_png"](result, width, height, dpi)
    png = bytes(out.rx2("png"))
    note = str(out.rx2("note")[0])
    return png, (note or "There is nothing to plot for this result.")


def summary_text(result):
    """The summary of an R LAGO result in plain words, from ``lago_summary_text()``.

    It is None when R cannot give one, so a result is never lost over it.
    """
    try:
        return str(_get_rfunc("lago_summary_text")(result)[0])
    except Exception:  # noqa: BLE001 - the summary is extra, not essential
        return None


def _get_rfunc(name: str):
    """Fetch (and cache) an exported LAGOtrials R function object.

    Uses a plain robjects Function via ``LAGOtrials::name`` so that keyword argument
    names are passed to R verbatim (no underscore/dot signature translation).
    """
    s = _ensure()
    cache = s["rfuncs"]
    if name not in cache:
        cache[name] = s["ro"].r("LAGOtrials::" + name)
    return cache[name]


def build_r_kwargs(kwargs: dict) -> dict:
    """Convert a dict of Python kwargs to a dict of R objects (no R call)."""
    return {k: py_to_r(v) for k, v in _periods_in_data_zone(kwargs).items()}


def _periods_in_data_zone(kwargs: dict) -> dict:
    """The kwargs with the periods given moved to the time zone of the data.

    A period is named by the text of its date and time in the zone of the
    ``period`` column of ``data``. So when that column holds times with a
    time zone, a time with a time zone given as
    ``time_effect_optimization_value``, or among the ``values`` of a
    sensitivity sweep, is moved to that zone first, and the same instant
    names the same period. Any other value is unchanged.
    """
    import pandas as pd

    data = kwargs.get("data")
    if not isinstance(data, pd.DataFrame) or "period" not in data.columns:
        return kwargs
    period = data["period"]
    if isinstance(period, pd.DataFrame):
        return kwargs
    if isinstance(period.dtype, pd.DatetimeTZDtype):
        zone = period.dt.tz
    elif period.dtype == object:
        zone = _zone_of(period.tolist())
    else:
        return kwargs
    if zone is None:
        return kwargs

    def move(value):
        if not _is_sequence(value):
            return _in_zone(value, zone)
        items = list(value)
        if _zone_of(items) is None:
            return value
        return [_in_zone(v, zone) for v in items]

    out = dict(kwargs)
    for name in ("time_effect_optimization_value", "values"):
        if name in out:
            out[name] = move(out[name])
    return out


def python_hint(message: str) -> str:
    """An R error message with its advice for R users put in Python terms.

    R says to drop the names of a vector with ``unname()``. A Python caller
    gives a plain list instead of a pandas Series or a dict.
    """
    import re

    return re.sub(
        r"remove (them|the name) with unname\(\)",
        "give the values without names, as a plain list in place of a pandas Series or a dict",
        message,
    )


def call_lago(name: str, kwargs: dict):
    """Convert kwargs, call the exported LAGOtrials R function, return the R result.

    Each warning the R function gives is issued again as a Python
    :class:`LagoRWarning`, so a caller can read it with
    :func:`warnings.catch_warnings`. When the R function fails, its warnings
    are issued first, and then a :class:`LagoError` (a subclass of
    ``RRuntimeError``) with the R error message is raised. When the R error is
    a refusal of the package, the ``code``, ``argument`` and ``fix`` of the
    error are set, and else they are None.
    """
    s = _ensure()
    rfunc = _get_rfunc(name)
    r_kwargs = build_r_kwargs(kwargs)
    if "call_with_warnings" not in s:
        s["call_with_warnings"] = s["ro"].r(_CALL_WITH_WARNINGS)
    out = s["call_with_warnings"](rfunc, s["ro"].r["list"](**r_kwargs))
    found = _collected.get()
    for message in (str(m) for m in out.rx2("warnings")):
        if found is None:
            # 4 points at the line that called the public function
            warnings.warn(message, LagoRWarning, stacklevel=4)
        elif message not in found:
            found.append(message)
    failed = out.rx2("error")
    if not _is_null(failed):
        # raised after the warnings, so a caller gets both
        fix = _r_text(out.rx2("fix"))
        raise _make_lago_error()(
            python_hint(str(failed[0])),
            code=_r_text(out.rx2("code")),
            argument=_r_text(out.rx2("argument")),
            fix=python_hint(fix) if isinstance(fix, str) else fix,
        )
    value = out.rx2("value")
    _last_result.set(value)
    return value


def r_sensitivity_to_df(result):
    """Convert an R ``lago_sensitivity`` result to a pandas ``DataFrame``.

    ``lago_sensitivity()`` returns a ``data.frame`` that carries an extra S3
    class (``"lago_sensitivity"``). :func:`r_to_py` already maps an R
    ``data.frame`` to a ``pandas.DataFrame``; this thin, well-named wrapper
    reuses it and additionally tolerates the case where the extra class keeps
    rpy2 from tagging the object as a ``DataFrame`` (then :func:`r_to_py`
    yields a column dict, which is rebuilt into a ``DataFrame`` with the column
    order preserved).
    """
    import pandas as pd

    out = r_to_py(result)
    if isinstance(out, dict):
        # A named R list converts to {column_name: list}; the dict preserves
        # the R column order, so the DataFrame keeps value / <components> /
        # rec_int_cost / est_outcome_goal / status in order.
        out = pd.DataFrame({k: v for k, v in out.items()})
    if not isinstance(out, pd.DataFrame):
        raise TypeError(
            "lago_sensitivity() result did not convert to a data.frame; got "
            "{}".format(type(out).__name__)
        )
    # R keeps what each run did beyond its numbers as attributes: whether the
    # goal was out of reach so the shrinking method was used, the goal used,
    # and the error of a failed run. They become columns, so a run that missed
    # its goal or failed does not read as a normal result.
    attr = _ensure()["ro"].r["attr"]
    n = len(out)
    for name in ("shrinking_method_used", "effective_outcome_goal"):
        values = r_to_py(attr(result, name))
        if isinstance(values, list) and len(values) == n:
            # a failed run has NA, which rpy2 gives as its own NA object
            out[name] = [None if _is_na(v) else v for v in values]
    messages = [None] * n
    errors = r_to_py(attr(result, "error_messages"))
    # a dict, or (name, message) pairs when a value was swept twice
    errors = list(errors.values()) if isinstance(errors, dict) else [m for _, m in errors or []]
    # R keeps the message of each failed run in the order of the runs, so the
    # messages go to the failed rows in that order. Matching them by value
    # would also give a message to a run whose value is close to a failed one.
    failed = [i for i, status in enumerate(out["status"]) if status == "error"]
    for i, message in zip(failed, errors):
        messages[i] = python_hint(message)
    # object dtype keeps None for a run that did not fail, where pandas 3
    # would make a text column with NaN
    out["error_message"] = pd.Series(messages, index=out.index, dtype=object)
    # the code of the error of each failed run, when R gives one: None for a
    # run that did not fail and for an error that has no code
    codes = [None] * n
    found = r_to_py(attr(result, "error_codes"))
    found = list(found.values()) if isinstance(found, dict) else [
        c[1] if isinstance(c, (tuple, list)) and len(c) == 2 else c for c in (found or [])
    ]
    if not isinstance(found, list):
        found = [found]
    found = [None if c is None or _is_na(c) else str(c) for c in found]
    # one code per failed run, in the order of the runs, or one per run
    rows = range(n) if len(found) == n else failed
    for i, code in zip(rows, found):
        if i in failed:
            codes[i] = code
    out["error_code"] = pd.Series(codes, index=out.index, dtype=object)
    # R numbers the rows 1, 2, ..., which rpy2 makes a text index
    return out.reset_index(drop=True)


def lago_result_to_dict(result) -> dict:
    """Convert a "lago" result object into a Python dict.

    The fitted ``model`` (an R glm object) does not convert cleanly, so it is
    kept as the raw rpy2 object under ``"model"``. The whole underlying R
    object is stored under ``"_r_object"`` so it can be handed to
    ``lago.lago_report()`` without re-running the optimization.
    """
    out = {}
    names = result.names
    if _is_null(names):
        # Unnamed (unexpected) - convert positionally.
        return {"_r_object": result, "_values": r_to_py(result)}
    for n in list(names):
        val = result.rx2(n)
        if n == "model":
            out["model"] = val  # raw rpy2 glm object
        else:
            # r_to_py never scalar-collapses; unwrap here ONLY for the fields
            # that are genuinely single-valued, so semantic vectors (rec_int,
            # bounds, cost_list_of_vectors, ...) keep their list container even
            # when length 1.
            out[n] = scalarize(str(n), r_to_py(val))
    out["_r_object"] = result
    return out
