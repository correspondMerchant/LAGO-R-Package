"""Shared pytest fixtures for the lagotrials wrapper tests.

These tests EMBED R via rpy2 and require the LAGOtrials R package to be installed.
If R / rpy2 / LAGOtrials cannot be reached, the whole test module is skipped with a
clear reason rather than erroring.
"""
import os
import warnings

import pytest


def _missing(reason):
    """Skip the tests that need R, or fail them in CI, where R must be there.

    The python-test workflow sets LAGO_REQUIRE_R=1, so a broken setup fails the
    job instead of passing it with every test skipped.
    """
    if os.environ.get("LAGO_REQUIRE_R") == "1":
        pytest.fail(reason)
    pytest.skip(reason)


@pytest.fixture(scope="session")
def ro():
    try:
        import rpy2.robjects as ro
    except Exception as exc:  # pragma: no cover - environment guard
        _missing(f"rpy2 is not importable: {exc}")
    try:
        from rpy2.robjects.packages import importr
        importr("LAGOtrials")
    except Exception as exc:  # pragma: no cover - environment guard
        _missing(f"LAGOtrials R package not importable via rpy2: {exc}")
    return ro


@pytest.fixture(scope="session")
def bb_data(ro):
    """R's built-in LAGOtrials BB_data as a pandas DataFrame."""
    from rpy2.robjects.packages import importr, data
    from rpy2.robjects import pandas2ri
    from rpy2.robjects.conversion import localconverter

    lagor = importr("LAGOtrials")
    bb_r = data(lagor).fetch("BB_data")["BB_data"]
    with localconverter(ro.default_converter + pandas2ri.converter):
        return ro.conversion.get_conversion().rpy2py(bb_r)


@pytest.fixture(scope="session")
def infert(ro):
    """R's built-in infert dataset as a pandas DataFrame."""
    from rpy2.robjects import pandas2ri
    from rpy2.robjects.conversion import localconverter

    infert_r = ro.r("infert")
    with localconverter(ro.default_converter + pandas2ri.converter):
        return ro.conversion.get_conversion().rpy2py(infert_r)


@pytest.fixture(autouse=True)
def _silence_r_warnings():
    """LAGOtrials emits expected data/model-fit warnings; keep test output clean."""
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        yield


# Every result a test gets from a tool of the MCP server, when it succeeds, is
# checked against the output schema of the tool, so a field the schema does
# not allow fails the test that made it.
@pytest.fixture(autouse=True)
def _results_fit_output_schemas(monkeypatch):
    import sys

    server = sys.modules.get("lago.mcp_server")
    if server is None:
        yield
        return
    import functools

    import jsonschema

    from lago.output_schemas import OUTPUT_SCHEMAS

    def check(name, out):
        if isinstance(out, dict) and "error" not in out:
            out = {k: v for k, v in out.items() if k != "_plot_png"}
            jsonschema.validate(out, OUTPUT_SCHEMAS[name])

    for name in OUTPUT_SCHEMAS:
        fn = getattr(server, name)

        def checked(*args, _fn=fn, _name=name, **kwargs):
            out = _fn(*args, **kwargs)
            check(_name, out)
            return out

        monkeypatch.setattr(server, name, functools.wraps(fn)(checked))

    call_tool = server.mcp.call_tool

    async def checked_call(name, arguments):
        result = await call_tool(name, arguments)
        content = getattr(result, "structuredContent", None)
        if name in OUTPUT_SCHEMAS and not getattr(result, "isError", True):
            assert content is not None, f"{name} sent no structured content"
            jsonschema.validate(content, OUTPUT_SCHEMAS[name])
        return result

    monkeypatch.setattr(server.mcp, "call_tool", checked_call)
    yield
