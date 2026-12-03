# cran-comments

## Submission

This is an update of LAGOtrials 1.2.0.

It fixes the test failure in the valgrind check that CRAN asked us to correct
before 2027-01-11. One test in `tests/testthat/test-hunt-fixes.R` checked that
a call finished in under 30 seconds, and under valgrind it took 233 seconds.
That check is removed: the test still checks the result, and a search that
never ends would still hang it. No test checks an elapsed time now, and a new
test makes sure none does.

It also fixes many bugs found since 1.2.0, and adds functions for programs
such as AI agents: `lago_check_settings()`, `lago_as_list()`,
`lago_to_json()`, `lago_summary_text()` and `lago_error_codes()`. `jsonlite`
moves from Suggests to Imports. The changes are listed in NEWS.md.

## Test environments

* Local: R 4.5.3 on x86_64 Linux (Amazon Linux 2023), `R CMD check --as-cran`.
* Local: Ubuntu 26.04 with OpenBLAS, the test suite.
* GitHub Actions: macOS (release), Windows (release), and Linux (devel,
  release, oldrel-1) via the standard `r-lib/actions` R-CMD-check workflow.
  All pass.
* win-builder: R-devel (2026-11-17 r90926) and R-release (4.6.2). Both give
  1 NOTE, a possibly misspelled word in DESCRIPTION ("quasibinomial"), which
  is now reworded with dictionary words.

## R CMD check results

There were no ERRORs or WARNINGs.

The local check (`R CMD check --as-cran`) gives NOTEs from the local
environment only:

* CRAN incoming feasibility.
* Future file timestamps: "unable to verify current time", because the time
  server is unreachable from the local network.
* HTML version of manual: "Skipping checking math rendering: package 'V8'
  unavailable", because V8 is not installed locally.
* Compilation flags: "Compilation used the following non-portable flag(s):
  -Werror=format-security -Wp,-D_FORTIFY_SOURCE=2 -Wp,-D_GLIBCXX_ASSERTIONS
  -march=x86-64-v2". These flags come from the local system R's compiler
  configuration, not from the package. The package's own `src/` sets no
  compiler flags, so this note does not reproduce on CRAN.

## Reverse dependencies

There are no reverse dependencies.
