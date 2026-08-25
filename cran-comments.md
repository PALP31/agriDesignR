## agriDesignR 0.2.0

This release improves package checks, reproducibility, documentation, and
cross-platform continuous integration. The public API from version 0.1.0 is
preserved.

## Test environments

Checks are run locally and in GitHub Actions on:

* R release on Ubuntu, macOS, and Windows;
* R oldrel-1 on Ubuntu;
* R-devel on Ubuntu.

## R CMD check results

The clean source tarball was checked with:

```sh
R CMD check --no-manual --as-cran agriDesignR_0.2.0.tar.gz
```

Result: **0 errors, 0 warnings, 0 notes** (`Status: OK`). The local run
disabled remote incoming checks and the system-clock check because the
isolated build environment cannot reach CRAN/Bioconductor; GitHub Actions
runs the same check with network access on every push and pull request.

## Downstream dependencies

There are no known reverse dependencies for this GitHub release.

## Notes for release maintainers

Do not tag the release until the matrix checks, coverage workflow, examples,
tests, vignettes, and Shiny launch-path smoke test remain green.
