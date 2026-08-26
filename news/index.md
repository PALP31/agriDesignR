# Changelog

## agriDesignR 0.2.0 (development)

### Quality and reproducibility

- Add continuous integration checks with `R CMD check --as-cran` on
  Linux, macOS, and Windows, including release, previous-release, and
  development R.
- Add automated test-coverage reporting through `covr` and Codecov.
- Expand user-facing documentation with four package vignettes covering
  design planning, mixed models, diagnostics and remedies, and the Shiny
  app.
- Add contributor guidance, issue templates, and CRAN release notes.

### Documentation

- Add a pkgdown site configuration with grouped reference documentation.
- Replace the static test-count badge in the README with live CI and
  coverage badges.

### Compatibility

- Existing calls and S3 classes from version 0.1.0 remain compatible.
- Add explicit block_as control for fixed versus random blocking and
  publication-plot post-hoc controls.
- Correct treatment/covariate role propagation and compact-letter
  displays, including overlapping groups and simple-effect comparisons.

## agriDesignR 0.1.0

- Initial GitHub release with experimental design planning, randomized
  layouts, model fitting, diagnostics, post-hoc comparisons, remedies,
  publication plots, reports, and a Shiny interface.
