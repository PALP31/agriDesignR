# Publication-Ready High-Contrast Scientific Figures for Experimental Designs

Generates publication-ready figures (bars or points with SE/CI error
bars and compact letter displays) styled for high-impact journals
(Nature, Crop Science, JXB). Supports single-factor, 2-way factorial
(grouped bars), and 3-way factorial (grouped and faceted) designs.

## Usage

``` r
plot_publication(
  object,
  type = c("bar", "point"),
  error_bar = c("se", "ci"),
  palette = c("okabe_ito", "forest", "academic_dark", "grayscale"),
  x_var = NULL,
  group_var = NULL,
  facet_var = NULL,
  title = NULL,
  xlab = NULL,
  ylab = NULL
)
```

## Arguments

- object:

  An object of class \`"agri_fitted_model"\`, \`"agri_posthoc"\`, or
  \`"agri_ranking"\`.

- type:

  Plot type: \`"bar"\` (column plot with error bars) or \`"point"\`
  (point + error bar).

- error_bar:

  Statistic for error bars: \`"se"\` (Standard Error) or \`"ci"\` (95%
  Confidence Interval).

- palette:

  Academic color palette: \`"okabe_ito"\`, \`"forest"\`,
  \`"academic_dark"\`, or \`"grayscale"\`.

- x_var:

  Optional character name of factor to place on X-axis.

- group_var:

  Optional character name of factor for color fill / grouping.

- facet_var:

  Optional character name of factor for panel faceting.

- title:

  Optional plot title. If \`NULL\`, auto-generated.

- xlab:

  Optional X-axis title.

- ylab:

  Optional Y-axis title.

## Value

A \`ggplot2\` plot object that can be further customized or saved with
[`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html).

## Examples

``` r
data(wheat_splitplot, package = "agriDesignR")
fit <- fit_experiment(
  data = wheat_splitplot,
  response = "grain_yield",
  main_plot = "temperature",
  sub_plot = "genotype",
  block = "block"
)
# 2-way factorial grouped plot:
p2 <- plot_publication(fit, type = "bar", x_var = "genotype", group_var = "temperature")
# print(p2)
```
