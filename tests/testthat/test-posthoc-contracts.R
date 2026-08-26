test_that("declared covariates never become treatment factors or plot facets", {
  set.seed(20260825)
  dat <- expand.grid(
    block = factor(paste0("B", 1:4)),
    nitrogen = factor(c("N0", "N50", "N100", "N150")),
    inoculant = factor(c("Control", "Trichoderma", "Bacillus", "Consortium"))
  )
  dat$initial_height <- rnorm(nrow(dat), mean = 12, sd = 0.6)
  dat$biomass <- 30 +
    5 * as.numeric(dat$nitrogen) +
    2 * as.numeric(dat$inoculant) +
    as.numeric(dat$block) +
    0.2 * dat$initial_height +
    rnorm(nrow(dat), sd = 0.5)

  fit <- fit_experiment(
    data = dat,
    response = "biomass",
    treatment = c("nitrogen", "inoculant"),
    block = "block",
    covariates = "initial_height",
    engine = "base"
  )

  expect_setequal(fit$treatment_factors, c("nitrogen", "inoculant"))
  expect_equal(fit$covariates, "initial_height")

  post <- agri_posthoc(fit)
  post_vars <- setdiff(
    names(post$means_table),
    c("emmean", "SE", "df", "lower.CL", "upper.CL", "Group")
  )
  expect_setequal(post_vars, c("nitrogen", "inoculant"))
  expect_gt(length(unique(post$means_table$Group)), 1L)

  p <- plot_publication(fit)
  expect_false("initial_height" %in% names(p$data))
  expect_s3_class(p, "ggplot")
})

test_that("automatic publication letters follow visual grouping, with explicit override", {
  data("wheat_splitplot", package = "agriDesignR")
  fit <- fit_experiment(
    data = wheat_splitplot,
    response = "grain_yield",
    main_plot = "temperature",
    sub_plot = "genotype",
    block = "block"
  )

  explicit <- agri_posthoc(fit, trt = "temperature", by = "genotype")
  automatic_plot <- plot_publication(
    fit,
    x_var = "genotype",
    group_var = "temperature"
  )

  expect_equal(
    automatic_plot$data$Group_Letters,
    explicit$means_table$Group
  )
  expect_true(all(c("temperature", "genotype") %in% names(automatic_plot$data)))

  supplied <- agri_posthoc(fit, trt = "genotype", by = "temperature")
  supplied_plot <- plot_publication(
    fit,
    x_var = "genotype",
    group_var = "temperature",
    posthoc = supplied
  )
  expect_equal(
    supplied_plot$data$Group_Letters,
    supplied$means_table$Group
  )

  # When trt/by are supplied without mappings, the axes follow that family:
  # levels of trt are shown within each conditioning (by) level.
  directional <- plot_publication(fit, trt = "genotype", by = "temperature")
  expect_equal(directional$labels$x, "temperature")
  expect_equal(directional$labels$fill, "genotype")
  expect_equal(directional$data$Group_Letters, supplied$means_table$Group)
})

test_that("reports rank the same comparison family supplied as post-hoc input", {
  data("wheat_splitplot", package = "agriDesignR")
  fit <- fit_experiment(
    data = wheat_splitplot,
    response = "grain_yield",
    main_plot = "temperature",
    sub_plot = "genotype",
    block = "block"
  )
  post <- agri_posthoc(fit, trt = "genotype", by = "temperature")
  report <- experiment_report(fit, post = post)

  expect_true(grepl("treatment = genotype, conditioned by temperature", report$report_text,
                    fixed = TRUE))
  ranking_table <- report$ranking$ranking_table
  expect_setequal(
    names(ranking_table)[!names(ranking_table) %in% c("Rank", "Mean_Estimate", "SE",
                                                      "Delta_vs_Ctrl", "Percent_Gain",
                                                      "Cohen_d", "Group")],
    c("genotype", "temperature")
  )
})

test_that("compact-letter display preserves overlapping groups", {
  p_mat <- matrix(
    c(1, 0.8, 0.01,
      0.8, 1, 0.8,
      0.01, 0.8, 1),
    nrow = 3,
    dimnames = list(c("A", "B", "C"), c("A", "B", "C"))
  )

  letters_out <- .assign_cld(
    p_mat,
    c(A = 3, B = 2, C = 1),
    alpha = 0.05
  )

  expect_equal(unname(letters_out), c("a", "ab", "b"))
})

test_that("incomplete p-value matrices fail instead of assigning all means to a", {
  p_mat <- matrix(
    c(1, NA_real_,
      NA_real_, 1),
    nrow = 2,
    dimnames = list(c("A", "B"), c("A", "B"))
  )

  expect_error(
    .assign_cld(p_mat, c(A = 2, B = 1)),
    "missing comparisons"
  )
})

test_that("block_as selects fixed or random RCBD terms independently of engine", {
  data("tomato_rcbd", package = "agriDesignR")
  dat <- tomato_rcbd
  dat$block <- droplevels(dat$block)

  fixed <- fit_experiment(
    data = dat,
    response = "fruit_weight",
    treatment = "treatment",
    block = "block",
    covariates = "plant_density",
    block_as = "fixed",
    engine = "base"
  )
  expect_null(fixed$random_formula)
  expect_true("block" %in% all.vars(fixed$fixed_formula))

  random <- suppressWarnings(fit_experiment(
    data = dat,
    response = "fruit_weight",
    treatment = "treatment",
    block = "block",
    covariates = "plant_density",
    block_as = "random",
    engine = "lme4"
  ))
  expect_match(random$random_formula, "\\(1 \\| block\\)")
  expect_false("block" %in% attr(stats::terms(random$fixed_formula), "term.labels"))
  expect_true(inherits(random$model, "lmerMod"))

  automatic <- fit_experiment(
    data = dat,
    response = "fruit_weight",
    treatment = "treatment",
    block = "block",
    covariates = "plant_density",
    block_as = "auto",
    engine = "base"
  )
  expect_match(automatic$random_formula, "\\(1 \\| block\\)")
})

test_that("explicit random block request with four levels is retained and warned", {
  dat <- expand.grid(
    block = factor(paste0("B", 1:4)),
    treatment = factor(c("A", "B"))
  )
  dat$response <- 10 + 3 * as.numeric(dat$treatment) +
    rnorm(nrow(dat), sd = 0.2)

  expect_warning(
    fit <- fit_experiment(
      data = dat,
      response = "response",
      treatment = "treatment",
      block = "block",
      block_as = "random",
      engine = "lme4"
    ),
    "Random block effect requested"
  )
  expect_match(fit$random_formula, "\\(1 \\| block\\)")
  expect_false("block" %in% attr(stats::terms(fit$fixed_formula), "term.labels"))
})

test_that("nlme preserves fixed blocks while retaining whole-plot error", {
  data("wheat_splitplot", package = "agriDesignR")
  fit <- suppressWarnings(fit_experiment(
    data = wheat_splitplot,
    response = "grain_yield",
    main_plot = "temperature",
    sub_plot = "genotype",
    block = "block",
    block_as = "fixed",
    engine = "nlme"
  ))

  expect_true("block" %in% attr(stats::terms(fit$fixed_formula), "term.labels"))
  expect_equal(fit$random_formula, "(1 | block:temperature)")
  post <- agri_posthoc(fit, trt = "genotype", by = "temperature")
  expect_s3_class(post, "agri_posthoc")
})
