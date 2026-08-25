# Robustness, reproducibility, and public object-contract tests.

test_that("check_design rejects malformed inputs with actionable errors", {
  dat <- data.frame(
    response = seq_len(6),
    treatment = factor(c("A", "A", "B", "B", "C", "C")),
    block = factor(rep(c("B1", "B2"), 3))
  )

  expect_error(
    check_design(as.matrix(dat), response = "response", treatment = "treatment"),
    "data.frame"
  )
  expect_error(
    check_design(dat, response = "missing", treatment = "treatment"),
    "not found"
  )
  expect_error(
    check_design(dat, response = "response", treatment = "missing"),
    "Columns not found"
  )
  expect_error(
    check_design(dat, response = "response"),
    "At least one.*treatment"
  )
})

test_that("check_design records missingness and unequal treatment replication", {
  dat <- data.frame(
    response = c(1, NA, NA, NA, 5, 6),
    treatment = factor(c("A", "A", "A", "B", "B", "C")),
    block = factor(c("B1", "B1", "B2", "B1", "B2", "B2"))
  )

  diag <- check_design(
    dat,
    response = "response",
    treatment = "treatment",
    block = "block"
  )

  expect_s3_class(diag, "agri_design_check")
  expect_equal(diag$balance_status, "unbalanced")
  expect_equal(diag$response_audit$n_na, 3)
  expect_equal(diag$response_audit$pct_na, 50)
  expect_true(any(grepl("missingness", diag$warnings, ignore.case = TRUE)))
  expect_equal(diag$treatment_summary$min_rep, 1)
  expect_equal(diag$treatment_summary$max_rep, 3)
})

test_that("single-level treatment is diagnosed and cannot be fitted", {
  dat <- data.frame(
    response = seq_len(6),
    treatment = factor(rep("only_level", 6))
  )

  diag <- check_design(dat, response = "response", treatment = "treatment")
  expect_equal(unname(diag$treatment_summary$levels_per_factor), 1)
  expect_error(
    fit_experiment(
      data = dat,
      response = "response",
      treatment = "treatment",
      engine = "base"
    ),
    "2 or more|contrast|level",
    ignore.case = TRUE
  )
})

test_that("generate_layout validates factor requirements", {
  expect_error(
    generate_layout(design = "CRD", treatments = list(), replications = 3),
    "at least one treatment"
  )
  expect_error(
    generate_layout(
      design = "Split-Plot",
      treatments = list(main = c("A", "B")),
      replications = 3
    ),
    "at least 2"
  )
  expect_error(
    generate_layout(
      design = "Split-Split-Plot",
      treatments = list(main = c("A", "B"), sub = c("S1", "S2")),
      replications = 3
    ),
    "3 factors"
  )
  expect_error(
    generate_layout(
      design = "CRD",
      treatments = list(treatment = character()),
      replications = 3
    )
  )
})

test_that("generate_layout is reproducible and does not alter global RNG state", {
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  old_seed <- if (had_seed) get(".Random.seed", envir = .GlobalEnv) else NULL
  on.exit({
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)

  set.seed(20260825)
  state_before <- get(".Random.seed", envir = .GlobalEnv)
  lay_a <- generate_layout(
    design = "RCBD",
    treatments = list(treatment = c("T1", "T2", "T3")),
    replications = 4,
    seed = 101
  )
  state_after <- get(".Random.seed", envir = .GlobalEnv)

  expect_identical(state_after, state_before)

  lay_b <- generate_layout(
    design = "RCBD",
    treatments = list(treatment = c("T1", "T2", "T3")),
    replications = 4,
    seed = 101
  )
  lay_c <- generate_layout(
    design = "RCBD",
    treatments = list(treatment = c("T1", "T2", "T3")),
    replications = 4,
    seed = 102
  )

  expect_identical(lay_a$layout_table, lay_b$layout_table)
  expect_false(identical(lay_a$layout_table, lay_c$layout_table))
})

test_that("RCBD and CRD layouts preserve treatment replication contracts", {
  lay_rcbd <- generate_layout(
    design = "RCBD",
    treatments = list(treatment = c("T1", "T2", "T3")),
    replications = 4,
    seed = 77
  )
  rcbd <- lay_rcbd$layout_table

  expect_equal(nrow(rcbd), 12)
  expect_equal(length(unique(rcbd$Plot_ID)), nrow(rcbd))
  expect_true(all(table(rcbd$Block) == 3))
  expect_true(all(with(rcbd, table(Block, treatment)) == 1))
  expect_true(all(is.na(rcbd$response_value)))

  lay_crd <- generate_layout(
    design = "CRD",
    treatments = list(
      temperature = c("Control", "Heat"),
      genotype = c("G1", "G2")
    ),
    replications = 5,
    seed = 78
  )
  crd <- lay_crd$layout_table

  expect_equal(nrow(crd), 20)
  expect_equal(length(unique(crd$Plot_ID)), nrow(crd))
  expect_true(all(with(crd, table(temperature, genotype)) == 5))
  expect_setequal(unique(crd$Rep), seq_len(5))
})

test_that("split layouts contain complete nested treatment cells per block", {
  lay_sp <- generate_layout(
    design = "Split-Plot",
    treatments = list(
      temperature = c("Control", "Heat"),
      genotype = c("G1", "G2", "G3")
    ),
    replications = 3,
    seed = 79
  )
  sp <- lay_sp$layout_table

  expect_equal(nrow(sp), 18)
  expect_true(all(with(sp, table(Block, temperature)) == 3))
  expect_true(all(with(sp, table(Block, temperature, genotype)) == 1))
  expect_true(all(sp$Sub_Plot_Pos %in% 1:3))

  lay_ssp <- generate_layout(
    design = "Split-Split-Plot",
    treatments = list(
      temperature = c("Control", "Heat"),
      irrigation = c("WW", "Drought"),
      genotype = c("G1", "G2")
    ),
    replications = 3,
    seed = 80
  )
  ssp <- lay_ssp$layout_table

  expect_equal(nrow(ssp), 24)
  expect_true(all(with(ssp, table(Block, temperature, irrigation, genotype)) == 1))
  expect_true(all(ssp$Sub_Sub_Plot_Pos %in% 1:2))
})

test_that("repeated-measures design is diagnosed and fitted with subject random effect", {
  data("maize_repeated", package = "agriDesignR")

  diag <- check_design(
    maize_repeated,
    response = "biomass",
    treatment = "irrigation",
    time = "week",
    subject = "pot"
  )

  expect_equal(
    diag$design_type,
    "Repeated-Measures Completely Randomized Design (RM-CRD)"
  )
  expect_equal(diag$repeated_summary$n_timepoints, 5)
  expect_equal(diag$repeated_summary$n_subjects, 12)
  expect_equal(diag$repeated_summary$missing_timepoints, 0)

  fit <- fit_experiment(
    data = maize_repeated,
    response = "biomass",
    treatment = "irrigation",
    time = "week",
    subject = "pot",
    engine = "lme4"
  )

  expect_s3_class(fit, "agri_fitted_model")
  expect_true(inherits(fit$model, "lmerMod"))
  expect_match(fit$random_formula, "pot")
  expect_true(all(c("irrigation", "week") %in% all.vars(fit$fixed_formula)))
})

test_that("incomplete repeated-measures cells are reported", {
  data("maize_repeated", package = "agriDesignR")
  incomplete <- maize_repeated[
    !(maize_repeated$pot == "Pot_01" & maize_repeated$week == "W5"),
    ,
    drop = FALSE
  ]

  diag <- check_design(
    incomplete,
    response = "biomass",
    treatment = "irrigation",
    time = "week",
    subject = "pot"
  )

  expect_equal(diag$repeated_summary$missing_timepoints, 1)
  expect_false(diag$repeated_summary$is_regular)
  expect_true(any(grepl("missing subject-time", diag$warnings, fixed = TRUE)))
})

test_that("split-split-plot topology and mixed model branch are supported", {
  data("maize_3way_factorial", package = "agriDesignR")

  diag <- check_design(
    maize_3way_factorial,
    response = "biomass",
    main_plot = "temperature",
    sub_plot = "irrigation",
    sub_sub_plot = "genotype",
    block = "block"
  )
  expect_equal(diag$design_type, "Split-Split-Plot Design (Parcelas Sub-Subdivididas)")
  expect_equal(diag$hierarchy_summary$main_plot_levels, 2)
  expect_equal(diag$hierarchy_summary$sub_plot_levels, 2)
  expect_equal(diag$hierarchy_summary$sub_sub_plot, "genotype")

  fit <- fit_experiment(
    data = maize_3way_factorial,
    response = "biomass",
    main_plot = "temperature",
    sub_plot = "irrigation",
    sub_sub_plot = "genotype",
    block = "block",
    engine = "lme4"
  )
  expect_s3_class(fit, "agri_fitted_model")
  expect_true(inherits(fit$model, "lmerMod"))
  expect_true(all(c("temperature", "irrigation", "genotype") %in% all.vars(fit$fixed_formula)))
})

test_that("base Gaussian, Poisson, and non-parametric branches return stable contracts", {
  data("maize_3way_factorial", package = "agriDesignR")
  fit_lm <- fit_experiment(
    data = maize_3way_factorial,
    response = "biomass",
    treatment = c("temperature", "irrigation", "genotype"),
    block = "block",
    engine = "base"
  )
  expect_s3_class(fit_lm, "agri_fitted_model")
  expect_equal(fit_lm$engine, "base")
  expect_true(inherits(fit_lm$model, "lm"))
  expect_true(is.data.frame(fit_lm$anova_table))

  data("fungicide_crd", package = "agriDesignR")
  fit_pois <- fit_experiment(
    data = fungicide_crd,
    response = "spore_count",
    treatment = "dose",
    engine = "base",
    family = "poisson"
  )
  expect_equal(fit_pois$family, "poisson")
  expect_true(inherits(fit_pois$model, "glm"))
  expect_equal(fit_pois$model$family$family, "poisson")

  fit_np <- fit_experiment(
    data = fungicide_crd,
    response = "spore_count",
    treatment = "dose",
    engine = "nonparametric"
  )
  expect_equal(fit_np$model$method, "Kruskal-Wallis rank sum test")
  expect_equal(fit_np$assumptions$overall_status, "NONPARAMETRIC_FIT")
  expect_true(is.data.frame(fit_np$anova_table))
})

test_that("diagnostic plot aligns residuals after omitted observations", {
  data("tomato_rcbd", package = "agriDesignR")
  fit <- fit_experiment(
    data = tomato_rcbd,
    response = "fruit_weight",
    treatment = "treatment",
    block = "block",
    engine = "lm"
  )
  expect_no_error(plot(fit))
})

test_that("non-syntactic column names are quoted across public formulas", {
  dat <- data.frame(
    `yield value` = c(10, 12, 9, 11, 13, 8, 10, 14, 9, 12, 11, 13),
    `treatment group` = factor(rep(c("A", "B"), 6)),
    `block group` = factor(rep(seq_len(3), each = 4)),
    check.names = FALSE
  )

  suggested <- suggest_model(
    data = dat,
    response = "yield value",
    treatment = "treatment group",
    block = "block group"
  )
  expect_match(deparse(suggested$fixed_formula), "`yield value`")

  fit <- fit_experiment(
    data = dat,
    response = "yield value",
    treatment = "treatment group",
    block = "block group",
    engine = "base"
  )
  expect_s3_class(fit, "agri_fitted_model")
  expect_no_error(agri_posthoc(fit, trt = "treatment group"))
  expect_no_error(calc_design_efficiency(fit))
  expect_no_error(plot_publication(fit, facet_var = "block group"))
})

test_that("family validation rejects unsupported response ranges", {
  proportion_data <- data.frame(
    response = c(0, 0.2, 0.8, 1),
    treatment = factor(c("A", "A", "B", "B"))
  )
  diag <- check_design(proportion_data, response = "response", treatment = "treatment")
  expect_true(diag$response_audit$has_proportion_boundary)
  expect_equal(suggest_model(diag)$suggested_family, "gaussian")
  expect_error(
    fit_experiment(
      data = proportion_data,
      response = "response",
      treatment = "treatment",
      engine = "glmmTMB",
      family = "beta"
    ),
    "strictly between 0 and 1"
  )

  count_data <- data.frame(
    response = c(0, 1.5, 2, 3),
    treatment = factor(c("A", "A", "B", "B"))
  )
  expect_error(
    fit_experiment(
      data = count_data,
      response = "response",
      treatment = "treatment",
      engine = "base",
      family = "poisson"
    ),
    "non-negative integer"
  )

  constant_counts <- data.frame(
    response = rep(20, 6),
    treatment = factor(rep(c("A", "B"), each = 3))
  )
  constant_diag <- check_design(constant_counts, response = "response", treatment = "treatment")
  expect_equal(constant_diag$response_audit$n_unique, 1L)
  expect_equal(suggest_model(constant_diag)$suggested_family, "gaussian")
})

test_that("singular random-effect fit is surfaced in assumption audit", {
  dat <- expand.grid(
    block = factor(paste0("B", 1:3)),
    treatment = factor(c("A", "B"))
  )
  dat$response <- ifelse(dat$treatment == "A", 10, 20) +
    c(-0.10, 0.10, -0.05, 0.05, -0.08, 0.08)

  diag <- check_design(dat, response = "response", treatment = "treatment", block = "block")
  sugg <- suggest_model(diag, block_as = "random")
  fit <- fit_experiment(object = sugg, data = dat, engine = "lme4")

  expect_true(inherits(fit$model, "lmerMod"))
  expect_true(is.logical(fit$assumptions$singularity$is_singular))
  expect_true(fit$assumptions$singularity$is_singular)
})
