test_that("fit_experiment fits Split-Plot model with lmer and extracts Type III ANOVA", {
  data("wheat_splitplot", package = "agriDesignR")
  
  fit <- fit_experiment(
    data = wheat_splitplot,
    response = "grain_yield",
    main_plot = "temperature",
    sub_plot = "genotype",
    block = "block"
  )
  
  expect_s3_class(fit, "agri_fitted_model")
  expect_equal(fit$engine, "lme4")
  expect_true(inherits(fit$model, "lmerMod"))
  expect_true(!is.null(fit$anova_table))
  expect_true("temperature" %in% rownames(fit$anova_table) || "temperature:genotype" %in% rownames(fit$anova_table))
  expect_true(is.numeric(fit$assumptions$normality$shapiro_p))
})

test_that("fit_experiment handles RCBD with covariates and missing values", {
  data("tomato_rcbd", package = "agriDesignR")
  
  fit <- fit_experiment(
    data = tomato_rcbd,
    response = "fruit_weight",
    treatment = "treatment",
    block = "block",
    covariates = "plant_density"
  )
  
  expect_s3_class(fit, "agri_fitted_model")
  expect_true("plant_density" %in% rownames(fit$anova_table))
  expect_true(fit$assumptions$homoscedasticity$status %in% c("PASSED", "ACCEPTABLE", "VIOLATION"))
})

test_that("fit_experiment fits Poisson count GLM for fungicide dataset", {
  data("fungicide_crd", package = "agriDesignR")
  
  fit <- fit_experiment(
    data = fungicide_crd,
    response = "spore_count",
    treatment = "dose",
    family = "poisson"
  )
  
  expect_s3_class(fit, "agri_fitted_model")
  expect_equal(fit$family, "poisson")
  expect_true(!is.null(fit$assumptions$overdispersion))
})

test_that("fit_experiment anova method extracts table cleanly", {
  data("wheat_splitplot", package = "agriDesignR")
  fit <- fit_experiment(
    data = wheat_splitplot,
    response = "grain_yield",
    main_plot = "temperature",
    sub_plot = "genotype",
    block = "block"
  )
  
  an_tab <- anova(fit)
  expect_true(nrow(an_tab) >= 3)
})
