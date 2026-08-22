test_that("suggest_model generates correct split-plot mixed model syntax", {
  data("wheat_splitplot", package = "agriDesignR")
  
  diag <- check_design(
    data = wheat_splitplot,
    response = "grain_yield",
    main_plot = "temperature",
    sub_plot = "genotype",
    block = "block"
  )
  
  sugg <- suggest_model(diag)
  expect_s3_class(sugg, "agri_suggested_model")
  expect_equal(sugg$recommended_engine, "lme4")
  expect_match(sugg$call_lme4, "temperature \\* genotype")
  expect_match(sugg$call_lme4, "\\(1 \\| block:temperature\\)")
  expect_match(sugg$df_method, "Kenward-Roger")
})

test_that("suggest_model generates GLM/GLMM for count data", {
  data("fungicide_crd", package = "agriDesignR")
  
  sugg <- suggest_model(
    data = fungicide_crd,
    response = "spore_count",
    treatment = "dose"
  )
  
  expect_equal(sugg$suggested_family, "poisson")
  expect_match(sugg$call_lme4, "stats::glm")
})
