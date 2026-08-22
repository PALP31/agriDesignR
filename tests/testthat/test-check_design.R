test_that("check_design correctly identifies Split-Plot design and balance", {
  data("wheat_splitplot", package = "agriDesignR")
  
  diag <- check_design(
    data = wheat_splitplot,
    response = "grain_yield",
    main_plot = "temperature",
    sub_plot = "genotype",
    block = "block"
  )
  
  expect_s3_class(diag, "agri_design_check")
  expect_equal(diag$design_type, "Split-Plot Design (Parcelas Divididas)")
  expect_equal(diag$balance_status, "balanced")
  expect_equal(diag$hierarchy_summary$df_error_a, 3) # (4-1)*(2-1) = 3
  expect_equal(diag$hierarchy_summary$df_error_b, 24) # 2*(4-1)*(5-1) = 24
})

test_that("check_design detects unbalance and missing values", {
  data("tomato_rcbd", package = "agriDesignR")
  
  diag <- check_design(
    data = tomato_rcbd,
    response = "fruit_weight",
    treatment = "treatment",
    block = "block",
    covariates = "plant_density"
  )
  
  expect_s3_class(diag, "agri_design_check")
  expect_true(diag$response_audit$n_na > 0)
  expect_equal(diag$blocking_summary$n_blocks, 5)
  expect_true(!is.null(diag$covariates_summary$plant_density))
})

test_that("check_design detects count response and Poisson candidate", {
  data("fungicide_crd", package = "agriDesignR")
  
  diag <- check_design(
    data = fungicide_crd,
    response = "spore_count",
    treatment = "dose"
  )
  
  expect_equal(diag$design_type, "Completely Randomized Design (CRD / DCA)")
  expect_true(diag$response_audit$is_integer_like)
  expect_match(diag$response_audit$suggested_family, "poisson")
})
