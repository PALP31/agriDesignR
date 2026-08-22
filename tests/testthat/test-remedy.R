test_that("remedy executes Box-Cox transformation and returns comparative table", {
  data("wheat_splitplot", package = "agriDesignR")
  
  fit <- fit_experiment(
    data = wheat_splitplot,
    response = "grain_yield",
    main_plot = "temperature",
    sub_plot = "genotype",
    block = "block"
  )
  
  rem <- remedy(fit, method = "boxcox")
  expect_s3_class(rem, "agri_remedy")
  expect_true(!is.null(rem$remedied_fit))
  expect_true(nrow(rem$comparison_table) >= 5)
})

test_that("remedy executes varIdent heterogeneous variance modeling via nlme", {
  data("tomato_rcbd", package = "agriDesignR")
  
  fit <- fit_experiment(
    data = tomato_rcbd,
    response = "fruit_weight",
    treatment = "treatment",
    block = "block"
  )
  
  rem_var <- remedy(fit, method = "varIdent")
  expect_s3_class(rem_var, "agri_remedy")
  expect_equal(rem_var$remedied_fit$engine, "nlme")
})
