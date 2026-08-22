test_that("agri_posthoc executes Tukey test with emmeans on Split-Plot LMM", {
  data("wheat_splitplot", package = "agriDesignR")
  
  fit <- fit_experiment(
    data = wheat_splitplot,
    response = "grain_yield",
    main_plot = "temperature",
    sub_plot = "genotype",
    block = "block"
  )
  
  post <- agri_posthoc(fit, trt = "genotype", method = "tukey")
  expect_s3_class(post, "agri_posthoc")
  expect_equal(nrow(post$means_table), 5)
  expect_true("emmean" %in% names(post$means_table) || "Mean" %in% names(post$means_table))
  expect_true(nrow(post$contrasts_table) == 10) # 5*4/2 = 10 pairwise comparisons
})

test_that("agri_posthoc executes non-parametric Dunn/Wilcoxon test on Kruskal-Wallis model", {
  data("fungicide_crd", package = "agriDesignR")
  
  fit_np <- fit_experiment(
    data = fungicide_crd,
    response = "spore_count",
    treatment = "dose",
    engine = "nonparametric"
  )
  
  post_np <- agri_posthoc(fit_np, method = "dunn")
  expect_s3_class(post_np, "agri_posthoc")
  expect_true(post_np$is_nonparametric)
  expect_equal(nrow(post_np$means_table), 6)
  expect_true("Median" %in% names(post_np$means_table))
})
