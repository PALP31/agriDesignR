test_that("calc_design_efficiency computes relative efficiency for RCBD and Split-Plot", {
  data("wheat_splitplot", package = "agriDesignR")
  fit <- fit_experiment(
    data = wheat_splitplot,
    response = "grain_yield",
    main_plot = "temperature",
    sub_plot = "genotype",
    block = "block"
  )
  
  eff <- calc_design_efficiency(fit)
  expect_s3_class(eff, "agri_design_efficiency")
  expect_true(eff$relative_efficiency_pct > 50)
  expect_true(!is.null(eff$interpretation))
})

test_that("agri_ranking calculates effect sizes and rankings correctly", {
  data("tomato_rcbd", package = "agriDesignR")
  fit <- fit_experiment(
    data = tomato_rcbd,
    response = "fruit_weight",
    treatment = "treatment",
    block = "block"
  )
  
  rnk <- agri_ranking(fit, trt = "treatment", control = "N0_Control")
  expect_s3_class(rnk, "agri_ranking")
  expect_equal(rnk$control_level, "N0_Control")
  expect_equal(nrow(rnk$ranking_table), 4)
  expect_true("Percent_Gain" %in% names(rnk$ranking_table))
  expect_true("Cohen_d" %in% names(rnk$ranking_table))
})

test_that("plot_publication creates a valid ggplot object", {
  data("wheat_splitplot", package = "agriDesignR")
  fit <- fit_experiment(
    data = wheat_splitplot,
    response = "grain_yield",
    main_plot = "temperature",
    sub_plot = "genotype",
    block = "block"
  )
  
  p <- plot_publication(fit, type = "bar", palette = "forest")
  expect_s3_class(p, "ggplot")
})

test_that("experiment_report synthesizes complete scientific narrative", {
  data("wheat_splitplot", package = "agriDesignR")
  fit <- fit_experiment(
    data = wheat_splitplot,
    response = "grain_yield",
    main_plot = "temperature",
    sub_plot = "genotype",
    block = "block"
  )
  
  temp_file <- tempfile(fileext = ".md")
  rep_obj <- experiment_report(fit, output_file = temp_file)
  
  expect_s3_class(rep_obj, "agri_report")
  expect_true(file.exists(temp_file))
  expect_true(grepl("Experimental Topology", rep_obj$report_text))
  expect_true(grepl("Analysis of Variance", rep_obj$report_text))
  
  unlink(temp_file)
})
