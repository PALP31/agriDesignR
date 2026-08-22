test_that("plan_experiment correctly recommends RCBD for greenhouse tables", {
  plan <- plan_experiment(
    setting = "greenhouse",
    treatments = list(fertilizer = c("N0", "N50", "N100")),
    spatial_gradients = "table_to_table"
  )
  
  expect_s3_class(plan, "agri_plan_recommendation")
  expect_match(plan$recommended_design, "Randomized Complete Block Design")
  expect_true(plan$min_replications >= 3)
  expect_match(plan$model_formula_preview, "\\(1 \\| block\\)")
})

test_that("plan_experiment recommends Split-Plot when physical constraints exist", {
  plan_sp <- plan_experiment(
    setting = "greenhouse",
    treatments = list(temp = c("22C", "36C"), geno = paste0("G", 1:5)),
    whole_plot_factor = "temp",
    sub_plot_factor = "geno",
    spatial_gradients = "table_to_table"
  )
  
  expect_match(plan_sp$recommended_design, "Split-Plot")
  expect_match(plan_sp$model_formula_preview, "\\(1 \\| block:temp\\)")
})

test_that("plan_experiment supports 3-way factorial and Split-Split-Plot", {
  plan_3w <- plan_experiment(
    setting = "greenhouse",
    treatments = list(
      temp = c("22C", "36C"),
      irrigation = c("WW", "Drought"),
      genotype = paste0("G", 1:4)
    ),
    whole_plot_factor = "temp",
    sub_plot_factor = "irrigation",
    sub_sub_plot_factor = "genotype",
    spatial_gradients = "table_to_table"
  )
  
  expect_equal(plan_3w$n_factors, 3)
  expect_equal(plan_3w$total_combinations, 16) # 2 * 2 * 4 = 16
  expect_match(plan_3w$recommended_design, "Split-Split-Plot")
})

test_that("generate_layout creates valid randomized planting tables", {
  lay_rcbd <- generate_layout(
    design = "RCBD",
    treatments = list(treatment = c("T1", "T2", "T3", "T4")),
    replications = 4,
    seed = 123
  )
  
  expect_s3_class(lay_rcbd, "agri_layout")
  expect_equal(nrow(lay_rcbd$layout_table), 16)
  expect_true("Plot_ID" %in% names(lay_rcbd$layout_table))
  expect_true("Block" %in% names(lay_rcbd$layout_table))
  expect_true("response_value" %in% names(lay_rcbd$layout_table))
})

test_that("generate_layout creates 3-way factorial and Split-Split-Plot layouts", {
  lay_3w <- generate_layout(
    design = "Split-Split-Plot",
    treatments = list(
      temp = c("22C", "36C"),
      irrig = c("WW", "Drought"),
      geno = paste0("G", 1:3)
    ),
    replications = 3,
    seed = 42
  )
  
  expect_equal(nrow(lay_3w$layout_table), 36) # 2 * 2 * 3 * 3 = 36
  expect_true("Sub_Plot" %in% names(lay_3w$layout_table))
  expect_true("Sub_Sub_Plot_Pos" %in% names(lay_3w$layout_table))
})

test_that("3-way factorial post-experiment modeling and simple effects work smoothly", {
  data("maize_3way_factorial", package = "agriDesignR", envir = environment())
  
  fit_3w <- fit_experiment(
    data = maize_3way_factorial,
    response = "biomass",
    treatment = c("temperature", "irrigation", "genotype"),
    block = "block"
  )
  
  expect_s3_class(fit_3w, "agri_fitted_model")
  expect_equal(length(fit_3w$treatment_factors), 3)
  
  # Simple effects: compare genotypes within temperature x irrigation slices
  post_slices <- agri_posthoc(fit_3w, trt = "genotype", by = c("temperature", "irrigation"))
  expect_s3_class(post_slices, "agri_posthoc")
  expect_equal(nrow(post_slices$means_table), 12) # 3 genos * 2 temps * 2 irrigs = 12
  expect_true("Group" %in% names(post_slices$means_table))
  
  # 3-way publication plot with faceting
  p_3w <- plot_publication(fit_3w, type = "bar", x_var = "genotype", group_var = "irrigation", facet_var = "temperature")
  expect_s3_class(p_3w, "ggplot")
})
