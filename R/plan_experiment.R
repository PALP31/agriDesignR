#' Pre-Experimental Design Assistant & Topology Recommender (A Priori Planning)
#'
#' Guides researchers before conducting an experiment in a greenhouse, field, or growth chamber.
#' Evaluates physical environmental gradients, application constraints, and factor hierarchy
#' for single-factor, 2-way factorial (A x B), and 3-way factorial (A x B x C) trials,
#' recommending the optimal experimental design (CRD, RCBD, Split-Plot, Split-Split-Plot, Latin Square, or Row-Column).
#'
#' @param setting Environmental setting: `"greenhouse"` (invernadero), `"field"` (campo),
#'   `"growth_chamber"` (cámara de cultivo / fitotrón), or `"laboratory"` (laboratorio / placas in vitro).
#' @param treatments Named list of treatment factor names and their levels
#'   (e.g., `list(nitrogen = c("N0", "N50"), genotype = paste0("G", 1:4))` for 2-way, or
#'   `list(temp = c("22C", "36C"), irrigation = c("WW", "Drought"), genotype = paste0("G", 1:5))` for 3-way).
#' @param whole_plot_factor Optional character string specifying a factor with physical application constraints
#'   (e.g., `"temperature"`, `"irrigation"`, `"tillage"` that must be applied to entire greenhouse tables or field strips).
#' @param sub_plot_factor Optional character string for factors randomized within whole plots.
#' @param sub_sub_plot_factor Optional character string for 3-way split-split-plot trials (e.g., `"genotype"` in individual pots).
#' @param spatial_gradients Character string specifying known environmental gradients:
#'   `"none"` (completely homogeneous),
#'   `"unidirectional"` (1 gradient: e.g. distance from cooling pads/heaters in greenhouse, slope in field),
#'   `"bidirectional"` (2 orthogonal gradients: e.g. light across rows + ventilation along columns),
#'   `"table_to_table"` (discrete greenhouse benches / tables).
#' @param target_cv Expected coefficient of variation (CV\%) based on previous trials (default = 10\%).
#' @param desired_power Target statistical power (default = 0.80).
#'
#' @return An S3 object of class `"agri_plan_recommendation"` containing:
#' \describe{
#'   \item{recommended_design}{Name of the optimal experimental design.}
#'   \item{n_factors}{Number of treatment factors (1, 2, or 3).}
#'   \item{total_combinations}{Total number of factorial treatment combinations.}
#'   \item{rationale}{Detailed physical and agronomic justification for the recommendation.}
#'   \item{blocking_strategy}{Practical advice on how to orient blocks or whole plots.}
#'   \item{min_replications}{Recommended minimum number of replications per treatment.}
#'   \item{total_experimental_units}{Total number of pots/plots required.}
#'   \item{model_formula_preview}{Expected mixed or linear model formula for post-harvest analysis.}
#'   \item{pitfalls_to_avoid}{Common experimental mistakes in this specific setting.}
#' }
#'
#' @examples
#' # Planning a 3-way factorial trial (Temperature x Irrigation x Genotype) in greenhouse
#' plan_3way <- plan_experiment(
#'   setting = "greenhouse",
#'   treatments = list(
#'     temp = c("22C", "36C"),
#'     irrigation = c("Well_Watered", "Drought"),
#'     genotype = paste0("G", 1:4)
#'   ),
#'   whole_plot_factor = "temp",
#'   sub_plot_factor = "irrigation",
#'   sub_sub_plot_factor = "genotype",
#'   spatial_gradients = "table_to_table"
#' )
#' print(plan_3way)
#'
#' @export
plan_experiment <- function(setting = c("greenhouse", "field", "growth_chamber", "laboratory"),
                            treatments = list(),
                            whole_plot_factor = NULL,
                            sub_plot_factor = NULL,
                            sub_sub_plot_factor = NULL,
                            spatial_gradients = c("none", "unidirectional", "bidirectional", "table_to_table"),
                            target_cv = 10,
                            desired_power = 0.80) {
  
  setting <- match.arg(setting)
  spatial_gradients <- match.arg(spatial_gradients)
  
  n_factors <- length(treatments)
  t_levels <- sapply(treatments, length)
  t_count <- if (n_factors > 0) prod(t_levels) else 4
  if (t_count < 2) t_count <- 4
  
  has_split_split <- !is.null(whole_plot_factor) && !is.null(sub_plot_factor) && !is.null(sub_sub_plot_factor)
  has_split <- !is.null(whole_plot_factor) && !is.null(sub_plot_factor) && !has_split_split
  
  rec_design <- ""
  rationale_text <- ""
  blocking_advice <- ""
  pitfalls <- character(0)
  expected_formula <- ""
  
  trt_names <- names(treatments)
  formula_fixed_part <- if (n_factors == 3) {
    paste0(trt_names[1], " * ", trt_names[2], " * ", trt_names[3])
  } else if (n_factors == 2) {
    paste0(trt_names[1], " * ", trt_names[2])
  } else if (n_factors == 1) {
    trt_names[1]
  } else {
    "treatment"
  }
  
  if (has_split_split) {
    rec_design <- "Split-Split-Plot Design (Parcelas Sub-Subdivididas, 3 Factores)"
    rationale_text <- paste0(
      "3-Way Factorial with nested physical constraints: '", whole_plot_factor, "' requires large whole plots (greenhouse chambers/tables), '",
      sub_plot_factor, "' is allocated to sub-plots within tables, and '", sub_sub_plot_factor, "' is randomized at the pot level (sub-sub-plots)."
    )
    blocking_advice <- "Each chamber or independent table group acts as a Block. Whole plots contain all levels of the main factor, sub-plots contain irrigation/tillage, and individual pots hold genotypes."
    pitfalls <- c(
      pitfalls,
      "Do NOT analyze as a standard 3-way factorial CRD/RCBD! Doing so ignores the three distinct error terms (Error A, Error B, Error C) and severely distorts p-values.",
      "Ensure at least 3-4 blocks to have sufficient residual degrees of freedom for testing Error A."
    )
    expected_formula <- paste0("response ~ ", whole_plot_factor, " * ", sub_plot_factor, " * ", sub_sub_plot_factor, " + (1 | block) + (1 | block:", whole_plot_factor, ") + (1 | block:", whole_plot_factor, ":", sub_plot_factor, ")")
    
  } else if (has_split) {
    rec_design <- paste0("Split-Plot Design (Parcelas Divididas, ", if (n_factors >= 2) "2 Factores" else "", ")")
    rationale_text <- paste0(
      "Factor '", whole_plot_factor, "' has hard physical application constraints (e.g. chamber/table-level heating or irrigation) ",
      "and cannot be randomized independently pot-by-pot. It must be assigned to whole plots (tables/benches), while '",
      sub_plot_factor, "' is randomized as sub-plots within each whole plot."
    )
    blocking_advice <- "Each greenhouse table or chamber should act as a Block containing all levels of the whole-plot factor."
    pitfalls <- c(
      pitfalls,
      "Do NOT analyze this layout as a 2-way factorial CRD/DCA! Doing so inflates degrees of freedom for whole plots and generates false-positive significance.",
      "Ensure at least 4 blocks (df Error A >= 3) to maintain statistical power for testing the whole-plot factor."
    )
    expected_formula <- paste0("response ~ ", formula_fixed_part, " + (1 | block) + (1 | block:", whole_plot_factor, ")")
    
  } else if (spatial_gradients == "bidirectional") {
    rec_design <- paste0("Latin Square or Row-Column Design (", if (n_factors >= 2) paste0(n_factors, "-Way Factorial") else "Single Factor", ")")
    rationale_text <- "Two orthogonal spatial gradients exist (e.g. rows along light gradient + columns along ventilation airflow). A Row-Column design isolates variance in both directions."
    blocking_advice <- "Assign pots into a grid with equal rows and columns to filter out two-dimensional noise."
    pitfalls <- c(
      pitfalls,
      "Latin Square requires number of treatment combinations = number of rows = number of columns."
    )
    expected_formula <- paste0("response ~ ", formula_fixed_part, " + (1 | row) + (1 | col)")
    
  } else if (spatial_gradients %in% c("unidirectional", "table_to_table") || setting %in% c("field", "greenhouse")) {
    rec_design <- paste0("Randomized Complete Block Design (RCBD / DBCA, ", if (n_factors >= 2) paste0(n_factors, "-Way Factorial") else "Single Factor", ")")
    rationale_text <- if (spatial_gradients == "table_to_table") {
      paste0("Greenhouse tables or benches inherently differ in microclimate. In this ", n_factors, "-way factorial, each table acts as a complete block containing all ", t_count, " factorial combinations.")
    } else {
      paste0("A unidirectional environmental gradient exists. Orienting blocks perpendicular to the gradient controls spatial noise across all ", t_count, " factorial combinations.")
    }
    blocking_advice <- paste0("Place 1 full set of all ", t_count, " factorial combinations within each block/table. Never place one treatment level on Table 1 and another on Table 2.")
    pitfalls <- c(
      pitfalls,
      "Avoid pseudo-replication: multiple plants inside the same pot are subsamples, not true independent replicates.",
      "Always randomize pot positions within each table/block to prevent micro-spot biases."
    )
    expected_formula <- paste0("response ~ ", formula_fixed_part, " + (1 | block)")
    
  } else {
    rec_design <- paste0("Completely Randomized Design (CRD / DCA, ", if (n_factors >= 2) paste0(n_factors, "-Way Factorial") else "Single Factor", ")")
    rationale_text <- paste0("Experimental environment is highly homogeneous (e.g. fully controlled growth chamber, in vitro). All ", t_count, " factorial combinations are allocated completely at random.")
    blocking_advice <- "No blocking required. Ensure full randomization of pot / dish placement across the chamber."
    pitfalls <- c(
      pitfalls,
      "Rotate pots periodically (e.g. weekly) inside the chamber to average out any unmeasured light/fan micro-gradients."
    )
    expected_formula <- paste0("response ~ ", formula_fixed_part)
  }
  
  # Minimum replication calculations
  min_reps_df <- if (has_split_split) {
    3
  } else if (has_split) {
    4
  } else if (grepl("Block", rec_design)) {
    max(3, ceiling(1 + 12 / max(1, (t_count - 1))))
  } else {
    max(3, ceiling(1 + 12 / t_count))
  }
  
  structure(
    list(
      setting = setting,
      n_factors = n_factors,
      treatment_factors = trt_names,
      total_combinations = t_count,
      spatial_gradients = spatial_gradients,
      recommended_design = rec_design,
      rationale = rationale_text,
      blocking_strategy = blocking_advice,
      min_replications = min_reps_df,
      total_experimental_units = min_reps_df * t_count,
      model_formula_preview = expected_formula,
      pitfalls_to_avoid = pitfalls
    ),
    class = c("agri_plan_recommendation", "list")
  )
}

#' Print Method for agri_plan_recommendation
#' @param x An object of class `"agri_plan_recommendation"`.
#' @param ... Additional arguments.
#' @export
print.agri_plan_recommendation <- function(x, ...) {
  cat(.header_box("agriDesignR: Pre-Experimental Planning & Design Wizard"))
  
  cat(paste0("  Target Setting   : ", toupper(x$setting), "\n"))
  cat(paste0("  Factor Structure : ", x$n_factors, "-Way Factorial (", x$total_combinations, " treatment combinations: ", paste(x$treatment_factors, collapse = " x "), ")\n"))
  cat(paste0("  Spatial Gradients: ", x$spatial_gradients, "\n"))
  cat(paste0("  RECOMMENDED PLAN : ", x$recommended_design, "\n\n"))
  
  cat(.section_box("1. Agronomic & Statistical Rationale"))
  cat(paste0("  ", x$rationale, "\n\n"))
  
  cat(.section_box("2. Practical Layout & Blocking Strategy"))
  cat(paste0("  • ", x$blocking_strategy, "\n"))
  cat(paste0("  • Recommended Replications (b/r) : >= ", x$min_replications, " replicates (ensuring Error df >= 12)\n"))
  cat(paste0("  • Total Experimental Units (Pots): ", x$total_experimental_units, " units\n\n"))
  
  cat(.section_box("3. Model Formula Preview (Post-Harvest Analysis)"))
  cat(paste0("  Formula: ", x$model_formula_preview, "\n\n"))
  
  if (length(x$pitfalls_to_avoid) > 0) {
    cat(.section_box("⚠ Pitfalls & Common Mistakes to Avoid"))
    for (p in x$pitfalls_to_avoid) {
      cat(paste0("  [!] ", p, "\n"))
    }
  }
  
  cat(paste0("\n", paste0(rep("=", 70), collapse = ""), "\n"))
  cat("  Tip: Use 'generate_layout()' to create randomized greenhouse pot maps and planting CSVs.\n\n")
  invisible(x)
}
