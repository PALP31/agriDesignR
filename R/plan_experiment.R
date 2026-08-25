#' Pre-Experimental Design Decision Engine & Protocol Assistant (A Priori Planning)
#'
#' Provides rigorous, academic decision criteria to select the correct experimental design
#' (DCA/CRD, DBCA/RCBD, Factorial DCA/DBCA, Split-Plot, Split-Split-Plot, Latin Square, or Repeated Measures).
#' Prevents common agronomic mistakes such as confusing multi-factor designs with Split-Plot,
#' pseudoreplication, or unneeded blocking.
#'
#' @param setting Environmental setting: `"greenhouse"` (invernadero), `"field"` (campo),
#'   `"growth_chamber"` (camara de cultivo / fitotron), or `"laboratory"` (laboratorio / placas in vitro).
#' @param treatments Named list of treatment factor names and their levels.
#' @param whole_plot_factor Optional character string specifying a factor with HARD physical application constraints
#'   (e.g., `"temperature"`, `"irrigation"`, `"tillage"` that MUST be applied to whole tables/chambers/strips).
#'   IMPORTANT: Only specify if a factor cannot be randomized pot-by-pot!
#' @param sub_plot_factor Optional character string for factors randomized within whole plots.
#' @param sub_sub_plot_factor Optional character string for 3-way split-split-plot trials.
#' @param spatial_gradients Character string specifying environmental heterogeneity:
#'   `"none"` (completely homogeneous: growth chamber, uniform petri dishes),
#'   `"unidirectional"` (1 gradient: distance from evaporative cooling pads, heaters, light slope),
#'   `"table_to_table"` (discrete greenhouse benches / tables with microclimate differences),
#'   `"bidirectional"` (2 orthogonal gradients: rows along light + columns along ventilation).
#' @param longitudinal_time Logical, whether the same plants/pots are measured repeatedly over time (default = `FALSE`).
#' @param target_cv Expected coefficient of variation (CV\%) based on previous trials (default = 10\%).
#' @param desired_power Target statistical power (default = 0.80).
#'
#' @return An S3 object of class `"agri_plan_recommendation"` containing:
#' \describe{
#'   \item{recommended_design}{Canonical name of the optimal experimental design.}
#'   \item{analysis_paradigm}{Recommended statistical framework: Classical ANOVA (lm/aov) vs. Linear Mixed Model (lme4).}
#'   \item{decision_criteria}{Rigorous justification explaining why this design was selected and why alternatives were rejected.}
#'   \item{blocking_strategy}{Practical instructions on how to set up blocks, benches, and pot allocations.}
#'   \item{min_replications}{Recommended minimum number of replications to ensure Error df >= 12.}
#'   \item{total_experimental_units}{Total number of pots / plots required.}
#'   \item{model_formula_preview}{Exact R formulas for both Classical ANOVA and Mixed Models.}
#'   \item{critical_warnings}{Crucial warnings to avoid pseudoreplication, confounding, or misclassification.}
#' }
#'
#' @examples
#' # Scenario 1: Homogeneous chamber -> DCA (Completely Randomized)
#' plan_crd <- plan_experiment(
#'   setting = "growth_chamber",
#'   treatments = list(fertilizer = c("N0", "N50", "N100", "N150")),
#'   spatial_gradients = "none"
#' )
#' print(plan_crd)
#'
#' # Scenario 2: Greenhouse benches -> DBCA (Randomized Complete Block)
#' plan_rcbd <- plan_experiment(
#'   setting = "greenhouse",
#'   treatments = list(genotype = paste0("G", 1:5)),
#'   spatial_gradients = "table_to_table"
#' )
#' print(plan_rcbd)
#'
#' # Scenario 3: Real physical restriction -> Split-Plot
#' plan_sp <- plan_experiment(
#'   setting = "greenhouse",
#'   treatments = list(temp = c("22C", "36C"), genotype = paste0("G", 1:5)),
#'   whole_plot_factor = "temp",
#'   sub_plot_factor = "genotype",
#'   spatial_gradients = "table_to_table"
#' )
#' print(plan_sp)
#'
#' @export
plan_experiment <- function(setting = c("greenhouse", "field", "growth_chamber", "laboratory"),
                            treatments = list(),
                            whole_plot_factor = NULL,
                            sub_plot_factor = NULL,
                            sub_sub_plot_factor = NULL,
                            spatial_gradients = c("none", "unidirectional", "bidirectional", "table_to_table"),
                            longitudinal_time = FALSE,
                            target_cv = 10,
                            desired_power = 0.80) {
  
  setting <- match.arg(setting)
  spatial_gradients <- match.arg(spatial_gradients)

  if (!is.list(treatments) || length(treatments) == 0L) {
    stop("'treatments' must be a non-empty named list of treatment levels.", call. = FALSE)
  }
  .validate_name_vector(names(treatments), "treatments", allow_null = FALSE)
  if (any(vapply(treatments, function(x) is.null(x) || length(x) == 0L, logical(1)))) {
    stop("Each treatment factor must contain at least one level.", call. = FALSE)
  }
  if (any(vapply(treatments, function(x) anyNA(x) || anyDuplicated(as.character(x)), logical(1)))) {
    stop("Treatment levels must be non-missing and unique within each factor.", call. = FALSE)
  }
  .validate_name(whole_plot_factor, "whole_plot_factor")
  .validate_name(sub_plot_factor, "sub_plot_factor")
  .validate_name(sub_sub_plot_factor, "sub_sub_plot_factor")
  split_factors <- c(whole_plot_factor, sub_plot_factor, sub_sub_plot_factor)
  if (anyDuplicated(split_factors[!is.na(split_factors)])) {
    stop("Split-plot factor roles must reference distinct treatment factors.", call. = FALSE)
  }
  unknown_split <- setdiff(split_factors[!is.na(split_factors)], names(treatments))
  if (length(unknown_split) > 0L) {
    stop("Split-plot factors not found in 'treatments': ", paste(unknown_split, collapse = ", "), call. = FALSE)
  }
  if (length(target_cv) != 1L || !is.numeric(target_cv) || !is.finite(target_cv) || target_cv < 0) {
    stop("'target_cv' must be one finite non-negative number.", call. = FALSE)
  }
  .validate_probability(desired_power, "desired_power")
  
  n_factors <- length(treatments)
  t_levels <- sapply(treatments, length)
  t_count <- if (n_factors > 0) prod(t_levels) else 4
  if (t_count < 2) t_count <- 4
  trt_names <- names(treatments)
  trt_formula_names <- .quote_formula_name(trt_names)
  whole_plot_formula <- .quote_formula_name(whole_plot_factor)
  sub_plot_formula <- .quote_formula_name(sub_plot_factor)
  sub_sub_plot_formula <- .quote_formula_name(sub_sub_plot_factor)
  
  # --- 1. Rigorous Decision Tree & Classification ---
  has_split_split <- !is.null(whole_plot_factor) && !is.null(sub_plot_factor) && !is.null(sub_sub_plot_factor)
  has_split <- !is.null(whole_plot_factor) && !is.null(sub_plot_factor) && !has_split_split
  
  rec_design <- ""
  paradigm <- ""
  criteria_text <- ""
  blocking_advice <- ""
  warnings_vec <- character(0)
  formula_aov_text <- ""
  formula_lmm_text <- ""
  
  # Fixed part of formula
  formula_fixed <- if (n_factors == 3) {
    paste0(trt_formula_names[1], " * ", trt_formula_names[2], " * ", trt_formula_names[3])
  } else if (n_factors == 2) {
    paste0(trt_formula_names[1], " * ", trt_formula_names[2])
  } else if (n_factors == 1) {
    trt_formula_names[1]
  } else {
    "treatment"
  }
  
  if (longitudinal_time) {
    rec_design <- "Repeated Measures Design (Medidas Repetidas en el Tiempo)"
    paradigm <- "Linear Mixed-Effects Model (LMM) with Subject Random Intercepts or Autoregressive Correlation AR(1)"
    criteria_text <- "The same experimental units (plants/pots) are evaluated across multiple successive time points. Observations on the same plant are correlated (non-independent), violating standard ANOVA sphericity."
    blocking_advice <- "Assign treatments to independent pots at baseline. Track each pot with a unique 'Pot_ID' across all sampling dates."
    formula_aov_text <- paste0("aov(response ~ ", formula_fixed, " * time + Error(Pot_ID/time))")
    formula_lmm_text <- paste0("response ~ ", formula_fixed, " * time + (1 | Pot_ID)  [or nlme::lme with corAR1()]")
    warnings_vec <- c(
      warnings_vec,
      "Do NOT run a simple 2-way ANOVA treating 'time' as an independent factor! Doing so ignores within-subject autocorrelation and inflates Type I errors."
    )
    
  } else if (has_split_split) {
    rec_design <- "Split-Split-Plot Design (Parcelas Sub-Subdivididas, 3 Factores)"
    paradigm <- "Hierarchical Mixed Model (lme4) or Multi-Error ANOVA (aov)"
    criteria_text <- paste0(
      "Selected because there are TWO nested levels of physical randomization restrictions. Factor '",
      whole_plot_factor, "' is applied to entire greenhouse chambers/tables (Whole Plots), factor '",
      sub_plot_factor, "' to sub-sections (Sub-Plots), and factor '",
      sub_sub_plot_factor, "' to individual pots (Sub-Sub-Plots)."
    )
    blocking_advice <- "Each chamber or independent table group acts as a Block. Whole plots contain all levels of the main factor, sub-plots contain irrigation/tillage, and individual pots hold genotypes."
    formula_aov_text <- paste0("aov(response ~ block + ", whole_plot_formula, " * ", sub_plot_formula, " * ", sub_sub_plot_formula, " + Error(block/", whole_plot_formula, "/", sub_plot_formula, "))")
    formula_lmm_text <- paste0("response ~ ", whole_plot_formula, " * ", sub_plot_formula, " * ", sub_sub_plot_formula, " + (1 | block) + (1 | block:", whole_plot_formula, ") + (1 | block:", whole_plot_formula, ":", sub_plot_formula, ")")
    warnings_vec <- c(
      warnings_vec,
      "Split-Split-Plot has THREE distinct error variances (Error A, Error B, Error C). Standard ANOVA fails if errors are pooled."
    )
    
  } else if (has_split) {
    rec_design <- "Split-Plot Design (Parcelas Divididas, 2 Factores)"
    paradigm <- "Mixed-Effects Model (lme4 with Kenward-Roger) or Split-Plot ANOVA (aov Error term)"
    criteria_text <- paste0(
      "Selected strictly due to a HARD PHYSICAL CONSTRAINT in randomization. Factor '",
      whole_plot_factor, "' cannot be randomized independently pot-by-pot (e.g. chamber/table heating, macro-tunnel, flood irrigation). ",
      "It is applied to whole plots (Error A), while '", sub_plot_factor, "' is randomized as sub-plots within whole plots (Error B)."
    )
    blocking_advice <- "Each greenhouse table or chamber group acts as a Block containing both whole-plot levels. Individual pots inside act as sub-plots."
    formula_aov_text <- paste0("aov(response ~ block + ", whole_plot_formula, " * ", sub_plot_formula, " + Error(block/", whole_plot_formula, "))")
    formula_lmm_text <- paste0("response ~ ", formula_fixed, " + (1 | block) + (1 | block:", whole_plot_formula, ")")
    warnings_vec <- c(
      warnings_vec,
      "RIGOROUS RULE: Do NOT use Split-Plot merely because you have 2 factors! If both factors can be randomized independently pot-by-pot, you MUST use a standard Factorial DBCA (RCBD), which is statistically more powerful for the main factor.",
      "Ensure at least 4 blocks so that Error A degrees of freedom (b - 1)(a - 1) >= 3."
    )
    
  } else if (spatial_gradients == "bidirectional") {
    rec_design <- "Latin Square Design (Cuadro Latino) or Row-Column Design"
    paradigm <- "Classical ANOVA (lm) or Mixed Model (lme4 with row/column intercepts)"
    criteria_text <- "Selected because two orthogonal environmental gradients exist simultaneously (e.g. Rows along light intensity gradient + Columns along ventilation/cooling airflow). It eliminates two sources of nuisance variance."
    blocking_advice <- "Arrange experimental units in a square grid where number of rows = number of columns = number of treatments."
    formula_aov_text <- paste0("lm(response ~ row + col + ", formula_fixed, ")")
    formula_lmm_text <- paste0("response ~ ", formula_fixed, " + (1 | row) + (1 | col)")
    warnings_vec <- c(
      warnings_vec,
      "Latin Square requires number of treatments = number of rows = number of columns (typically 4x4 to 8x8). If treatments > 8, use Row-Column alpha-designs."
    )
    
  } else if (spatial_gradients %in% c("unidirectional", "table_to_table") || setting %in% c("field", "greenhouse")) {
    rec_design <- if (n_factors >= 2) {
      paste0("Factorial Randomized Complete Block Design (DBCA / RCBD Factorial, ", n_factors, " Factores)")
    } else {
      "Randomized Complete Block Design (DBCA / RCBD, 1 Factor)"
    }
    paradigm <- "Classical 2-Way ANOVA (lm / aov) or Linear Mixed Model (lme4)"
    criteria_text <- if (spatial_gradients == "table_to_table") {
      paste0(
        "Selected because discrete greenhouse tables/benches introduce microclimatic heterogeneity. ",
        "Each table acts as a complete Block. ALL ", t_count, " treatment combinations are randomized COMPLETELY and independently within EACH table."
      )
    } else {
      paste0(
        "Selected because a 1-directional environmental gradient is present (slope, light, distance from fans). ",
        "Blocks are oriented perpendicular to the gradient to isolate spatial noise."
      )
    }
    blocking_advice <- paste0(
      "Place 1 full replication of all ", t_count, " treatment combinations inside each block/table. ",
      "Never place all replicates of Treatment A on Table 1 and Treatment B on Table 2 (total confounding)."
    )
    formula_aov_text <- paste0("lm(response ~ block + ", formula_fixed, ")")
    formula_lmm_text <- paste0("response ~ ", formula_fixed, " + (1 | block)")
    warnings_vec <- c(
      warnings_vec,
      "Why DBCA over Split-Plot? Because both factors CAN be randomized independently inside each table. This yields a single, smaller error term (MSE) without sacrificing power.",
      "Avoid pseudoreplication: multiple measurements on the same plant/pot are subsamples, not true independent replicates."
    )
    
  } else {
    # CRD / DCA
    rec_design <- if (n_factors >= 2) {
      paste0("Completely Randomized Factorial Design (DCA / CRD Factorial, ", n_factors, " Factores)")
    } else {
      "Completely Randomized Design (DCA / CRD, 1 Factor)"
    }
    paradigm <- "Classical 1-Way / Multi-Way ANOVA (lm / aov)"
    criteria_text <- "Selected because the experimental environment is completely homogeneous (e.g. fully controlled growth chamber, in vitro petri dishes, uniform growth medium). No blocking is required; all experimental units are allocated completely at random."
    blocking_advice <- "No blocking required. All experimental units (pots/dishes) have equal probability of receiving any treatment."
    formula_aov_text <- paste0("lm(response ~ ", formula_fixed, ")")
    formula_lmm_text <- paste0("response ~ ", formula_fixed, "  (LMM not needed; classical ANOVA is optimal)")
    warnings_vec <- c(
      warnings_vec,
      "Why DCA over DBCA? If the room is homogeneous, creating arbitrary blocks consumes degrees of freedom from the residual error, REDUCING statistical power.",
      "Rotate pot positions periodically (e.g. weekly) inside the chamber to average out minor edge micro-gradients."
    )
  }
  
  # Minimum replication calculations
  min_reps_df <- if (has_split_split) {
    3
  } else if (has_split) {
    4
  } else if (grepl("Block|Latin", rec_design)) {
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
      analysis_paradigm = paradigm,
      decision_criteria = criteria_text,
      blocking_strategy = blocking_advice,
      min_replications = min_reps_df,
      total_experimental_units = min_reps_df * t_count,
      formula_classical_anova = formula_aov_text,
      formula_mixed_model = formula_lmm_text,
      model_formula_preview = formula_lmm_text,
      critical_warnings = warnings_vec
    ),
    class = c("agri_plan_recommendation", "list")
  )
}

#' Print Method for agri_plan_recommendation
#' @param x An object of class `"agri_plan_recommendation"`.
#' @param ... Additional arguments.
#' @export
print.agri_plan_recommendation <- function(x, ...) {
  cat(.header_box("agriDesignR: Experimental Design Decision Engine"))
  
  cat(paste0("  Target Setting   : ", toupper(x$setting), "\n"))
  cat(paste0("  Factor Structure : ", x$n_factors, "-Way Factorial (", x$total_combinations, " combinations: ", paste(x$treatment_factors, collapse = " x "), ")\n"))
  cat(paste0("  Spatial Gradient : ", x$spatial_gradients, "\n"))
  cat(paste0("  RECOMMENDED PLAN : ", x$recommended_design, "\n\n"))
  
  cat(.section_box("1. Rigorous Decision Rationale (Why this design?)"))
  cat(paste0("  ", x$decision_criteria, "\n\n"))
  
  cat(.section_box("2. Statistical Modeling Strategy (Classical ANOVA vs. Mixed Models)"))
  cat(paste0("  - Recommended Paradigm: ", x$analysis_paradigm, "\n"))
  cat(paste0("  - Classical ANOVA Form: ", x$formula_classical_anova, "\n"))
  cat(paste0("  - Mixed Model Form (LMM): ", x$formula_mixed_model, "\n\n"))
  
  cat(.section_box("3. Practical Layout & Replication Protocol"))
  cat(paste0("  - ", x$blocking_strategy, "\n"))
  cat(paste0("  - Minimum Replications (b/r) : >= ", x$min_replications, " replicates (ensuring Error df >= 12)\n"))
  cat(paste0("  - Total Experimental Units   : ", x$total_experimental_units, " pots / plots\n\n"))
  
  if (length(x$critical_warnings) > 0) {
    cat(.section_box("[WARN] Methodological Warnings & Common Pitfalls"))
    for (w in x$critical_warnings) {
      cat(paste0("  [!] ", w, "\n"))
    }
  }
  
  cat(paste0("\n", paste0(rep("=", 70), collapse = ""), "\n"))
  cat("  Tip: Use 'generate_layout()' to create randomized greenhouse pot maps and planting CSVs.\n\n")
  invisible(x)
}
