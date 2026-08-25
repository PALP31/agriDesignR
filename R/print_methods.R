#' Print Method for Experimental Design Check
#'
#' Formats and prints diagnostic summary of experimental topology.
#'
#' @param x An object of class `"agri_design_check"`.
#' @param ... Additional arguments (not used).
#' @export
print.agri_design_check <- function(x, ...) {
  cat(.header_box("agriDesignR: Experimental Design Diagnostic Audit"))
  
  cat(paste0("  Dataset        : ", x$data_name, "\n"))
  cat(paste0("  Response (Y)   : ", x$response_name, " (", x$response_audit$n_total - x$response_audit$n_na, " obs, ", x$response_audit$n_na, " missing)\n"))
  cat(paste0("  Detected Design: ", x$design_type, "\n"))
  
  balance_badge <- switch(
    x$balance_status,
    "balanced" = "[OK] PERFECTLY BALANCED",
    "unbalanced" = "[!] UNBALANCED REPLICATION",
    "incomplete_cells" = "[FAIL] INCOMPLETE CELLS (Missing combos)"
  )
  cat(paste0("  Balance Status : ", balance_badge, "\n"))
  
  # Treatment Factors
  cat(.section_box("1. Treatment Factor Architecture"))
  trt <- x$treatment_summary
  cat(paste0("  Factors (", trt$n_factors, ")      : ", paste(trt$factors, collapse = ", "), "\n"))
  for (f in names(trt$levels_per_factor)) {
    cat(paste0("    * ", f, ": ", trt$levels_per_factor[[f]], " levels\n"))
  }
  cat(paste0("  Combinations   : ", trt$total_combinations, " treatment cells\n"))
  cat(paste0("  Replications   : Min = ", trt$min_rep, ", Median = ", trt$median_rep, ", Max = ", trt$max_rep, "\n"))
  
  # Blocking / Hierarchy
  if (!is.null(x$blocking_summary)) {
    cat(.section_box("2. Blocking & Local Control"))
    blk <- x$blocking_summary
    cat(paste0("  Block Factor   : ", blk$block_name, " (", blk$n_blocks, " blocks)\n"))
    cat(paste0("  Completeness   : ", if (blk$is_complete) "[OK] Complete (all trts in all blocks)" else "[!] Incomplete block structure", "\n"))
  }
  
  if (!is.null(x$hierarchy_summary)) {
    cat(.section_box("3. Hierarchical Split-Plot Error Units"))
    hier <- x$hierarchy_summary
    cat(paste0("  Main-Plot (Whole) : ", hier$main_plot, " (", hier$main_plot_levels, " levels, df Error A = ", hier$df_error_a, ")\n"))
    cat(paste0("  Sub-Plot          : ", hier$sub_plot, " (", hier$sub_plot_levels, " levels, df Error B = ", hier$df_error_b, ")\n"))
    if (!is.null(hier$sub_sub_plot)) {
      cat(paste0("  Sub-Sub-Plot      : ", hier$sub_sub_plot, "\n"))
    }
  }
  
  if (!is.null(x$repeated_summary)) {
    cat(.section_box("4. Repeated Measures Structure"))
    rep_s <- x$repeated_summary
    cat(paste0("  Time Variable  : ", rep_s$time_var, " (", rep_s$n_timepoints, " time points)\n"))
    cat(paste0("  Subject (Unit) : ", rep_s$subject_var, " (", rep_s$n_subjects, " unique subjects)\n"))
    cat(paste0("  Completeness   : ", if (rep_s$is_regular) "[OK] Full longitudinal coverage" else paste0("[!] ", rep_s$missing_timepoints, " missing timepoints"), "\n"))
  }
  
  if (!is.null(x$covariates_summary)) {
    cat(.section_box("5. Baseline Covariates"))
    for (cov_nm in names(x$covariates_summary)) {
      cv <- x$covariates_summary[[cov_nm]]
      cat(paste0("  * ", cv$name, " (r with Y = ", cv$correlation_with_response, ", NA = ", cv$n_na, ")\n"))
    }
  }
  
  # Response Audit
  cat(.section_box("6. Response Distribution & Family Suggestion"))
  resp <- x$response_audit
  cat(paste0("  Data Nature    : ", if (resp$is_integer_like) "Discrete (Integer/Counts)" else "Continuous Numeric", "\n"))
  cat(paste0("  Zero Values    : ", resp$pct_zeros, "% zeros\n"))
  cat(paste0("  Skewness Est.  : ", if (is.na(resp$skewness)) "N/A" else round(resp$skewness, 2), "\n"))
  cat(paste0("  Suggested Fam. : ", resp$suggested_family, "\n"))
  
  # Warnings
  if (length(x$warnings) > 0) {
    cat(.section_box("[WARN] Experimental Diagnostics & Actionable Warnings"))
    for (w in x$warnings) {
      cat(paste0("  [!] ", w, "\n"))
    }
  } else {
    cat("\n  [OK] No structural anomalies or severe balance issues detected.\n")
  }
  
  cat(paste0("\n", paste0(rep("=", 70), collapse = ""), "\n"))
  cat("  Tip: Run 'suggest_model(diag)' to generate recommended model syntax.\n\n")
  invisible(x)
}

#' Print Method for Suggested Model
#'
#' Formats and prints the model suggestion, contrasting Classical ANOVA vs. Mixed Models.
#'
#' @param x An object of class `"agri_suggested_model"`.
#' @param ... Additional arguments (not used).
#' @export
print.agri_suggested_model <- function(x, ...) {
  cat(.header_box("agriDesignR: Model Recommendation & Syntax Engine"))
  
  cat(paste0("  Target Design   : ", x$design_type, "\n"))
  cat(paste0("  Recommended Form: ", x$model_class, "\n"))
  cat(paste0("  Primary Engine  : ", x$recommended_engine, "\n"))
  cat(paste0("  Assumed Family  : ", x$suggested_family, "\n\n"))
  
  cat(.section_box("1. Decision Guidance: Classical ANOVA vs. Mixed Models"))
  cat(paste0("  ", x$paradigm_guidance, "\n\n"))
  
  if (length(x$justification) > 0) {
    cat(.section_box("2. Statistical Model Rationale"))
    for (j in x$justification) {
      cat(paste0("  - ", j, "\n"))
    }
      cat(paste0("  - Degrees of Freedom: ", x$df_method, "\n\n"))
  }
  
  cat(.section_box("3. Ready-to-Run R Code (Classical & Mixed Options)"))
  cat(x$code_snippet)
  cat("\n")
  
  if (length(x$cautions) > 0) {
    cat(.section_box("[WARN] Pre-Flight Cautions"))
    for (caut in x$cautions) {
      cat(paste0("  [!] ", caut, "\n"))
    }
  }
  
  cat(paste0("\n", paste0(rep("=", 70), collapse = ""), "\n\n"))
  invisible(x)
}
