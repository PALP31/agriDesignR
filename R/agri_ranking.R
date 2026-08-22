#' Biological Ranking and Effect Size Quantification for Treatments
#'
#' Computes hierarchical agronomic rankings, percentage gains/losses relative to a control,
#' absolute differences, and standardized effect sizes (Cohen's d) integrated with
#' post-hoc significance groups.
#'
#' @param fit An object of class `"agri_fitted_model"` or `"agri_posthoc"`.
#' @param trt Optional character string or vector specifying treatment factor(s) to rank.
#' @param control Optional character string specifying the control / benchmark level
#'   (e.g., `"N0_Control"`, `"Control_22C"`, `"G1"`). If `NULL`, auto-detected by naming conventions.
#' @param higher_is_better Logical, whether higher values represent superior performance (default = `TRUE`).
#' @param method Post-hoc method to compute significance letters (default = `"tukey"`).
#'
#' @return An S3 object of class `"agri_ranking"` containing:
#' \describe{
#'   \item{ranking_table}{Data frame sorted by biological performance containing rank, treatment level(s), estimated mean/median, standard error, percentage change (\%), absolute delta, Cohen's d, and significance group.}
#'   \item{control_level}{Name of the benchmark / control level used.}
#'   \item{top_performer}{Top-ranked treatment level and its percentage superiority.}
#'   \item{factor_name}{Treatment factor(s) evaluated.}
#' }
#'
#' @examples
#' data(tomato_rcbd, package = "agriDesignR")
#' fit <- fit_experiment(
#'   data = tomato_rcbd,
#'   response = "fruit_weight",
#'   treatment = "treatment",
#'   block = "block"
#' )
#' rnk <- agri_ranking(fit, trt = "treatment", control = "N0_Control")
#' print(rnk)
#'
#' @export
agri_ranking <- function(fit,
                         trt = NULL,
                         control = NULL,
                         higher_is_better = TRUE,
                         method = "tukey") {
  
  post <- if (inherits(fit, "agri_posthoc")) {
    fit
  } else if (inherits(fit, "agri_fitted_model")) {
    agri_posthoc(fit, trt = trt, method = method)
  } else {
    stop("Argument 'fit' must be an 'agri_fitted_model' or 'agri_posthoc' object.", call. = FALSE)
  }
  
  means_df <- post$means_table
  factor_label <- post$factor_name
  
  non_stat_cols <- c("emmean", "Mean", "Median", "Mean_Estimate", "SE", "MAD", "df", "lower.CL", "upper.CL", "Group", "N")
  trt_cols <- setdiff(names(means_df), non_stat_cols)
  if (length(trt_cols) == 0) trt_cols <- names(means_df)[1]
  
  trt_names <- if (length(trt_cols) == 1) {
    as.character(means_df[[trt_cols[1]]])
  } else {
    apply(means_df[trt_cols], 1, paste, collapse = " : ")
  }
  
  mean_col <- if ("emmean" %in% names(means_df)) "emmean" else if ("Mean" %in% names(means_df)) "Mean" else if ("Median" %in% names(means_df)) "Median" else if ("Mean_Estimate" %in% names(means_df)) "Mean_Estimate" else trt_cols[length(trt_cols) + 1]
  se_col <- if ("SE" %in% names(means_df)) "SE" else if ("MAD" %in% names(means_df)) "MAD" else NULL
  
  ctrl_level <- control
  if (is.null(ctrl_level)) {
    ctrl_idx <- grep("control|ctrl|testigo|c0|n0|d0|dose_0|check|wt", trt_names, ignore.case = TRUE)
    ctrl_level <- if (length(ctrl_idx) > 0) trt_names[ctrl_idx[1]] else trt_names[1]
  }
  
  if (!ctrl_level %in% trt_names) {
    sub_match <- grep(ctrl_level, trt_names, ignore.case = TRUE)
    if (length(sub_match) > 0) {
      ctrl_level <- trt_names[sub_match[1]]
    } else {
      ctrl_level <- trt_names[1]
    }
  }
  
  ctrl_idx_found <- which(trt_names == ctrl_level)[1]
  ctrl_val <- means_df[[mean_col]][ctrl_idx_found]
  
  pooled_sd <- if (!is.null(se_col)) {
    mean(means_df[[se_col]], na.rm = TRUE) * sqrt(mean(c(nrow(means_df), 4)))
  } else {
    stats::sd(means_df[[mean_col]], na.rm = TRUE)
  }
  if (is.na(pooled_sd) || pooled_sd == 0) pooled_sd <- 1.0
  
  y_vals <- means_df[[mean_col]]
  diff_abs <- round(y_vals - ctrl_val, 3)
  diff_pct <- if (ctrl_val != 0) round(100 * (y_vals - ctrl_val) / abs(ctrl_val), 2) else NA_real_
  cohen_d <- round((y_vals - ctrl_val) / pooled_sd, 2)
  
  res_df <- means_df[trt_cols]
  res_df$Treatment_Combo <- trt_names
  res_df$Mean_Estimate <- round(y_vals, 3)
  res_df$SE <- if (!is.null(se_col)) round(means_df[[se_col]], 3) else NA_real_
  res_df$Delta_vs_Ctrl <- diff_abs
  res_df$Percent_Gain <- diff_pct
  res_df$Cohen_d <- cohen_d
  res_df$Group <- if ("Group" %in% names(means_df)) means_df$Group else "-"
  
  sort_order <- if (higher_is_better) order(-res_df$Mean_Estimate) else order(res_df$Mean_Estimate)
  res_df <- res_df[sort_order, ]
  res_df$Rank <- 1:nrow(res_df)
  
  final_cols <- c("Rank", trt_cols, "Mean_Estimate", "SE", "Delta_vs_Ctrl", "Percent_Gain", "Cohen_d", "Group")
  res_df <- res_df[, final_cols]
  
  top_trt <- if (length(trt_cols) == 1) res_df[[trt_cols[1]]][1] else paste(res_df[1, trt_cols], collapse = " : ")
  top_gain <- res_df$Percent_Gain[1]
  
  structure(
    list(
      ranking_table = res_df,
      control_level = ctrl_level,
      top_performer = list(name = top_trt, gain_pct = top_gain),
      factor_name = factor_label,
      higher_is_better = higher_is_better
    ),
    class = c("agri_ranking", "list")
  )
}

#' Print Method for agri_ranking
#' @param x An object of class `"agri_ranking"`.
#' @param ... Additional arguments.
#' @export
print.agri_ranking <- function(x, ...) {
  cat(.header_box("agriDesignR: Biological Ranking & Effect Size Engine"))
  
  cat(paste0("  Treatment Factor: ", x$factor_name, "\n"))
  cat(paste0("  Benchmark/Ctrl  : ", x$control_level, "\n"))
  cat(paste0("  Top Performer   : ", x$top_performer$name, " (", if (x$top_performer$gain_pct >= 0) paste0("+", x$top_performer$gain_pct) else as.character(x$top_performer$gain_pct), "% vs control)\n\n"))
  
  cat(.section_box("Hierarchical Performance Ranking Table"))
  print(x$ranking_table, row.names = FALSE)
  
  cat(paste0("\n", paste0(rep("=", 70), collapse = ""), "\n"))
  cat("  Legend: Delta_vs_Ctrl = Absolute mean difference vs. benchmark\n")
  cat("          Percent_Gain  = Relative percentage superiority / reduction\n")
  cat("          Cohen_d       = Standardized effect size (|d| > 0.8 is strong)\n\n")
  invisible(x)
}
