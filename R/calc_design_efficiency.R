#' Calculate Relative Efficiency of Experimental Design (Blocking and Split-Plot)
#'
#' Computes the empirical Relative Efficiency (RE) of a Randomized Complete Block Design (RCBD)
#' or Split-Plot design compared to a theoretical Completely Randomized Design (CRD / DCA),
#' evaluating whether blocking or whole-plot restriction successfully reduced experimental error
#' and calculating the equivalent number of replications saved.
#'
#' @param fit An object of class `"agri_fitted_model"` returned by \code{\link{fit_experiment}}.
#'
#' @return An S3 object of class `"agri_design_efficiency"` containing:
#' \describe{
#'   \item{design_type}{Canonical experimental design evaluated.}
#'   \item{relative_efficiency_pct}{Relative efficiency expressed as a percentage (\%). Values > 100\% indicate precision gain.}
#'   \item{reps_saved_pct}{Percentage of additional replications a CRD would have required to achieve the same precision.}
#'   \item{mse_actual}{Mean square error of the actual design.}
#'   \item{mse_crd_theoretical}{Estimated mean square error if the experiment had been conducted as a CRD.}
#'   \item{interpretation}{Plain-language agronomic interpretation of blocking efficiency.}
#' }
#'
#' @details
#' The relative efficiency for an RCBD relative to a CRD is computed using the classical Kempthorne (1952)
#' and Cochran & Cox (1957) formula with degrees of freedom correction factor:
#' \deqn{MSE_{\text{CRD}} = \frac{df_b \cdot MSB + (df_t + df_e) \cdot MSE}{df_b + df_t + df_e}}
#' \deqn{k = \frac{(df_e + 1)(df_{\text{CRD}} + 3)}{(df_e + 3)(df_{\text{CRD}} + 1)}}
#' \deqn{RE = \frac{MSE_{\text{CRD}}}{MSE_{\text{RCBD}}} \times k \times 100\%}
#'
#' @examples
#' data(wheat_splitplot, package = "agriDesignR")
#' fit <- fit_experiment(
#'   data = wheat_splitplot,
#'   response = "grain_yield",
#'   main_plot = "temperature",
#'   sub_plot = "genotype",
#'   block = "block"
#' )
#' eff <- calc_design_efficiency(fit)
#' print(eff)
#'
#' @export
calc_design_efficiency <- function(fit) {
  if (!inherits(fit, "agri_fitted_model")) {
    stop("Argument 'fit' must be an 'agri_fitted_model' object returned by fit_experiment().", call. = FALSE)
  }
  
  data_df <- fit$data
  resp_name <- all.vars(fit$fixed_formula)[1]
  specs <- fit$input_specs
  if (is.null(specs)) specs <- list()
  y_raw <- data_df[[resp_name]]
  
  block_var <- specs$block
  if (is.null(block_var)) {
    candidate_blocks <- c("block", "bloque", "rep", "replicate", "mesa", "table")
    for (cb in candidate_blocks) {
      if (cb %in% names(data_df)) {
        block_var <- cb
        break
      }
    }
  }
  
  if (is.null(block_var)) {
    return(structure(
      list(
        design_type = fit$design_type,
        relative_efficiency_pct = 100.0,
        reps_saved_pct = 0.0,
        mse_actual = NA_real_,
        mse_crd_theoretical = NA_real_,
        interpretation = "The experimental design does not include a blocking factor (CRD / DCA). Relative efficiency is baselined at 100%."
      ),
      class = c("agri_design_efficiency", "list")
    ))
  }
  
  trt_vars <- fit$treatment_factors
  formula_aov <- if (!is.null(specs$main_plot) && !is.null(specs$sub_plot)) {
    .build_formula(
      resp_name,
      c(.quote_formula_name(block_var),
        paste(.quote_formula_name(specs$main_plot),
              .quote_formula_name(specs$sub_plot), sep = " * "))
    )
  } else {
    .build_formula(
      resp_name,
      c(.quote_formula_name(block_var),
        paste(.quote_formula_name(trt_vars), collapse = " * "))
    )
  }
  
  aov_fit <- stats::aov(formula_aov, data = data_df)
  aov_summary <- summary(aov_fit)[[1]]
  
  block_row_idx <- which(grepl(
    tolower(block_var),
    tolower(rownames(aov_summary)),
    fixed = TRUE
  ))[1]
  resid_row_idx <- nrow(aov_summary)
  
  if (is.na(block_row_idx)) {
    stop("Blocking factor not identifiable in the ANOVA table.", call. = FALSE)
  }
  
  df_b <- aov_summary$Df[block_row_idx]
  ms_b <- aov_summary$`Mean Sq`[block_row_idx]
  ss_b <- aov_summary$`Sum Sq`[block_row_idx]
  
  df_e <- aov_summary$Df[resid_row_idx]
  ms_e <- aov_summary$`Mean Sq`[resid_row_idx]
  ss_e <- aov_summary$`Sum Sq`[resid_row_idx]
  
  trt_rows <- setdiff(1:(nrow(aov_summary) - 1), block_row_idx)
  df_t <- sum(aov_summary$Df[trt_rows])
  ss_t <- sum(aov_summary$`Sum Sq`[trt_rows])
  
  df_total_crd <- df_b + df_t + df_e
  mse_crd <- (df_b * ms_b + (df_t + df_e) * ms_e) / df_total_crd
  
  df_e_crd <- df_total_crd - df_t
  k_factor <- ((df_e + 1) * (df_e_crd + 3)) / ((df_e + 3) * (df_e_crd + 1))
  
  re_pct <- (mse_crd / ms_e) * k_factor * 100
  re_pct <- round(re_pct, 2)
  
  reps_saved <- round(max(0, re_pct - 100), 2)
  
  interp_msg <- if (re_pct >= 110) {
    paste0("[OK] Highly Effective Blocking: The blocking factor '", block_var, "' increased experimental precision by ", reps_saved, "% compared to an unblocked DCA (CRD). A CRD would have required ", round(re_pct / 100, 2), "x more replications per treatment to detect the same effect size.")
  } else if (re_pct >= 100) {
    paste0("[INFO] Moderate Blocking Gain: Blocking contributed a modest precision increase (+", reps_saved, "%). Local environmental heterogeneity was present but mild.")
  } else {
    paste0("[!] Ineffective Blocking: Relative efficiency is ", re_pct, "% (<= 100%). Blocking did not reduce experimental error and consumed ", df_b, " error degrees of freedom. In future trials, a completely randomized design (CRD) may be more powerful.")
  }
  
  structure(
    list(
      design_type = fit$design_type,
      block_variable = block_var,
      relative_efficiency_pct = re_pct,
      reps_saved_pct = reps_saved,
      mse_actual = round(ms_e, 3),
      mse_crd_theoretical = round(mse_crd, 3),
      df_actual_error = df_e,
      df_crd_error = df_e_crd,
      interpretation = interp_msg
    ),
    class = c("agri_design_efficiency", "list")
  )
}

#' Print Method for agri_design_efficiency
#' @param x An object of class `"agri_design_efficiency"`.
#' @param ... Additional arguments.
#' @export
print.agri_design_efficiency <- function(x, ...) {
  cat(.header_box("agriDesignR: Relative Design Efficiency (RE)"))
  
  cat(paste0("  Design Evaluated: ", x$design_type, "\n"))
  if (!is.null(x$block_variable)) {
    cat(paste0("  Blocking Factor : ", x$block_variable, "\n"))
  }
  cat(paste0("  Relative Effic. : ", x$relative_efficiency_pct, " %\n\n"))
  
  cat(.section_box("Variance Comparison (Actual Design vs. Theoretical CRD)"))
    cat(paste0("  - Actual Error Variance (MSE)       : ", x$mse_actual, " (df = ", x$df_actual_error, ")\n"))
    cat(paste0("  - Theoretical CRD Variance (MSE_crd): ", x$mse_crd_theoretical, " (df = ", x$df_crd_error, ")\n"))
    cat(paste0("  - Replications Gain/Saved           : +", x$reps_saved_pct, " %\n\n"))
  
  cat(.section_box("Agronomic / Biological Assessment"))
  cat(paste0("  ", x$interpretation, "\n"))
  cat(paste0("\n", paste0(rep("=", 70), collapse = ""), "\n\n"))
  invisible(x)
}
