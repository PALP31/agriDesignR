#' Print Method for Fitted Experimental Model
#'
#' @param x An object of class `"agri_fitted_model"`.
#' @param ... Additional arguments (not used).
#' @export
print.agri_fitted_model <- function(x, ...) {
  cat(.header_box("agriDesignR: Fitted Experimental Model Engine"))
  
  cat(paste0("  Design Layout   : ", x$design_type, "\n"))
  cat(paste0("  Model Class     : ", x$model_class, "\n"))
  cat(paste0("  Engine / Family : ", x$engine, " (", x$family, ")\n"))
  cat(paste0("  Fixed Formula   : ", deparse(x$fixed_formula), "\n"))
  if (!is.null(x$random_formula)) {
    cat(paste0("  Random Terms    : ", x$random_formula, "\n"))
  }
  
  # Assumption Status Badge
  assump <- x$assumptions
  badge <- switch(
    assump$overall_status,
    "ALL_ASSUMPTIONS_SATISFIED" = "[OK] ALL STATISTICAL ASSUMPTIONS SATISFIED",
    "ACCEPTABLE_WITH_CAUTIONS" = "[!] MILD DEVIATIONS DETECTED (Robust under ANOVA)",
    "VIOLATIONS_DETECTED" = "[FAIL] ASSUMPTION VIOLATIONS DETECTED (Remedy Recommended)"
  )
  cat(paste0("\n  Health Check    : ", badge, "\n"))
  cat(paste0("    - Normality       : [", assump$normality$status, "] ", assump$normality$message, "\n"))
  cat(paste0("    - Homoscedasticity: [", assump$homoscedasticity$status, "] ", assump$homoscedasticity$message, "\n"))
  if (assump$singularity$is_singular) {
    cat(paste0("    - Singularity     : [VIOLATION] ", assump$singularity$message, "\n"))
  }
  if (assump$overdispersion$is_overdispersed) {
    cat(paste0("    - Dispersion      : [VIOLATION] ", assump$overdispersion$message, "\n"))
  }
  
  cat(.section_box("Type III ANOVA / Deviance Significance Table"))
  print(x$anova_table)
  
  cat(paste0("\n", paste0(rep("=", 70), collapse = ""), "\n"))
  cat("  Tip: Use 'summary(fit)' for parameter estimates, 'plot(fit)' for 4-panel residual graphs,\n")
  cat("       or 'remedy(fit)' if assumption violations require transformations or varIdent.\n\n")
  invisible(x)
}

#' Extract ANOVA Table from Fitted Experimental Model
#'
#' @param object An object of class `"agri_fitted_model"`.
#' @param ... Additional arguments passed to anova methods.
#' @export
anova.agri_fitted_model <- function(object, ...) {
  object$anova_table
}

#' Summary Method for Fitted Experimental Model
#'
#' @param object An object of class `"agri_fitted_model"`.
#' @param ... Additional arguments (not used).
#' @export
summary.agri_fitted_model <- function(object, ...) {
  print(object)
  
  cat(.section_box("Underlying Model Parameter Estimates"))
  print(summary(object$model))
  invisible(object)
}

#' 4-Panel Diagnostic Plots for Experimental Models
#'
#' Generates publication-ready 4-panel diagnostic plots evaluating model residuals,
#' normality Q-Q line, scale-location homoscedasticity, and treatment variance spread.
#'
#' @param x An object of class `"agri_fitted_model"`.
#' @param ... Additional arguments passed to graphics.
#' @export
plot.agri_fitted_model <- function(x, ...) {
  resids <- x$assumptions$residuals
  std_resids <- x$assumptions$std_residuals
  fitted_vals <- x$assumptions$fitted_values
  data_df <- x$data
  trt_vars <- x$treatment_factors
  model_df <- tryCatch(stats::model.frame(x$model), error = function(e) NULL)
  
  # Set 2x2 plotting grid
  old_par <- graphics::par(mfrow = c(2, 2), mar = c(4.2, 4.2, 2.5, 1.5))
  on.exit(graphics::par(old_par))
  
  # Plot 1: Residuals vs Fitted
  graphics::plot(
    fitted_vals, resids,
    xlab = "Fitted Values",
    ylab = "Residuals",
    main = "1. Residuals vs Fitted",
    pch = 19, col = "#2b5c8f",
    cex = 1.1
  )
  graphics::abline(h = 0, lty = 2, col = "red", lwd = 1.5)
  if (length(fitted_vals) > 5) {
    sm <- stats::lowess(fitted_vals, resids)
    graphics::lines(sm, col = "#e67e22", lwd = 2)
  }
  
  # Plot 2: Normal Q-Q Plot
  stats::qqnorm(
    resids,
    main = "2. Normal Q-Q (Residuals)",
    pch = 19, col = "#27ae60",
    cex = 1.1
  )
  stats::qqline(resids, col = "red", lwd = 1.5, lty = 2)
  
  # Plot 3: Scale-Location (Homoscedasticity)
  sqrt_abs_res <- sqrt(abs(std_resids))
  graphics::plot(
    fitted_vals, sqrt_abs_res,
    xlab = "Fitted Values",
    ylab = expression(sqrt("|Standardized Residuals|")),
    main = "3. Scale-Location (Spread-Level)",
    pch = 19, col = "#8e44ad",
    cex = 1.1
  )
  if (length(fitted_vals) > 5) {
    sm2 <- stats::lowess(fitted_vals, sqrt_abs_res)
    graphics::lines(sm2, col = "red", lwd = 2)
  }
  
  # Plot 4: Residuals by Treatment Group
  group_data <- if (!is.null(model_df) && nrow(model_df) == length(resids)) model_df else data_df
  if (length(trt_vars) > 0 && trt_vars[1] %in% names(group_data) &&
      length(group_data[[trt_vars[1]]]) == length(resids)) {
    grp <- as.factor(group_data[[trt_vars[1]]])
    graphics::boxplot(
      resids ~ grp,
      xlab = trt_vars[1],
      ylab = "Residuals",
      main = paste0("4. Residual Variance by ", trt_vars[1]),
      col = "#ecf0f1",
      border = "#2c3e50"
    )
    graphics::abline(h = 0, lty = 2, col = "red")
  } else {
    graphics::hist(
      resids,
      xlab = "Residuals",
      main = "4. Residual Histogram",
      col = "#3498db",
      border = "white"
    )
  }
  
  invisible(x)
}
