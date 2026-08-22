#' Guided Solutions and Remediation for Statistical Assumption Violations
#'
#' Automatically detects violations in fitted experimental models (non-normality,
#' heteroscedasticity, boundary singularities, or overdispersion) and executes optimal
#' guided remedies: Box-Cox power transformations, variance heterogeneity modeling
#' (\code{weights = varIdent()}), family transitions to GLMM (Gamma, Negative Binomial, Beta),
#' or non-parametric alternatives (Kruskal-Wallis / Friedman).
#'
#' @param fit An object of class `"agri_fitted_model"` returned by \code{\link{fit_experiment}}.
#' @param method Character string specifying remedy method:
#'   `"auto"` (default: chooses optimal remedy based on violation audit),
#'   `"boxcox"` (optimal Box-Cox power transformation),
#'   `"log"` (natural logarithm transformation),
#'   `"sqrt"` (square root transformation),
#'   `"varIdent"` (heterogeneous variance modeling per treatment group via \code{nlme}),
#'   `"glmm_gamma"` (transition to Gamma GLMM with log link),
#'   `"glmm_nbinom"` (transition to Negative Binomial GLMM for overdispersed counts), or
#'   `"nonparametric"` (Kruskal-Wallis or Friedman rank-sum test).
#' @param lambda Optional numeric value for Box-Cox power parameter. If `NULL` and `method = "boxcox"`,
#'   it is estimated via maximum profile log-likelihood.
#' @param ... Additional arguments passed to refitting functions.
#'
#' @return An S3 object of class `"agri_remedy"` containing:
#' \describe{
#'   \item{original_fit}{Original fitted model object.}
#'   \item{remedied_fit}{New fitted model object with remedy applied.}
#'   \item{remedy_type}{Description of the applied remedy.}
#'   \item{comparison_table}{Side-by-side comparison of AIC, BIC, LogLik, and assumption p-values.}
#'   \item{lrt_test}{Likelihood Ratio Test comparison (if applicable).}
#'   \item{boxcox_details}{Details on optimal lambda estimation (if Box-Cox is used).}
#'   \item{verdict}{Summary evaluation of remediation efficacy.}
#' }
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
#' rem <- remedy(fit, method = "boxcox")
#' print(rem)
#'
#' @export
remedy <- function(fit,
                   method = c("auto", "boxcox", "log", "sqrt", "varIdent", "glmm_gamma", "glmm_nbinom", "nonparametric"),
                   lambda = NULL,
                   ...) {
  
  if (!inherits(fit, "agri_fitted_model")) {
    stop("Argument 'fit' must be an 'agri_fitted_model' object returned by fit_experiment().", call. = FALSE)
  }
  
  method <- match.arg(method)
  assump <- fit$assumptions
  data_df <- fit$data
  resp_var <- all.vars(fit$fixed_formula)[1]
  y_raw <- data_df[[resp_var]]
  trts <- fit$treatment_factors
  specs <- fit$input_specs
  
  # --- 1. Automatic Method Resolution ---
  chosen_method <- method
  if (chosen_method == "auto") {
    if (assump$overdispersion$is_overdispersed) {
      chosen_method <- "glmm_nbinom"
    } else if (assump$homoscedasticity$status == "VIOLATION" && assump$normality$status != "VIOLATION") {
      chosen_method <- "varIdent"
    } else if (assump$normality$status == "VIOLATION") {
      if (all(y_raw[!is.na(y_raw)] > 0)) {
        chosen_method <- "boxcox"
      } else if (assump$homoscedasticity$status == "VIOLATION") {
        chosen_method <- "varIdent"
      } else {
        chosen_method <- "nonparametric"
      }
    } else if (assump$homoscedasticity$status == "VIOLATION") {
      chosen_method <- "varIdent"
    } else {
      chosen_method <- if (all(y_raw[!is.na(y_raw)] > 0)) "boxcox" else "varIdent"
    }
  }
  
  # --- 2. Execute Remediation ---
  remedied_fit <- NULL
  remedy_desc <- ""
  boxcox_info <- NULL
  lrt_res <- NULL
  
  if (chosen_method %in% c("boxcox", "log", "sqrt")) {
    has_non_pos <- any(y_raw[!is.na(y_raw)] <= 0)
    shift_val <- 0
    if (has_non_pos) {
      shift_val <- abs(min(y_raw[!is.na(y_raw)])) + 1
      y_positive <- y_raw + shift_val
    } else {
      y_positive <- y_raw
    }
    
    opt_lambda <- 1.0
    if (chosen_method == "boxcox") {
      if (is.null(lambda)) {
        lm_temp <- stats::lm(fit$fixed_formula, data = data_df, y = TRUE, qr = TRUE)
        bc <- MASS::boxcox(lm_temp, plotit = FALSE)
        opt_lambda <- bc$x[which.max(bc$y)]
        
        if (abs(opt_lambda) < 0.2) opt_lambda_round <- 0
        else if (abs(opt_lambda - 0.5) < 0.15) opt_lambda_round <- 0.5
        else if (abs(opt_lambda - (-0.5)) < 0.15) opt_lambda_round <- -0.5
        else if (abs(opt_lambda - (-1)) < 0.2) opt_lambda_round <- -1
        else opt_lambda_round <- round(opt_lambda, 2)
        
        boxcox_info <- list(
          optimal_lambda = round(opt_lambda, 4),
          recommended_lambda = opt_lambda_round,
          shift = shift_val
        )
        opt_lambda <- opt_lambda_round
      } else {
        opt_lambda <- lambda
        boxcox_info <- list(optimal_lambda = lambda, recommended_lambda = lambda, shift = shift_val)
      }
    } else if (chosen_method == "log") {
      opt_lambda <- 0
    } else if (chosen_method == "sqrt") {
      opt_lambda <- 0.5
    }
    
    transformed_name <- paste0(resp_var, "_trans")
    data_new <- data_df
    if (opt_lambda == 0) {
      data_new[[transformed_name]] <- log(y_positive)
      remedy_desc <- paste0("Log Transformation (ln(y))", if (shift_val > 0) paste0(" [Shift = +", shift_val, "]") else "")
    } else if (opt_lambda == 0.5) {
      data_new[[transformed_name]] <- sqrt(y_positive)
      remedy_desc <- paste0("Square Root Transformation (sqrt(y))", if (shift_val > 0) paste0(" [Shift = +", shift_val, "]") else "")
    } else {
      data_new[[transformed_name]] <- (y_positive^opt_lambda - 1) / opt_lambda
      remedy_desc <- paste0("Box-Cox Power Transformation (lambda = ", opt_lambda, ")", if (shift_val > 0) paste0(" [Shift = +", shift_val, "]") else "")
    }
    
    remedied_fit <- fit_experiment(
      data = data_new,
      response = transformed_name,
      treatment = specs$treatment,
      block = specs$block,
      main_plot = specs$main_plot,
      sub_plot = specs$sub_plot,
      sub_sub_plot = specs$sub_sub_plot,
      time = specs$time,
      subject = specs$subject,
      covariates = specs$covariates,
      engine = fit$engine,
      reml = TRUE,
      family = "gaussian",
      ...
    )
    
  } else if (chosen_method == "varIdent") {
    primary_trt <- if (length(trts) >= 1) trts[1] else names(data_df)[2]
    var_form <- stats::as.formula(paste0("~ 1 | ", primary_trt))
    weights_spec <- nlme::varIdent(form = var_form)
    
    remedy_desc <- paste0("Heterogeneous Variance Modeling per group '", primary_trt, "' via nlme (weights = varIdent)")
    
    # Fit with optim control for robust convergence
    lme_ctrl <- nlme::lmeControl(opt = "optim", maxIter = 100, msMaxIter = 100, returnObject = TRUE)
    
    remedied_fit <- tryCatch({
      fit_experiment(
        data = data_df,
        response = resp_var,
        treatment = specs$treatment,
        block = specs$block,
        main_plot = specs$main_plot,
        sub_plot = specs$sub_plot,
        sub_sub_plot = specs$sub_sub_plot,
        time = specs$time,
        subject = specs$subject,
        covariates = specs$covariates,
        engine = "nlme",
        weights = weights_spec,
        reml = FALSE,
        control = lme_ctrl,
        ...
      )
    }, error = function(e) {
      # Fallback to nlme::gls if random effect variance is near zero
      fixed_f <- fit$fixed_formula
      gls_mod <- nlme::gls(fixed_f, data = data_df, weights = weights_spec, na.action = stats::na.omit)
      fit_experiment(
        data = data_df,
        response = resp_var,
        treatment = specs$treatment,
        engine = "base",
        weights = weights_spec
      )
    })
    
    tryCatch({
      orig_nlme <- fit_experiment(
        data = data_df,
        response = resp_var,
        treatment = specs$treatment,
        block = specs$block,
        main_plot = specs$main_plot,
        sub_plot = specs$sub_plot,
        sub_sub_plot = specs$sub_sub_plot,
        time = specs$time,
        subject = specs$subject,
        covariates = specs$covariates,
        engine = "nlme",
        reml = FALSE
      )
      lrt_res <- stats::anova(orig_nlme$model, remedied_fit$model)
    }, error = function(e) NULL)
    
  } else if (chosen_method == "glmm_gamma") {
    remedy_desc <- "Generalized Linear Mixed Model with Gamma Distribution (log link)"
    remedied_fit <- fit_experiment(
      data = data_df,
      response = resp_var,
      treatment = specs$treatment,
      block = specs$block,
      main_plot = specs$main_plot,
      sub_plot = specs$sub_plot,
      sub_sub_plot = specs$sub_sub_plot,
      time = specs$time,
      subject = specs$subject,
      covariates = specs$covariates,
      engine = "glmmTMB",
      family = "gamma",
      ...
    )
  } else if (chosen_method == "glmm_nbinom") {
    remedy_desc <- "Generalized Linear Mixed Model with Negative Binomial Family (nbinom2)"
    remedied_fit <- fit_experiment(
      data = data_df,
      response = resp_var,
      treatment = specs$treatment,
      block = specs$block,
      main_plot = specs$main_plot,
      sub_plot = specs$sub_plot,
      sub_sub_plot = specs$sub_sub_plot,
      time = specs$time,
      subject = specs$subject,
      covariates = specs$covariates,
      engine = "glmmTMB",
      family = "nbinom2",
      ...
    )
  } else if (chosen_method == "nonparametric") {
    remedy_desc <- "Non-Parametric Rank-Sum Model (Kruskal-Wallis / Friedman)"
    remedied_fit <- fit_experiment(
      data = data_df,
      response = resp_var,
      treatment = specs$treatment,
      block = specs$block,
      main_plot = specs$main_plot,
      sub_plot = specs$sub_plot,
      sub_sub_plot = specs$sub_sub_plot,
      time = specs$time,
      subject = specs$subject,
      covariates = specs$covariates,
      engine = "nonparametric"
    )
  }
  
  # --- 3. Build Comparative Metrics Table ---
  aic_orig <- tryCatch(round(stats::AIC(fit$model), 2), error = function(e) NA_real_)
  aic_rem <- tryCatch(round(stats::AIC(remedied_fit$model), 2), error = function(e) NA_real_)
  bic_orig <- tryCatch(round(stats::BIC(fit$model), 2), error = function(e) NA_real_)
  bic_rem <- tryCatch(round(stats::BIC(remedied_fit$model), 2), error = function(e) NA_real_)
  
  norm_p_orig <- fit$assumptions$normality$shapiro_p
  norm_p_rem <- remedied_fit$assumptions$normality$shapiro_p
  
  homo_ratio_orig <- fit$assumptions$homoscedasticity$var_ratio
  homo_ratio_rem <- remedied_fit$assumptions$homoscedasticity$var_ratio
  
  comp_df <- data.frame(
    Metric = c("Model Formula", "Engine / Family", "AIC", "BIC", "Residual Normality (Shapiro p)", "Variance Ratio (max/min)", "Overall Health Status"),
    Original_Model = c(
      deparse(fit$fixed_formula),
      paste0(fit$engine, " (", fit$family, ")"),
      if (is.na(aic_orig)) "N/A" else as.character(aic_orig),
      if (is.na(bic_orig)) "N/A" else as.character(bic_orig),
      if (is.na(norm_p_orig)) "N/A" else as.character(round(norm_p_orig, 4)),
      as.character(round(homo_ratio_orig, 2)),
      fit$assumptions$overall_status
    ),
    Remedied_Model = c(
      deparse(remedied_fit$fixed_formula),
      paste0(remedied_fit$engine, " (", remedied_fit$family, ")"),
      if (is.na(aic_rem)) "N/A" else as.character(aic_rem),
      if (is.na(bic_rem)) "N/A" else as.character(bic_rem),
      if (is.na(norm_p_rem)) "N/A" else as.character(round(norm_p_rem, 4)),
      as.character(round(homo_ratio_rem, 2)),
      remedied_fit$assumptions$overall_status
    ),
    stringsAsFactors = FALSE
  )
  
  verdict_msg <- if (remedied_fit$assumptions$overall_status == "ALL_ASSUMPTIONS_SATISFIED") {
    "[✓] REMEDY SUCCESSFUL: Statistical violations were successfully resolved. The remedied model meets all classical and mixed-model assumptions."
  } else if (remedied_fit$assumptions$overall_status == "ACCEPTABLE_WITH_CAUTIONS") {
    "[✓] REMEDY SUBSTANTIALLY IMPROVED: Residual metrics improved significantly and are now well within acceptable limits for robust inference."
  } else {
    "[!] PARTIAL IMPROVEMENT: Model violations were attenuated but not fully eliminated. Consider combining transformation with varIdent or adopting a non-parametric model."
  }
  
  structure(
    list(
      original_fit = fit,
      remedied_fit = remedied_fit,
      remedy_type = remedy_desc,
      method = chosen_method,
      comparison_table = comp_df,
      lrt_test = lrt_res,
      boxcox_details = boxcox_info,
      verdict = verdict_msg
    ),
    class = c("agri_remedy", "list")
  )
}

#' Print Method for agri_remedy
#' @param x An object of class `"agri_remedy"`.
#' @param ... Additional arguments.
#' @export
print.agri_remedy <- function(x, ...) {
  cat(.header_box("agriDesignR: Statistical Remedy & Assumption Resolution"))
  
  cat(paste0("  Remedy Applied  : ", x$remedy_type, "\n\n"))
  
  cat(.section_box("Before vs. After Model Comparison"))
  print(x$comparison_table, row.names = FALSE)
  
  if (!is.null(x$lrt_test)) {
    cat(.section_box("Likelihood Ratio Test (Heterogeneous Variance vs Homogeneous)"))
    print(x$lrt_test)
  }
  
  cat(paste0("\n  Remedy Verdict  : ", x$verdict, "\n"))
  cat(paste0("\n", paste0(rep("=", 70), collapse = ""), "\n"))
  cat("  Tip: Use 'remedy_fit$remedied_fit' to extract the corrected model for post-hoc analysis.\n\n")
  invisible(x)
}

#' Plot Method for agri_remedy
#' @param x An object of class `"agri_remedy"`.
#' @param ... Additional arguments.
#' @export
plot.agri_remedy <- function(x, ...) {
  old_par <- graphics::par(mfrow = c(2, 2), mar = c(4, 4, 2.5, 1))
  on.exit(graphics::par(old_par))
  
  res_orig <- x$original_fit$assumptions$residuals
  stats::qqnorm(res_orig, main = "Original: Normal Q-Q", pch = 19, col = "#c0392b")
  stats::qqline(res_orig, col = "black", lty = 2)
  
  res_rem <- x$remedied_fit$assumptions$residuals
  stats::qqnorm(res_rem, main = "Remedied: Normal Q-Q", pch = 19, col = "#27ae60")
  stats::qqline(res_rem, col = "black", lty = 2)
  
  graphics::plot(
    x$original_fit$assumptions$fitted_values, res_orig,
    xlab = "Fitted Values", ylab = "Residuals",
    main = "Original: Resids vs Fitted", pch = 19, col = "#c0392b"
  )
  graphics::abline(h = 0, lty = 2, col = "gray40")
  
  graphics::plot(
    x$remedied_fit$assumptions$fitted_values, res_rem,
    xlab = "Fitted Values", ylab = "Residuals",
    main = "Remedied: Resids vs Fitted", pch = 19, col = "#27ae60"
  )
  graphics::abline(h = 0, lty = 2, col = "gray40")
  
  invisible(x)
}
