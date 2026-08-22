#' Audit Statistical Assumptions for Agricultural and Biological Models
#'
#' Evaluates classic and modern statistical assumptions (residual normality,
#' homoscedasticity across treatment groups, random effects distributions,
#' boundary singularities, and overdispersion) with plain-language biological interpretations.
#'
#' @param model A fitted model object (`lmerMod`, `lmerModLmerTest`, `lme`, `glmmTMB`, `lm`, or `glm`).
#' @param data The `data.frame` used to fit the model.
#' @param treatment_factors Character vector of treatment factor names for group-level variance auditing.
#' @param alpha Significance threshold for hypothesis tests (default = 0.05).
#'
#' @return A list containing structured assumption tests, numeric metrics, diagnostic flags,
#'   and plain-language biological interpretations.
#'
#' @keywords internal
#' @noRd
.audit_model_assumptions <- function(model, data, treatment_factors = NULL, alpha = 0.05) {
  
  # --- 1. Extract Residuals and Fitted Values ---
  resids <- tryCatch({
    if (inherits(model, "lmerMod") || inherits(model, "glmerMod")) {
      stats::residuals(model, type = "pearson")
    } else if (inherits(model, "lme")) {
      stats::residuals(model, type = "normalized")
    } else if (inherits(model, "glmmTMB")) {
      stats::residuals(model, type = "pearson")
    } else if (inherits(model, "lm")) {
      stats::rstandard(model)
    } else {
      stats::residuals(model)
    }
  }, error = function(e) stats::residuals(model))
  
  fitted_vals <- stats::fitted(model)
  n_obs <- length(resids)
  
  # Standardize residuals for outlier check
  s_res <- stats::sd(resids, na.rm = TRUE)
  std_resids <- if (!is.na(s_res) && s_res > 0) (resids - mean(resids, na.rm = TRUE)) / s_res else resids
  
  # --- 2. Residual Normality Audit ---
  shapiro_res <- tryCatch({
    if (n_obs >= 3 && n_obs <= 5000) {
      stats::shapiro.test(resids)
    } else {
      list(statistic = NA_real_, p.value = NA_real_)
    }
  }, error = function(e) list(statistic = NA_real_, p.value = NA_real_))
  
  m3 <- mean((resids - mean(resids, na.rm = TRUE))^3, na.rm = TRUE)
  s3 <- (stats::sd(resids, na.rm = TRUE))^3
  skewness_val <- if (!is.na(s3) && s3 > 0) m3 / s3 else 0
  
  outliers_idx <- which(abs(std_resids) > 3.0)
  n_outliers <- length(outliers_idx)
  
  norm_p <- shapiro_res$p.value
  norm_status <- if (is.na(norm_p)) {
    "UNTESTED"
  } else if (norm_p >= alpha && abs(skewness_val) < 0.8) {
    "PASSED"
  } else if (norm_p >= 0.01 && abs(skewness_val) < 1.2) {
    "ACCEPTABLE"
  } else {
    "VIOLATION"
  }
  
  norm_msg <- switch(
    norm_status,
    "PASSED" = paste0("Residuals follow a normal distribution (Shapiro-Wilk W = ", round(shapiro_res$statistic, 3), ", p = ", round(norm_p, 4), ")."),
    "ACCEPTABLE" = paste0("Mild deviation from normality (W = ", round(shapiro_res$statistic, 3), ", p = ", round(norm_p, 4), ", skewness = ", round(skewness_val, 2), "). ANOVA F-tests remain robust under moderate sample sizes."),
    "VIOLATION" = paste0("Significant departure from normality (W = ", round(shapiro_res$statistic, 3), ", p = ", round(norm_p, 4), ", skewness = ", round(skewness_val, 2), "). Consider Box-Cox / log transformation or Gamma GLMM."),
    "UNTESTED" = "Sample size too large or small for Shapiro-Wilk test."
  )
  
  # --- 3. Homoscedasticity / Variance Homogeneity Audit ---
  mf <- tryCatch(stats::model.frame(model), error = function(e) data)
  
  grp_factor <- NULL
  if (!is.null(treatment_factors)) {
    valid_trts <- intersect(treatment_factors, names(mf))
    if (length(valid_trts) == 1) {
      grp_factor <- as.factor(mf[[valid_trts[1]]])
    } else if (length(valid_trts) > 1) {
      grp_factor <- interaction(mf[valid_trts], drop = TRUE)
    }
  }
  
  var_ratio <- 1.0
  levene_p <- NA_real_
  levene_stat <- NA_real_
  
  if (!is.null(grp_factor) && length(grp_factor) == length(resids) && nlevels(grp_factor) > 1) {
    grp_vars <- tapply(resids, grp_factor, stats::var, na.rm = TRUE)
    grp_vars_clean <- grp_vars[!is.na(grp_vars) & grp_vars > 0]
    if (length(grp_vars_clean) > 1) {
      var_ratio <- max(grp_vars_clean) / min(grp_vars_clean)
    }
    
    # Levene's Test
    levene_res <- tryCatch({
      car::leveneTest(resids ~ grp_factor)
    }, error = function(e) NULL)
    
    if (!is.null(levene_res) && nrow(levene_res) >= 1) {
      levene_stat <- levene_res$`F value`[1]
      levene_p <- levene_res$`Pr(>F)`[1]
    }
  }
  
  # Rigorous decision logic combining Levene p-value and variance ratio
  homo_status <- if (!is.na(levene_p)) {
    if (levene_p >= alpha) {
      if (var_ratio <= 4.0) "PASSED" else "ACCEPTABLE"
    } else if (levene_p >= 0.01) {
      "ACCEPTABLE"
    } else {
      "VIOLATION"
    }
  } else {
    if (var_ratio <= 3.0) "PASSED" else if (var_ratio <= 6.0) "ACCEPTABLE" else "VIOLATION"
  }
  
  homo_msg <- switch(
    homo_status,
    "PASSED" = paste0("Equal variance across treatment groups confirmed (Variance ratio max/min = ", round(var_ratio, 2), "x", if (!is.na(levene_p)) paste0(", Levene p = ", round(levene_p, 4)) else "", ")."),
    "ACCEPTABLE" = paste0("Moderate variance spread across groups (Variance ratio = ", round(var_ratio, 2), "x", if (!is.na(levene_p)) paste0(", Levene p = ", round(levene_p, 4)) else "", "). ANOVA F-tests remain robust when group sizes are balanced."),
    "VIOLATION" = paste0("Significant heteroscedasticity confirmed (Levene p = ", if (!is.na(levene_p)) round(levene_p, 4) else "N/A", ", Variance ratio = ", round(var_ratio, 2), "x). Recommend modeling heterogeneous variance via 'remedy(fit, method = \"varIdent\")'."),
    "UNTESTED" = "No treatment factor grouping provided for group variance audit."
  )
  
  # --- 4. Boundary Singularity Audit (Mixed Models) ---
  is_singular <- FALSE
  singular_msg <- NULL
  if (inherits(model, "lmerMod") || inherits(model, "glmerMod")) {
    is_singular <- lme4::isSingular(model, tol = 1e-4)
    if (is_singular) {
      singular_msg <- "Singular fit detected! At least one random effect variance component is estimated at or near zero (boundary collapse). The random effect may have too few levels (< 5) or zero variance."
    }
  }
  
  # --- 5. Overdispersion Audit (GLM / GLMM Poisson / Binomial) ---
  is_overdispersed <- FALSE
  disp_ratio <- 1.0
  disp_msg <- NULL
  
  if (inherits(model, "glm") || inherits(model, "glmerMod") || inherits(model, "glmmTMB")) {
    pearson_chisq <- sum(resids^2, na.rm = TRUE)
    df_resid <- stats::df.residual(model)
    if (!is.null(df_resid) && !is.na(df_resid) && df_resid > 0) {
      disp_ratio <- pearson_chisq / df_resid
      if (disp_ratio > 1.5) {
        is_overdispersed <- TRUE
        disp_msg <- paste0("Overdispersion detected (Pearson Chi2/df = ", round(disp_ratio, 2), " > 1.5). Consider Negative Binomial ('nbinom2') or quasi-distribution.")
      }
    }
  }
  
  # --- 6. Overall Health Assessment ---
  overall_status <- if (norm_status == "VIOLATION" || homo_status == "VIOLATION" || is_singular || is_overdispersed) {
    "VIOLATIONS_DETECTED"
  } else if (norm_status == "ACCEPTABLE" || homo_status == "ACCEPTABLE") {
    "ACCEPTABLE_WITH_CAUTIONS"
  } else {
    "ALL_ASSUMPTIONS_SATISFIED"
  }
  
  list(
    overall_status = overall_status,
    residuals = resids,
    std_residuals = std_resids,
    fitted_values = fitted_vals,
    normality = list(
      status = norm_status,
      shapiro_stat = shapiro_res$statistic,
      shapiro_p = shapiro_res$p.value,
      skewness = skewness_val,
      n_outliers = n_outliers,
      outliers_idx = outliers_idx,
      message = norm_msg
    ),
    homoscedasticity = list(
      status = homo_status,
      var_ratio = var_ratio,
      levene_stat = levene_stat,
      levene_p = levene_p,
      message = homo_msg
    ),
    singularity = list(
      is_singular = is_singular,
      message = singular_msg
    ),
    overdispersion = list(
      is_overdispersed = is_overdispersed,
      dispersion_ratio = disp_ratio,
      message = disp_msg
    )
  )
}
