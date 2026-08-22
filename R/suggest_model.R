#' Suggest Statistically Sound Model Specification Based on Experimental Design
#'
#' Translates experimental design topology (treatments, blocking, split-plot errors,
#' repeated measures, and covariates) into appropriate model formulas for standard R
#' engines (`lme4`, `nlme`, `glmmTMB`, or `lm`), accompanied by degrees of freedom
#' guidance and warnings for boundary singularities or heteroscedasticity.
#'
#' @param design An object of class `"agri_design_check"` returned by \code{\link{check_design}},
#'   or `NULL` if data arguments are supplied directly.
#' @param data Optional `data.frame` if `design` is not provided.
#' @param response Optional character string if `design` is not provided.
#' @param treatment Optional character vector of treatments if `design` is not provided.
#' @param block Optional character string of block factor.
#' @param main_plot Optional character string of main-plot factor in split-plot.
#' @param sub_plot Optional character string of sub-plot factor in split-plot.
#' @param sub_sub_plot Optional character string of sub-sub-plot factor.
#' @param time Optional character string of time factor in repeated measures.
#' @param subject Optional character string of subject / pot ID in repeated measures.
#' @param covariates Optional character vector of continuous baseline covariates.
#' @param block_as Character string specifying how to treat the block factor:
#'   `"auto"` (default: random if >= 5 blocks, fixed if < 5 blocks to avoid singularity),
#'   `"random"` (force random effect `(1|block)`), or `"fixed"` (force fixed effect `+ block`).
#' @param family Character string specifying distribution family (`"gaussian"`, `"poisson"`,
#'   `"nbinom2"`, `"gamma"`, `"beta"`, `"binomial"`, or `"auto"`).
#'
#' @return An S3 object of class `"agri_suggested_model"` containing:
#' \describe{
#'   \item{model_class}{Type of model suggested (`"LM"`, `"LMM"`, `"GLMM"`, or `"GLS"`).}
#'   \item{recommended_engine}{Primary recommended R package (`"lme4"`, `"nlme"`, `"glmmTMB"`, or `"base"`).}
#'   \item{fixed_formula}{Formula object for fixed effects.}
#'   \item{random_formula}{Formula object or character specification for random effects.}
#'   \item{call_lme4}{Executable R call for `lme4::lmer` or `lme4::glmer`.}
#'   \item{call_nlme}{Executable R call for `nlme::lme` or `nlme::gls`.}
#'   \item{call_glmmTMB}{Executable R call for `glmmTMB::glmmTMB`.}
#'   \item{df_method}{Recommended degrees of freedom approximation (`"Kenward-Roger"` or `"Satterthwaite"`).}
#'   \item{justification}{Step-by-step statistical and agronomic rationale.}
#'   \item{cautions}{Alerts regarding degrees of freedom, sample size, or boundary singularities.}
#'   \item{code_snippet}{Ready-to-run R script.}
#' }
#'
#' @examples
#' data(wheat_splitplot, package = "agriDesignR")
#' diag <- check_design(
#'   data = wheat_splitplot,
#'   response = "grain_yield",
#'   main_plot = "temperature",
#'   sub_plot = "genotype",
#'   block = "block"
#' )
#' sugg <- suggest_model(diag)
#' print(sugg)
#'
#' @export
suggest_model <- function(design = NULL,
                          data = NULL,
                          response = NULL,
                          treatment = NULL,
                          block = NULL,
                          main_plot = NULL,
                          sub_plot = NULL,
                          sub_sub_plot = NULL,
                          time = NULL,
                          subject = NULL,
                          covariates = NULL,
                          block_as = c("auto", "random", "fixed"),
                          family = "auto") {
  
  block_as <- match.arg(block_as)
  
  # --- 1. Resolve Design Check Object ---
  if (is.null(design)) {
    if (is.null(data) || is.null(response)) {
      stop("Provide either an 'agri_design_check' object to 'design' or provide 'data' and 'response'.", call. = FALSE)
    }
    design <- check_design(
      data = data,
      response = response,
      treatment = treatment,
      block = block,
      main_plot = main_plot,
      sub_plot = sub_plot,
      sub_sub_plot = sub_sub_plot,
      time = time,
      subject = subject,
      covariates = covariates
    )
  }
  
  specs <- design$input_specs
  resp_var <- design$response_name
  data_name <- design$data_name
  if (is.null(data_name) || data_name == "") data_name <- "data"
  
  # Resolve Family
  resp_audit <- design$response_audit
  suggested_fam <- if (family == "auto") {
    if (resp_audit$is_binary) "binomial"
    else if (resp_audit$is_proportion) "beta"
    else if (resp_audit$is_integer_like && max(resp_audit$n_total) > 10 && resp_audit$pct_zeros > 20) "nbinom2"
    else if (resp_audit$is_integer_like && max(resp_audit$n_total) > 10) "poisson"
    else if (!resp_audit$has_negatives && !is.na(resp_audit$skewness) && resp_audit$skewness > 1.3) "gamma"
    else "gaussian"
  } else {
    family
  }
  
  is_glmm <- suggested_fam != "gaussian"
  
  # --- 2. Build Fixed Effects Term ---
  fixed_terms <- character(0)
  
  # Factorial or single treatment terms
  if (!is.null(specs$main_plot) && !is.null(specs$sub_plot)) {
    if (!is.null(specs$sub_sub_plot)) {
      fixed_terms <- c(fixed_terms, paste0(specs$main_plot, " * ", specs$sub_plot, " * ", specs$sub_sub_plot))
    } else {
      fixed_terms <- c(fixed_terms, paste0(specs$main_plot, " * ", specs$sub_plot))
    }
  } else if (!is.null(specs$treatment)) {
    if (length(specs$treatment) == 1) {
      fixed_terms <- c(fixed_terms, specs$treatment[1])
    } else {
      fixed_terms <- c(fixed_terms, paste(specs$treatment, collapse = " * "))
    }
  }
  
  # Repeated measures time interaction
  if (!is.null(specs$time)) {
    if (length(fixed_terms) > 0) {
      fixed_terms[1] <- paste0("(", fixed_terms[1], ") * ", specs$time)
    } else {
      fixed_terms <- c(fixed_terms, specs$time)
    }
  }
  
  # Covariates
  if (!is.null(specs$covariates) && length(specs$covariates) > 0) {
    fixed_terms <- c(fixed_terms, paste(specs$covariates, collapse = " + "))
  }
  
  # Resolve Block as Fixed or Random
  n_blocks <- if (!is.null(design$blocking_summary)) design$blocking_summary$n_blocks else 0
  treat_block_as_fixed <- FALSE
  if (n_blocks > 0) {
    if (block_as == "fixed") {
      treat_block_as_fixed <- TRUE
    } else if (block_as == "auto" && n_blocks < 5 && is.null(specs$main_plot)) {
      # In standard RCBD with < 5 blocks, fixed blocks prevent boundary singularity
      treat_block_as_fixed <- TRUE
    }
  }
  
  if (treat_block_as_fixed && !is.null(specs$block)) {
    fixed_terms <- c(specs$block, fixed_terms)
  }
  
  fixed_formula_str <- paste0(resp_var, " ~ ", paste(fixed_terms, collapse = " + "))
  
  # --- 3. Build Random Effects Term and Engine Calls ---
  random_terms_lme4 <- character(0)
  random_terms_nlme <- character(0)
  justification_steps <- character(0)
  cautions <- character(0)
  
  # Split-plot Random Structure
  if (!is.null(specs$main_plot) && !is.null(specs$sub_plot)) {
    # In split-plot, Main Plot in Block is the Error A unit: (1|block) + (1|block:main_plot)
    if (!is.null(specs$block)) {
      random_terms_lme4 <- c(random_terms_lme4, paste0("(1 | ", specs$block, ")"), paste0("(1 | ", specs$block, ":", specs$main_plot, ")"))
      random_terms_nlme <- c(random_terms_nlme, paste0("~ 1 | ", specs$block, "/", specs$main_plot))
      
      justification_steps <- c(
        justification_steps,
        paste0("Hierarchical Split-Plot Structure: Whole plots are nested within blocks. Error A (whole-plot error) is modeled by '(1 | ", specs$block, ":", specs$main_plot, ")', correctly partitioning degrees of freedom for the main factor '", specs$main_plot, "'. Sub-plot error (Error B) is captured by the residual variance.")
      )
    }
  } else if (!is.null(specs$block) && !treat_block_as_fixed) {
    random_terms_lme4 <- c(random_terms_lme4, paste0("(1 | ", specs$block, ")"))
    random_terms_nlme <- c(random_terms_nlme, paste0("~ 1 | ", specs$block))
    justification_steps <- c(
      justification_steps,
      paste0("Random Block Effect: Blocks ('", specs$block, "') are treated as random draws from an environmental distribution with (1 | ", specs$block, "), recovering inter-block information.")
    )
  } else if (!is.null(specs$block) && treat_block_as_fixed) {
    justification_steps <- c(
      justification_steps,
      paste0("Fixed Block Effect: Block factor '", specs$block, "' has ", n_blocks, " levels (< 5). Estimating random intercept variance with < 5 levels frequently induces boundary singularity (variance = 0). It is modeled as a fixed blocking covariate.")
    )
  }
  
  # Repeated Measures Random Structure
  if (!is.null(specs$time) && !is.null(specs$subject)) {
    random_terms_lme4 <- c(random_terms_lme4, paste0("(1 | ", specs$subject, ")"))
    random_terms_nlme <- c(random_terms_nlme, paste0("~ 1 | ", specs$subject))
    justification_steps <- c(
      justification_steps,
      paste0("Repeated Measures: Subject identifier '", specs$subject, "' accounts for within-subject autocorrelation over time with (1 | ", specs$subject, ").")
    )
  }
  
  # Determine Model Class and Recommended Engine
  has_random <- length(random_terms_lme4) > 0
  
  if (has_random) {
    if (is_glmm) {
      model_class <- "GLMM (Generalized Linear Mixed Model)"
      recommended_engine <- if (suggested_fam %in% c("beta", "nbinom2", "gamma")) "glmmTMB" else "lme4"
    } else {
      model_class <- "LMM (Linear Mixed-Effects Model)"
      recommended_engine <- "lme4"
    }
  } else {
    if (is_glmm) {
      model_class <- "GLM (Generalized Linear Model)"
      recommended_engine <- "base"
    } else {
      model_class <- "LM (General Linear Model / ANOVA)"
      recommended_engine <- "base"
    }
  }
  
  # --- 4. Synthesize Executable Code Calls ---
  if (has_random) {
    full_lme4_formula <- paste0(fixed_formula_str, " + ", paste(random_terms_lme4, collapse = " + "))
    
    if (is_glmm) {
      call_lme4_str <- paste0("lme4::glmer(", full_lme4_formula, ", data = ", data_name, ", family = ", suggested_fam, ")")
      call_glmmTMB_str <- paste0("glmmTMB::glmmTMB(", full_lme4_formula, ", data = ", data_name, ", family = glmmTMB::", suggested_fam, ")")
      call_nlme_str <- "# nlme does not natively support non-Gaussian GLMM; use glmmTMB or lme4"
    } else {
      call_lme4_str <- paste0("lme4::lmer(", full_lme4_formula, ", data = ", data_name, ", REML = TRUE)")
      call_nlme_str <- paste0("nlme::lme(", fixed_formula_str, ", random = ", random_terms_nlme[1], ", data = ", data_name, ", method = 'REML')")
      call_glmmTMB_str <- paste0("glmmTMB::glmmTMB(", full_lme4_formula, ", data = ", data_name, ", REML = TRUE)")
    }
  } else {
    full_lme4_formula <- fixed_formula_str
    if (is_glmm) {
      call_lme4_str <- paste0("stats::glm(", fixed_formula_str, ", data = ", data_name, ", family = ", suggested_fam, ")")
      call_glmmTMB_str <- paste0("glmmTMB::glmmTMB(", fixed_formula_str, ", data = ", data_name, ", family = glmmTMB::", suggested_fam, ")")
      call_nlme_str <- call_lme4_str
    } else {
      call_lme4_str <- paste0("stats::lm(", fixed_formula_str, ", data = ", data_name, ")")
      call_nlme_str <- paste0("stats::lm(", fixed_formula_str, ", data = ", data_name, ")")
      call_glmmTMB_str <- paste0("glmmTMB::glmmTMB(", fixed_formula_str, ", data = ", data_name, ")")
    }
  }
  
  # Degrees of freedom method recommendation
  df_rec <- if (has_random && !is_glmm) {
    "Kenward-Roger approximation (via pbkrtest / lmerTest / emmeans), optimal for small sample sizes and split-plot structures."
  } else if (has_random && is_glmm) {
    "Wald z-tests or Likelihood Ratio Tests (LRT via car::Anova(..., type = 'III')). Kenward-Roger is only defined for linear mixed models."
  } else {
    "Exact F-tests (standard OLS degrees of freedom)."
  }
  
  # Build Code Snippet
  code_lines <- c(
    "# -------------------------------------------------------------",
    paste0("# agriDesignR: Recommended Model Fit for ", design$design_type),
    "# -------------------------------------------------------------",
    "library(emmeans)",
    "library(car)",
    "library(performance)"
  )
  
  if (recommended_engine == "lme4") {
    code_lines <- c(code_lines, "library(lme4)", "library(lmerTest)", "", paste0("model_fit <- ", call_lme4_str))
  } else if (recommended_engine == "glmmTMB") {
    code_lines <- c(code_lines, "library(glmmTMB)", "", paste0("model_fit <- ", call_glmmTMB_str))
  } else if (recommended_engine == "nlme") {
    code_lines <- c(code_lines, "library(nlme)", "", paste0("model_fit <- ", call_nlme_str))
  } else {
    code_lines <- c(code_lines, "", paste0("model_fit <- ", call_lme4_str))
  }
  
  code_lines <- c(
    code_lines,
    "",
    "# ANOVA / Deviance Significance Table (Type III):",
    "car::Anova(model_fit, type = 'III')",
    "",
    "# Assumption Diagnostics & Residual Checks:",
    "performance::check_model(model_fit)"
  )
  
  structure(
    list(
      design_type = design$design_type,
      model_class = model_class,
      recommended_engine = recommended_engine,
      suggested_family = suggested_fam,
      fixed_formula = stats::as.formula(fixed_formula_str),
      fixed_formula_str = fixed_formula_str,
      random_formula_lme4 = if (has_random) paste(random_terms_lme4, collapse = " + ") else NULL,
      call_lme4 = call_lme4_str,
      call_nlme = call_nlme_str,
      call_glmmTMB = call_glmmTMB_str,
      df_method = df_rec,
      justification = justification_steps,
      cautions = unique(c(design$warnings, cautions)),
      code_snippet = paste(code_lines, collapse = "\n")
    ),
    class = c("agri_suggested_model", "list")
  )
}
