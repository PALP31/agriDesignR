#' Suggest Statistically Sound Model Specification Based on Experimental Design
#'
#' Translates experimental design topology (treatments, blocking, split-plot errors,
#' repeated measures, and covariates) into appropriate model formulas for standard R
#' engines, providing explicit comparisons between **Classical ANOVA (`aov`/`lm`)**
#' and **Linear Mixed Models (`lme4`/`nlme`)**.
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
#'   \item{fixed_formula_str}{Character representation of fixed formula.}
#'   \item{random_formula}{Formula object or character specification for random effects.}
#'   \item{random_formula_lme4}{Character representation of lme4 random structure.}
#'   \item{call_classical_aov}{Ready-to-run Classical ANOVA call with standard F-tests.}
#'   \item{call_lme4}{Executable R call for `lme4::lmer` or `lme4::glmer`.}
#'   \item{call_nlme}{Executable R call for `nlme::lme` or `nlme::gls`.}
#'   \item{call_glmmTMB}{Executable R call for `glmmTMB::glmmTMB`.}
#'   \item{df_method}{Recommended degrees of freedom approximation (`"Kenward-Roger"` or `"Satterthwaite"`).}
#'   \item{paradigm_guidance}{Clear guidance on when to choose Classical ANOVA vs. Mixed Models.}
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
  block_choices <- c("auto", "random", "fixed")
  family_choices <- c("auto", "gaussian", "poisson", "nbinom2", "gamma", "beta", "binomial")
  # Version 0.1.0 placed `family` immediately after `covariates`. If an old
  # positional call supplies a family there, it is received by `block_as` in
  # the extended signature; remap it before validating the new option.
  if (length(block_as) == 1L && !is.na(block_as) && block_as %in% setdiff(family_choices, "auto") &&
      (length(family) == 1L && identical(family, "auto"))) {
    family <- block_as
    block_as <- "auto"
  } else if (length(block_as) == 1L && !is.na(block_as) && block_as %in% setdiff(family_choices, "auto") &&
             length(family) == 1L && !is.na(family) && family %in% setdiff(block_choices, "auto")) {
    swapped <- block_as
    block_as <- family
    family <- swapped
  }
  block_as <- match.arg(block_as)
  family <- match.arg(family, family_choices)
  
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
  if (block_as != "auto" && is.null(specs$block)) {
    stop("'block_as' = '", block_as, "' requires a blocking factor via 'block'.", call. = FALSE)
  }
  
  # Resolve Family safely
  resp_audit <- design$response_audit
  suggested_fam <- if (family == "auto") {
    if (isTRUE(resp_audit$is_binary)) "binomial"
    else if (isTRUE(resp_audit$is_proportion) && !isTRUE(resp_audit$has_proportion_boundary)) "beta"
    else if (isTRUE(resp_audit$is_proportion)) "gaussian"
    else if (isTRUE(resp_audit$is_integer_like) && isTRUE(resp_audit$n_unique > 1L) && isTRUE(resp_audit$max_value > 10) && resp_audit$pct_zeros > 20) "nbinom2"
    else if (isTRUE(resp_audit$is_integer_like) && isTRUE(resp_audit$n_unique > 1L) && isTRUE(resp_audit$max_value > 10)) "poisson"
    else if (!isTRUE(resp_audit$has_negatives) && !is.na(resp_audit$skewness) && resp_audit$skewness > 1.5) "gamma"
    else "gaussian"
  } else {
    family
  }
  
  is_glmm <- suggested_fam != "gaussian"
  
  # --- 2. Build Fixed Effects Term ---
  fixed_terms <- character(0)
  q_name <- .quote_formula_name
  
  # Treatment Factors
  if (!is.null(specs$main_plot) && !is.null(specs$sub_plot)) {
    if (!is.null(specs$sub_sub_plot)) {
      fixed_terms <- c(fixed_terms, paste(q_name(specs$main_plot), q_name(specs$sub_plot), q_name(specs$sub_sub_plot), sep = " * "))
    } else {
      fixed_terms <- c(fixed_terms, paste(q_name(specs$main_plot), q_name(specs$sub_plot), sep = " * "))
    }
  } else if (!is.null(specs$treatment)) {
    if (length(specs$treatment) == 1) {
      fixed_terms <- c(fixed_terms, q_name(specs$treatment[1]))
    } else {
      fixed_terms <- c(fixed_terms, paste(q_name(specs$treatment), collapse = " * "))
    }
  }
  
  # Repeated measures time interaction
  if (!is.null(specs$time)) {
    if (length(fixed_terms) > 0) {
      fixed_terms[1] <- paste0("(", fixed_terms[1], ") * ", q_name(specs$time))
    } else {
      fixed_terms <- c(fixed_terms, q_name(specs$time))
    }
  }
  
  # Covariates
  if (!is.null(specs$covariates) && length(specs$covariates) > 0) {
    fixed_terms <- c(fixed_terms, paste(q_name(specs$covariates), collapse = " + "))
  }
  
  # Resolve Block as Fixed or Random
  n_blocks <- if (!is.null(design$blocking_summary)) design$blocking_summary$n_blocks else 0
  treat_block_as_fixed <- FALSE
  if (n_blocks > 0) {
    if (block_as == "fixed") {
      treat_block_as_fixed <- TRUE
    } else if (block_as == "auto" && n_blocks < 5 && is.null(specs$main_plot)) {
      treat_block_as_fixed <- TRUE
    }
  }
  
  if (treat_block_as_fixed && !is.null(specs$block)) {
    fixed_terms <- c(q_name(specs$block), fixed_terms)
  }
  
  fixed_formula <- .build_formula(resp_var, fixed_terms)
  fixed_formula_str <- paste(deparse(fixed_formula), collapse = " ")
  
  # --- 3. Build Random Effects Term and Engine Calls ---
  random_terms_lme4 <- character(0)
  random_terms_nlme <- character(0)
  justification_steps <- character(0)
  cautions <- character(0)
  if (block_as == "random" && n_blocks > 0 && n_blocks < 5) {
    cautions <- c(
      cautions,
      paste0(
        "Explicit random block requested with ", n_blocks,
        " levels; variance estimates may be unstable or singular. Inspect isSingular() and the block variance before inference."
      )
    )
  }
  
  # Classical ANOVA call synthesis
  call_aov_str <- ""
  if (!is.null(specs$main_plot) && !is.null(specs$sub_plot)) {
    call_aov_str <- paste0(
      "stats::aov(", q_name(resp_var), " ~ ",
      if (!is.null(specs$block)) paste0(q_name(specs$block), " + ") else "",
      q_name(specs$main_plot), " * ", q_name(specs$sub_plot),
      if (!is.null(specs$block)) paste0(" + Error(", q_name(specs$block), "/", q_name(specs$main_plot), ")") else "",
      ", data = ", data_name, ")"
    )
  } else if (!is.null(specs$block)) {
    call_aov_str <- paste0(
      "stats::aov(", q_name(resp_var), " ~ ", q_name(specs$block), " + ",
      if (length(specs$treatment) > 1) paste(q_name(specs$treatment), collapse = " * ") else q_name(specs$treatment[1]),
      ", data = ", data_name, ")"
    )
  } else {
    call_aov_str <- paste0(
      "stats::aov(", q_name(resp_var), " ~ ",
      if (length(specs$treatment) > 1) paste(q_name(specs$treatment), collapse = " * ") else q_name(specs$treatment[1]),
      ", data = ", data_name, ")"
    )
  }
  
  # Split-plot Random Structure
  if (!is.null(specs$main_plot) && !is.null(specs$sub_plot)) {
    if (!is.null(specs$block)) {
      if (block_as == "fixed") {
        random_terms_lme4 <- c(random_terms_lme4, paste0("(1 | ", q_name(specs$block), ":", q_name(specs$main_plot), ")"))
      } else {
        random_terms_lme4 <- c(
          random_terms_lme4,
          paste0("(1 | ", q_name(specs$block), ")"),
          paste0("(1 | ", q_name(specs$block), ":", q_name(specs$main_plot), ")")
        )
      }
      random_terms_nlme <- c(random_terms_nlme, paste0("~ 1 | ", q_name(specs$block), "/", q_name(specs$main_plot)))
      
      justification_steps <- c(
        justification_steps,
        paste0("Split-Plot Hierarchy: Error A (whole-plot error) is modeled by '(1 | ", specs$block, ":", specs$main_plot, ")' testing factor '", specs$main_plot, "'. Sub-plot error (Error B) is captured by the residual variance.")
      )
    }
  } else if (!is.null(specs$block) && !treat_block_as_fixed) {
    random_terms_lme4 <- c(random_terms_lme4, paste0("(1 | ", q_name(specs$block), ")"))
    random_terms_nlme <- c(random_terms_nlme, paste0("~ 1 | ", q_name(specs$block)))
    justification_steps <- c(
      justification_steps,
      paste0("Random Block Effect: Blocks ('", specs$block, "') are treated as random draws from an environmental distribution with (1 | ", specs$block, ").")
    )
  } else if (!is.null(specs$block) && treat_block_as_fixed) {
    justification_steps <- c(
      justification_steps,
      paste0("Fixed Block Effect: Block factor '", specs$block, "' has ", n_blocks, " levels (< 5). Estimating random intercept variance with < 5 levels can induce boundary singularity. Modeled as a fixed blocking covariate.")
    )
  }
  
  # Repeated Measures Random Structure
  if (!is.null(specs$time) && !is.null(specs$subject)) {
    random_terms_lme4 <- c(random_terms_lme4, paste0("(1 | ", q_name(specs$subject), ")"))
    random_terms_nlme <- c(random_terms_nlme, paste0("~ 1 | ", q_name(specs$subject)))
    justification_steps <- c(
      justification_steps,
      paste0("Repeated Measures: Subject identifier '", specs$subject, "' accounts for within-subject correlation over time with (1 | ", specs$subject, ").")
    )
  }
  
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
      model_class <- "LM (General Linear Model / Classical ANOVA)"
      recommended_engine <- "base"
    }
  }
  
  # --- 4. Synthesize Executable Code Calls ---
  if (has_random) {
    full_lme4_formula <- paste(deparse(.build_formula(resp_var, fixed_terms, random_terms_lme4)), collapse = " ")
    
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
  
  df_rec <- if (has_random && !is_glmm) {
    "Kenward-Roger approximation (via pbkrtest / lmerTest / emmeans), optimal for small sample sizes and split-plot structures."
  } else if (!has_random && !is_glmm) {
    "Exact F-test residual degrees of freedom from Classical ANOVA (Omitted parameter estimation uncertainty)."
  } else {
    "Wald Chi-square / Z-test asymptotic approximations for GLMM."
  }
  
  paradigm_guide <- paste0(
    "- WHEN TO USE CLASSICAL ANOVA (aov / lm): When data are balanced, blocks are treated as fixed environmental controls, and standard F-tests are required for agronomy thesis/paper tables.\n",
    "- WHEN TO USE MIXED MODELS (lme4): When data have missing plots/unbalance, hierarchical whole-plot nesting (Split-Plot), random block sampling, or non-Gaussian count/proportion distributions."
  )
  
  code_snippet_full <- paste0(
    "# ------------------------------------------------------------\n",
    "# Option A: Classical ANOVA (stats::aov / lm)\n",
    "# ------------------------------------------------------------\n",
    "fit_aov <- ", call_aov_str, "\n",
    "summary(fit_aov)\n",
    "TukeyHSD(fit_aov) # Classical Tukey comparisons\n\n",
    "# ------------------------------------------------------------\n",
    "# Option B: Linear Mixed Model (lme4 / Kenward-Roger)\n",
    "# ------------------------------------------------------------\n",
    "fit_lmm <- ", call_lme4_str, "\n",
    "car::Anova(fit_lmm, type = 'III', test.statistic = 'F')\n",
    "emmeans::emmeans(fit_lmm, pairwise ~ ", if (length(specs$treatment) > 0) specs$treatment[1] else "treatment", ", adjust = 'tukey')\n"
  )
  
  structure(
    list(
      design_type = design$design_type,
      model_class = model_class,
      recommended_engine = recommended_engine,
      suggested_family = suggested_fam,
      block_as = block_as,
      fixed_formula = fixed_formula,
      fixed_formula_str = fixed_formula_str,
      random_formula = if (has_random) paste(random_terms_lme4, collapse = " + ") else NULL,
      random_formula_lme4 = if (has_random) paste(random_terms_lme4, collapse = " + ") else NULL,
      call_classical_aov = call_aov_str,
      call_lme4 = call_lme4_str,
      call_nlme = call_nlme_str,
      call_glmmTMB = call_glmmTMB_str,
      df_method = df_rec,
      paradigm_guidance = paradigm_guide,
      justification = justification_steps,
      cautions = cautions,
      code_snippet = code_snippet_full,
      input_specs = specs
    ),
    class = c("agri_suggested_model", "list")
  )
}
