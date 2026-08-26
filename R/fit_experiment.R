#' Fit Intelligent Experimental Models with Multi-Engine Support and Assumption Diagnostics
#'
#' Fits appropriate linear, mixed-effects, generalized mixed-effects, or non-parametric models
#' (`lme4`, `nlme`, `glmmTMB`, `base`/`lm`, or `nonparametric`) according to the detected experimental topology,
#' calculates Type III ANOVA tables with Kenward-Roger/Satterthwaite degrees of freedom,
#' and performs a comprehensive audit of statistical assumptions.
#'
#' @param object An object of class `"agri_suggested_model"` (from \code{\link{suggest_model}}),
#'   `"agri_design_check"` (from \code{\link{check_design}}), or `NULL`.
#' @param data A `data.frame` or `tibble` (required if `object` does not contain data or if specifying directly).
#' @param response Optional character string specifying response variable name.
#' @param treatment Optional character vector specifying treatment factors.
#' @param block Optional character string specifying blocking factor.
#' @param main_plot Optional character string specifying whole-plot factor for split-plot.
#' @param sub_plot Optional character string specifying sub-plot factor for split-plot.
#' @param sub_sub_plot Optional character string for split-split-plot.
#' @param time Optional character string for repeated measures time factor.
#' @param subject Optional character string for repeated measures subject/pot factor.
#' @param covariates Optional character vector of continuous baseline covariates.
#' @param block_as Character string specifying how to treat the block factor:
#'   "auto" (default: fixed when fewer than five blocks, otherwise random),
#'   "random" (force \code{(1 | block)}), or "fixed" (force a fixed block term).
#' @param engine Character string specifying the modeling engine:
#'   `"auto"` (default: selects optimal engine based on design and family),
#'   `"lme4"` (via \code{lmerTest::lmer} or \code{lme4::glmer}),
#'   `"nlme"` (via \code{nlme::lme} or \code{nlme::gls}),
#'   `"glmmTMB"` (via \code{glmmTMB::glmmTMB}),
#'   `"lm"` / `"base"` (standard Linear Model / Classical ANOVA via \code{stats::lm}), or
#'   `"nonparametric"` (Kruskal-Wallis or Friedman rank-sum test).
#' @param reml Logical, whether to use Restricted Maximum Likelihood (REML) estimation (default = `TRUE`).
#' @param df_method Character string for degrees of freedom approximation:
#'   `"auto"`, `"Kenward-Roger"`, or `"Satterthwaite"`.
#' @param family Character string specifying distribution family (`"auto"`, `"gaussian"`,
#'   `"poisson"`, `"nbinom2"`, `"gamma"`, `"beta"`, `"binomial"`).
#' @param weights Optional variance weighting structure (e.g. for `nlme` or `glmmTMB`).
#' @param correlation Optional correlation structure (e.g. \code{nlme::corAR1()} for repeated measures).
#' @param na.action Action to take for missing values (default = \code{stats::na.omit}).
#' @param ... Additional arguments passed to the underlying model fitting function.
#'
#' @return An S3 object of class `"agri_fitted_model"` containing:
#' \describe{
#'   \item{model}{The fitted model object from the chosen engine.}
#'   \item{engine}{The R package engine used for fitting.}
#'   \item{design_type}{Detected canonical experimental design.}
#'   \item{anova_table}{Type III ANOVA / Deviance / Kruskal-Wallis significance table.}
#'   \item{assumptions}{Comprehensive audit of residuals, homoscedasticity, normality, and singularities.}
#'   \item{df_method}{Degrees of freedom approximation method used.}
#'   \item{call}{The executed model call.}
#'   \item{data}{The dataset used for fitting.}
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
#' print(fit)
#' anova(fit)
#'
#' @export
fit_experiment <- function(object = NULL,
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
                           engine = c("auto", "lme4", "nlme", "glmmTMB", "lm", "base", "nonparametric"),
                           reml = TRUE,
                           df_method = c("auto", "Kenward-Roger", "Satterthwaite"),
                           family = "auto",
                           weights = NULL,
                           correlation = NULL,
                           na.action = stats::na.omit,
                           ...,
                           block_as = c("auto", "random", "fixed")) {
  
  block_as_missing <- missing(block_as)
  block_as <- if (block_as_missing) NULL else match.arg(block_as)
  engine <- match.arg(engine)
  if (engine == "lm") engine <- "base"
  df_method <- match.arg(df_method)
  family <- match.arg(family, c("auto", "gaussian", "poisson", "nbinom2", "gamma", "beta", "binomial"))
  
  # --- 1. Resolve Suggested Model Object ---
  suggested <- NULL
  raw_data <- data
  
  if (inherits(object, "agri_suggested_model")) {
    suggested <- object
  } else if (inherits(object, "agri_design_check")) {
    suggested <- suggest_model(
      design = object,
      family = family,
      block_as = if (is.null(block_as)) "auto" else block_as
    )
    if (is.null(raw_data) && exists(object$data_name, envir = parent.frame())) {
      raw_data <- get(object$data_name, envir = parent.frame())
    }
  } else {
    if (is.null(raw_data) || is.null(response)) {
      stop("Provide either a suggested model object or both 'data' and 'response'.", call. = FALSE)
    }
    diag <- check_design(
      data = raw_data,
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
    suggested <- suggest_model(
      design = diag,
      family = family,
      block_as = if (is.null(block_as)) "auto" else block_as
    )
  }
  
  if (is.null(raw_data)) {
    stop("Data frame must be explicitly provided to 'fit_experiment' via the 'data' argument.", call. = FALSE)
  }

  suggested_block_as <- if (!is.null(suggested$block_as)) suggested$block_as else "auto"
  if (is.null(block_as)) block_as <- suggested_block_as
  if (inherits(object, "agri_suggested_model") &&
      !identical(block_as, suggested_block_as)) {
    object_specs <- suggested$input_specs
    object_response <- if (!is.null(response)) response else all.vars(suggested$fixed_formula)[1L]
    object_diag <- check_design(
      data = raw_data,
      response = object_response,
      treatment = object_specs$treatment,
      block = object_specs$block,
      main_plot = object_specs$main_plot,
      sub_plot = object_specs$sub_plot,
      sub_sub_plot = object_specs$sub_sub_plot,
      time = object_specs$time,
      subject = object_specs$subject,
      covariates = object_specs$covariates
    )
    suggested <- suggest_model(object_diag, family = family, block_as = block_as)
  }

  # Reuse specifications carried by suggested objects when explicit arguments
  # are omitted, keeping object-based and data-based calls equivalent.
  specs <- suggested$input_specs
  if (is.null(specs)) specs <- list()
  if (is.null(response)) response <- all.vars(suggested$fixed_formula)[1]
  if (is.null(treatment) && !is.null(specs$treatment)) treatment <- specs$treatment
  if (is.null(block)) block <- specs$block
  if (is.null(main_plot)) main_plot <- specs$main_plot
  if (is.null(sub_plot)) sub_plot <- specs$sub_plot
  if (is.null(sub_sub_plot)) sub_sub_plot <- specs$sub_sub_plot
  if (is.null(time)) time <- specs$time
  if (is.null(subject)) subject <- specs$subject
  if (is.null(covariates)) covariates <- specs$covariates
  .validate_name(response, "response", allow_null = FALSE)
  .validate_name_vector(treatment, "treatment")
  .validate_name(block, "block")
  .validate_name(main_plot, "main_plot")
  .validate_name(sub_plot, "sub_plot")
  .validate_name(sub_sub_plot, "sub_sub_plot")
  .validate_name(time, "time")
  .validate_name(subject, "subject")
  .validate_name_vector(covariates, "covariates")
  all_factors <- unique(c(treatment, block, main_plot, sub_plot, sub_sub_plot,
                          time, subject, covariates))
  .validate_data_columns(raw_data, response, all_factors)
  if (all(is.na(raw_data[[response]]))) {
    stop("Response variable '", response, "' contains no observed values.", call. = FALSE)
  }

  if (identical(block_as, "random") && !is.null(block)) {
    n_block_levels <- length(unique(stats::na.omit(raw_data[[block]])))
    if (n_block_levels < 5L) {
      warning(
        "Random block effect requested with ", n_block_levels,
        " levels; variance estimates may be unstable or singular.",
        call. = FALSE
      )
    }
  }
  
  # Determine effective engine
  chosen_engine <- if (engine == "auto") suggested$recommended_engine else engine
  if (chosen_engine == "base" && !is.null(suggested$random_formula_lme4) && engine == "auto") {
    chosen_engine <- "lme4"
  }
  if (identical(block_as, "random") && chosen_engine %in% c("base", "nonparametric")) {
    stop(
      "A random block effect requires a mixed-model engine; use engine = 'lme4', 'nlme', or 'glmmTMB'.",
      call. = FALSE
    )
  }
  
  # Determine distribution family
  fam_str <- if (family == "auto") suggested$suggested_family else family

  .validate_family_response(raw_data[[response]], fam_str)

  if (chosen_engine %in% c("base", "lme4") && fam_str %in% c("nbinom2", "beta")) {
    stop("Family '", fam_str, "' requires engine = 'glmmTMB'.", call. = FALSE)
  }
  
  resolve_family <- function(f_name) {
    switch(
      f_name,
      "gaussian" = stats::gaussian(),
      "poisson" = stats::poisson(),
      "binomial" = stats::binomial(),
      "gamma" = stats::Gamma(link = "log"),
      stats::gaussian()
    )
  }
  
  # --- 2. Fit Model via Engine ---
  fitted_mod <- NULL
  used_call <- NULL
  anova_tab <- NULL
  
  if (chosen_engine == "nonparametric") {
    resp_name <- all.vars(suggested$fixed_formula)[1]
    trt_candidates <- treatment
    if (is.null(trt_candidates) || length(trt_candidates) == 0L) {
      trt_candidates <- suggested$input_specs$treatment
    }
    if (is.null(trt_candidates) || length(trt_candidates) == 0L) {
      stop("At least one treatment factor is required for a non-parametric fit.", call. = FALSE)
    }
    main_trt <- trt_candidates[1L]
    
    if (!is.null(block) && block %in% names(raw_data)) {
      complete_rows <- stats::complete.cases(raw_data[[resp_name]],
                                             raw_data[[main_trt]],
                                             raw_data[[block]])
      fried_res <- stats::friedman.test(
        raw_data[[resp_name]][complete_rows],
        raw_data[[main_trt]][complete_rows],
        raw_data[[block]][complete_rows]
      )
      fitted_mod <- fried_res
      used_call <- paste0(
        "stats::friedman.test(", .quote_formula_name(resp_name), ", ",
        .quote_formula_name(main_trt), ", ", .quote_formula_name(block), ")"
      )
      
      anova_tab <- data.frame(
        Test = "Friedman Rank Sum Test (RCBD)",
        Factor = main_trt,
        Blocking = block,
        Chisq = round(fried_res$statistic, 3),
        df = fried_res$parameter,
        p_value = signif(fried_res$p.value, 5),
        stringsAsFactors = FALSE
      )
    } else {
      krusk_res <- stats::kruskal.test(
        raw_data[[resp_name]],
        raw_data[[main_trt]]
      )
      fitted_mod <- krusk_res
      used_call <- paste0(
        "stats::kruskal.test(", .quote_formula_name(resp_name), ", ",
        .quote_formula_name(main_trt), ")"
      )
      
      anova_tab <- data.frame(
        Test = "Kruskal-Wallis Rank Sum Test (CRD)",
        Factor = main_trt,
        Chisq = round(krusk_res$statistic, 3),
        df = krusk_res$parameter,
        p_value = signif(krusk_res$p.value, 5),
        stringsAsFactors = FALSE
      )
    }
  } else if (chosen_engine == "lme4") {
    has_rand <- !is.null(suggested$random_formula_lme4) && nchar(suggested$random_formula_lme4) > 0
    full_formula <- if (has_rand) {
      .build_formula_with_random(suggested$fixed_formula, suggested$random_formula_lme4)
    } else {
      suggested$fixed_formula
    }
    
    if (fam_str == "gaussian") {
      if (has_rand) {
        fitted_mod <- lmerTest::lmer(full_formula, data = raw_data, REML = reml, na.action = na.action, ...)
        used_call <- paste0("lmerTest::lmer(", deparse(full_formula), ", data = df, REML = ", reml, ")")
      } else {
        fitted_mod <- stats::lm(suggested$fixed_formula, data = raw_data, na.action = na.action, ...)
        used_call <- paste0("stats::lm(", deparse(suggested$fixed_formula), ", data = df)")
        chosen_engine <- "base"
      }
    } else {
      fam_obj <- resolve_family(fam_str)
      if (has_rand) {
        fitted_mod <- lme4::glmer(full_formula, data = raw_data, family = fam_obj, na.action = na.action, ...)
        used_call <- paste0("lme4::glmer(", deparse(full_formula), ", data = df, family = ", fam_str, ")")
      } else {
        fitted_mod <- stats::glm(suggested$fixed_formula, data = raw_data, family = fam_obj, na.action = na.action, ...)
        used_call <- paste0("stats::glm(", deparse(suggested$fixed_formula), ", data = df, family = ", fam_str, ")")
        chosen_engine <- "base"
      }
    }
  } else if (chosen_engine == "nlme") {
    if (fam_str != "gaussian") {
      stop("nlme::lme only supports Gaussian errors. Use 'engine = \"glmmTMB\"' or 'engine = \"lme4\"' for non-Gaussian families.", call. = FALSE)
    }
    fixed_form <- suggested$fixed_formula

    # nlme requires a grouping factor column for each random intercept.  A
    # fixed block plus a random whole-plot error (block:main_plot) therefore
    # uses a temporary interaction column instead of silently adding a random
    # block intercept through the nested `block/main_plot` shorthand.
    model_data <- raw_data
    ran_spec <- NULL
    if (!is.null(suggested$random_formula_lme4) && nchar(suggested$random_formula_lme4) > 0) {
      if (identical(block_as, "fixed") &&
          !is.null(specs$block) && !is.null(specs$main_plot) && !is.null(specs$sub_plot)) {
        interaction_name <- ".agri_block_main_plot"
        while (interaction_name %in% names(model_data)) {
          interaction_name <- paste0(interaction_name, "_")
        }
        model_data[[interaction_name]] <- interaction(
          model_data[[specs$block]],
          model_data[[specs$main_plot]],
          drop = TRUE,
          lex.order = TRUE
        )
        ran_spec <- .build_nlme_random_formula(interaction_name)
      } else if (!is.null(specs$block) &&
                 (identical(block_as, "random") ||
                  (identical(block_as, "auto") && !is.null(specs$main_plot)))) {
        ran_spec <- .build_nlme_random_formula(specs$block, specs$main_plot)
      } else if (!is.null(specs$block) && !identical(block_as, "fixed")) {
        ran_spec <- .build_nlme_random_formula(specs$block)
      } else if (!is.null(specs$subject) && !is.null(specs$time)) {
        ran_spec <- .build_nlme_random_formula(specs$subject)
      } else {
        stop("The suggested random-effects structure cannot be translated to nlme with the supplied factor specifications.", call. = FALSE)
      }
    }
    
    nlme_method <- if (reml) "REML" else "ML"
    if (!is.null(ran_spec)) {
      fitted_mod <- nlme::lme(fixed_form, random = ran_spec, data = model_data, method = nlme_method, weights = weights, correlation = correlation, na.action = na.action, ...)
    } else {
      fitted_mod <- nlme::gls(fixed_form, data = model_data, method = nlme_method, weights = weights, correlation = correlation, na.action = na.action, ...)
    }
    # Keep literal arguments in the model call.  Otherwise emmeans may later
    # evaluate the fitting function's local symbols (`weights`, `correlation`)
    # as unrelated functions after fit_experiment() has returned.
    fitted_mod$call$fixed <- fixed_form
    fitted_mod$call$weights <- weights
    fitted_mod$call$correlation <- correlation
    fitted_mod$call$method <- nlme_method
    used_call <- paste0("nlme::lme(", deparse(fixed_form), ", data = df, method = '", nlme_method, "')")
    
  } else if (chosen_engine == "glmmTMB") {
    if (!requireNamespace("glmmTMB", quietly = TRUE)) {
      stop("Package 'glmmTMB' is required for engine = 'glmmTMB'. Please install it.", call. = FALSE)
    }
    has_rand <- !is.null(suggested$random_formula_lme4) && nchar(suggested$random_formula_lme4) > 0
    full_formula <- if (has_rand) {
      .build_formula_with_random(suggested$fixed_formula, suggested$random_formula_lme4)
    } else {
      suggested$fixed_formula
    }
    
    fam_arg <- if (fam_str == "gaussian") stats::gaussian()
               else if (fam_str == "poisson") stats::poisson()
               else if (fam_str == "binomial") stats::binomial()
               else if (fam_str == "gamma") stats::Gamma(link = "log")
               else if (fam_str == "nbinom2") glmmTMB::nbinom2
               else if (fam_str == "beta") glmmTMB::beta_family
               else stats::gaussian()
               
    fitted_mod <- glmmTMB::glmmTMB(full_formula, data = raw_data, family = fam_arg, REML = reml, na.action = na.action, ...)
    used_call <- paste0("glmmTMB::glmmTMB(", deparse(full_formula), ", data = df, family = '", fam_str, "', REML = ", reml, ")")
    
  } else { # base / lm engine
    fixed_form <- suggested$fixed_formula
    if (fam_str == "gaussian") {
      fitted_mod <- stats::lm(fixed_form, data = raw_data, na.action = na.action, ...)
      used_call <- paste0("stats::lm(", deparse(fixed_form), ", data = df)")
    } else {
      fam_obj <- resolve_family(fam_str)
      fitted_mod <- stats::glm(fixed_form, data = raw_data, family = fam_obj, na.action = na.action, ...)
      used_call <- paste0("stats::glm(", deparse(fixed_form), ", data = df, family = ", fam_str, ")")
    }
  }
  
  # --- 3. Compute Type III ANOVA / Deviance Table ---
  if (is.null(anova_tab)) {
    anova_tab <- tryCatch({
      if (inherits(fitted_mod, "lmerModLmerTest")) {
        df_calc <- if (df_method == "Satterthwaite") "Satterthwaite" else "Kenward-Roger"
        stats::anova(fitted_mod, type = "3", ddf = df_calc)
      } else if (inherits(fitted_mod, "lme")) {
        stats::anova(fitted_mod, type = "marginal")
      } else if (inherits(fitted_mod, "lm")) {
        car::Anova(fitted_mod, type = "III")
      } else {
        car::Anova(fitted_mod, type = "III")
      }
    }, error = function(e) {
      tryCatch(car::Anova(fitted_mod, type = "II"), error = function(e2) stats::anova(fitted_mod))
    })
  }
  
  # --- 4. Audit Assumptions ---
  specs <- suggested$input_specs
  trts_only <- .resolve_treatment_factors(specs)
  
  assump <- if (chosen_engine != "nonparametric") {
    .audit_model_assumptions(
      model = fitted_mod,
      data = raw_data,
      treatment_factors = trts_only
    )
  } else {
    list(
      overall_status = "NONPARAMETRIC_FIT",
      normality = list(status = "NONPARAMETRIC", message = "Non-parametric rank test does not assume normal distribution of residuals."),
      homoscedasticity = list(status = "NONPARAMETRIC", message = "Distribution-free ranking test applied."),
      singularity = list(is_singular = FALSE),
      overdispersion = list(is_overdispersed = FALSE)
    )
  }
  
  structure(
    list(
      model = fitted_mod,
      engine = chosen_engine,
      design_type = suggested$design_type,
      model_class = if (chosen_engine == "nonparametric") "Non-Parametric Rank Model" else suggested$model_class,
      family = fam_str,
      block_as = block_as,
      anova_table = anova_tab,
      assumptions = assump,
      df_method = if (chosen_engine == "lme4" && fam_str == "gaussian") df_method else "Standard",
      fixed_formula = suggested$fixed_formula,
      random_formula = suggested$random_formula_lme4,
      call_string = used_call,
      treatment_factors = trts_only,
      covariates = covariates,
      data = raw_data,
      input_specs = list(
        treatment = treatment,
        block = block,
        main_plot = main_plot,
        sub_plot = sub_plot,
        sub_sub_plot = sub_sub_plot,
        time = time,
        subject = subject,
        covariates = covariates,
        block_as = block_as
      )
    ),
    class = c("agri_fitted_model", "list")
  )
}
