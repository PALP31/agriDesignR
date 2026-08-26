#' Unified Post-Hoc Multiple Comparisons with Grouping Letters for Experimental Designs
#'
#' Performs classical (Tukey HSD, Fisher's LSD, Duncan, Scheffe, Bonferroni) and
#' modern (emmeans with Kenward-Roger degrees of freedom) pairwise comparisons for
#' single-factor, 2-way factorial, and 3-way factorial models. Supports simple effects
#' decomposition via the `by` argument when factorial interactions are significant.
#'
#' @param fit An object of class `"agri_fitted_model"` returned by \code{\link{fit_experiment}}.
#' @param trt Optional character string or vector of treatment factor names to compare.
#'   If `NULL`, defaults to the primary treatment factor.
#' @param by Optional character string or vector specifying conditioning/slicing factor(s)
#'   for simple effects analysis (e.g., `by = "temperature"` to compare genotypes within each temperature level).
#' @param method Character string specifying the post-hoc method:
#'   `"tukey"` (Tukey's Honestly Significant Difference),
#'   `"lsd"` (Fisher's Least Significant Difference),
#'   `"duncan"` (Duncan's Multiple Range Test),
#'   `"scheffe"` (Scheffe's test),
#'   `"bonferroni"` (Bonferroni adjustment), or
#'   `"dunn"` (for non-parametric rank comparisons).
#' @param alpha Significance level for letter grouping (default = 0.05).
#' @param adjust P-value adjustment method for pairwise tests (e.g. `"tukey"`, `"bonferroni"`, `"holm"`, `"none"`).
#' @param ... Additional arguments passed to \code{emmeans::emmeans} or \code{agricolae}.
#'
#' @return An S3 object of class `"agri_posthoc"` containing:
#' \describe{
#'   \item{means_table}{Data frame containing treatment levels, estimated marginal means (or medians), SE, df, CI, and grouping letters.}
#'   \item{contrasts_table}{Data frame of all pairwise comparisons with differences, standard errors, test statistics, and adjusted p-values.}
#'   \item{method}{Name of the multiple comparison method used.}
#'   \item{alpha}{Significance threshold used.}
#'   \item{factor_name}{Treatment factor evaluated.}
#'   \item{by_factor}{Conditioning/slicing factor(s) if simple effects were evaluated.}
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
#' # Simple effects: compare genotypes within each temperature level
#' post_simple <- agri_posthoc(fit, trt = "genotype", by = "temperature", method = "tukey")
#' print(post_simple)
#'
#' @export
agri_posthoc <- function(fit,
                         trt = NULL,
                         by = NULL,
                         method = c("tukey", "lsd", "duncan", "scheffe", "bonferroni", "dunn"),
                         alpha = 0.05,
                         adjust = NULL,
                         ...) {
  
  if (!inherits(fit, "agri_fitted_model")) {
    stop("Argument 'fit' must be an 'agri_fitted_model' object returned by fit_experiment().", call. = FALSE)
  }
  
  method <- match.arg(method)
  .validate_probability(alpha, "alpha")
  
  # --- 1. Identify Target Factor ---
  target_trt <- trt
  if (is.null(target_trt)) {
    target_trt <- fit$treatment_factors
    if (length(target_trt) == 0) {
      stop("No treatment factors found in the fitted model to perform post-hoc comparisons.", call. = FALSE)
    }
  }
  .validate_name_vector(target_trt, "trt", allow_null = FALSE)
  .validate_name_vector(by, "by")
  if (length(intersect(target_trt, by)) > 0L) {
    stop("'trt' and 'by' must contain different factor names.", call. = FALSE)
  }
  posthoc_vars <- unique(c(target_trt, by))
  missing_posthoc_vars <- setdiff(posthoc_vars, names(fit$data))
  if (length(missing_posthoc_vars) > 0L) {
    stop("Post-hoc factor columns not found in fitted data: ",
         paste(missing_posthoc_vars, collapse = ", "), call. = FALSE)
  }
  for (factor_name in posthoc_vars) {
    observed_levels <- unique(fit$data[[factor_name]][!is.na(fit$data[[factor_name]])])
    if (length(observed_levels) < 2L) {
      stop("Post-hoc factor '", factor_name,
           "' must contain at least two observed levels for a comparison.",
           call. = FALSE)
    }
  }
  
  # --- 2. Non-Parametric Post-Hoc (Kruskal-Wallis / Dunn) ---
  if (fit$engine == "nonparametric" || method == "dunn") {
    if (length(target_trt) != 1L || !is.null(by)) {
      stop("Non-parametric post-hoc comparisons currently require one treatment factor and no 'by' slices.", call. = FALSE)
    }
    data_df <- fit$data
    resp_name <- all.vars(fit$fixed_formula)[1]
    grp_col <- as.factor(data_df[[target_trt[1]]])
    y_val <- data_df[[resp_name]]
    
    pw_res <- stats::pairwise.wilcox.test(y_val, grp_col, p.adjust.method = if (is.null(adjust)) "holm" else adjust)
    
    medians <- tapply(y_val, grp_col, stats::median, na.rm = TRUE)
    mads <- tapply(y_val, grp_col, stats::mad, na.rm = TRUE)
    counts <- tapply(y_val, grp_col, function(x) sum(!is.na(x)))
    
    p_mat <- pw_res$p.value
    lvls <- levels(grp_col)
    full_p <- matrix(NA_real_, nrow = length(lvls), ncol = length(lvls), dimnames = list(lvls, lvls))
    diag(full_p) <- 1
    if (!is.null(p_mat) && length(p_mat) > 0L) {
      for (r in rownames(p_mat)) {
        for (c in colnames(p_mat)) {
          if (!is.na(p_mat[r, c])) {
            full_p[r, c] <- p_mat[r, c]
            full_p[c, r] <- p_mat[r, c]
          }
        }
      }
    }
    
    letters_vec <- .assign_cld(full_p, medians, alpha = alpha)
    
    means_df <- data.frame(
      Treatment = names(medians),
      N = as.vector(counts),
      Median = as.vector(medians),
      MAD = as.vector(mads),
      Group = letters_vec,
      stringsAsFactors = FALSE
    )
    names(means_df)[1] <- target_trt[1]
    means_df <- means_df[order(-means_df$Median), ]
    
    p_pairs <- as.data.frame(as.table(p_mat))
    p_pairs <- p_pairs[!is.na(p_pairs$Freq), ]
    names(p_pairs) <- c("Level_1", "Level_2", "Adj_P_Value")
    
    return(structure(
      list(
        means_table = means_df,
        contrasts_table = p_pairs,
        method = "Pairwise Wilcoxon / Dunn Rank Test",
        alpha = alpha,
        factor_name = target_trt[1],
        by_factor = NULL,
        adjust = if (is.null(adjust)) "holm" else adjust,
        estimand = "group medians",
        comparison_family = list(
          treatment = target_trt,
          by = NULL,
          adjust = if (is.null(adjust)) "holm" else adjust,
          alpha = alpha,
          estimand = "group medians"
        ),
        is_nonparametric = TRUE
      ),
      class = c("agri_posthoc", "list")
    ))
  }
  
  # --- 3. Classical agricolae Post-Hoc for Base LM / ANOVA (Single Factor, no by) ---
  if (is.null(by) && fit$engine == "base" && inherits(fit$model, "lm") && method %in% c("lsd", "duncan", "scheffe") && length(target_trt) == 1) {
    aov_mod <- stats::aov(fit$fixed_formula, data = fit$data)
    
    agri_res <- switch(
      method,
      "lsd" = agricolae::LSD.test(aov_mod, target_trt[1], alpha = alpha, p.adj = if (is.null(adjust)) "none" else adjust),
      "duncan" = agricolae::duncan.test(aov_mod, target_trt[1], alpha = alpha),
      "scheffe" = agricolae::scheffe.test(aov_mod, target_trt[1], alpha = alpha)
    )
    
    grp_tab <- as.data.frame(agri_res$groups, stringsAsFactors = FALSE)
    group_col <- if ("groups" %in% names(grp_tab)) "groups" else "Group"
    if (!group_col %in% names(grp_tab)) {
      stop("The classical post-hoc result did not contain compact-letter groups.", call. = FALSE)
    }
    mean_candidates <- setdiff(names(grp_tab), group_col)
    if (length(mean_candidates) == 0L) {
      stop("The classical post-hoc result did not contain treatment means.", call. = FALSE)
    }
    level_names <- rownames(grp_tab)
    means_df <- data.frame(
      stringsAsFactors = FALSE,
      stats::setNames(list(level_names), target_trt[1]),
      Mean = as.numeric(grp_tab[[mean_candidates[1L]]]),
      Group = as.character(grp_tab[[group_col]])
    )

    # agricolae stores standard errors and confidence limits in a separate
    # means table. Carry them into the common post-hoc contract when present.
    if (is.data.frame(agri_res$means) && nrow(agri_res$means) > 0L) {
      info <- agri_res$means[match(level_names, rownames(agri_res$means)), , drop = FALSE]
      if ("se" %in% names(info)) means_df$SE <- as.numeric(info$se)
      if ("LCL" %in% names(info)) means_df$lower.CL <- as.numeric(info$LCL)
      if ("UCL" %in% names(info)) means_df$upper.CL <- as.numeric(info$UCL)
    }
    if (is.data.frame(agri_res$statistics) && "Df" %in% names(agri_res$statistics)) {
      means_df$df <- rep(as.numeric(agri_res$statistics$Df[1L]), nrow(means_df))
    }
    
    return(structure(
      list(
        means_table = means_df,
        contrasts_table = if (!is.null(agri_res$comparison)) agri_res$comparison else NULL,
        method = paste0("agricolae::", method, ".test"),
        alpha = alpha,
        factor_name = target_trt[1],
        by_factor = NULL,
        adjust = if (is.null(adjust)) "none" else adjust,
        estimand = "estimated marginal means",
        comparison_family = list(
          treatment = target_trt,
          by = NULL,
          adjust = if (is.null(adjust)) "none" else adjust,
          alpha = alpha,
          estimand = "estimated marginal means"
        ),
        is_nonparametric = FALSE
      ),
      class = c("agri_posthoc", "list")
    ))
  }
  
  # --- 4. Robust emmeans Post-Hoc (LMM / GLMM / Multi-Factor / Simple Effects) ---
  adj_method <- if (!is.null(adjust)) {
    adjust
  } else if (method == "tukey") {
    "tukey"
  } else if (method == "lsd") {
    "none"
  } else if (method == "bonferroni") {
    "bonferroni"
  } else if (method == "scheffe") {
    "scheffe"
  } else {
    "tukey"
  }
  if (method == "duncan") {
    warning(
      "Duncan's test is only implemented for base ANOVA objects; using Tukey-adjusted emmeans comparisons for this model.",
      call. = FALSE
    )
  }
  emm_args <- c(
    list(object = fit$model, specs = target_trt),
    if (is.null(by)) list() else list(by = by),
    list(...)
  )
  # Models fitted inside fit_experiment use local formula/data symbols.  Pass
  # the stored data explicitly so emmeans can recover the reference grid for
  # nlme and other engines even after the fitting call has returned.
  if (is.null(names(emm_args)) || !"data" %in% names(emm_args)) {
    emm_args$data <- fit$data
  }
  em_emm <- tryCatch({
    do.call(emmeans::emmeans, emm_args)
  }, error = function(e) {
    stop("Unable to compute estimated marginal means for the requested comparison: ",
         conditionMessage(e), call. = FALSE)
  })

  pairs_res <- emmeans::contrast(em_emm, method = "pairwise", adjust = adj_method)
  pairs_df <- as.data.frame(pairs_res)
  
  emm_df <- as.data.frame(em_emm)
  if (!requireNamespace("multcomp", quietly = TRUE)) {
    stop("Package 'multcomp' is required for compact-letter displays.", call. = FALSE)
  }
  cld_args <- list(
    object = em_emm,
    alpha = alpha,
    adjust = adj_method,
    sort = FALSE,
    Letters = c(letters, LETTERS, ".")
  )
  if (!is.null(by)) cld_args$by <- by
  cld_df <- tryCatch(
    as.data.frame(do.call(multcomp::cld, cld_args)),
    error = function(e) {
      stop("Unable to assign compact-letter groups from structured emmeans results: ",
           conditionMessage(e), call. = FALSE)
    }
  )
  group_col <- intersect(c(".group", ".signif.set", ".equiv.set"), names(cld_df))[1]
  key_vars <- unique(c(target_trt, by))
  if (is.na(group_col) || any(!key_vars %in% names(emm_df)) ||
      any(!key_vars %in% names(cld_df))) {
    stop("Unable to align compact-letter groups with estimated marginal means; specify 'trt' and 'by' explicitly.", call. = FALSE)
  }
  row_key <- function(df, vars) {
    do.call(paste, c(lapply(df[vars], as.character), sep = "\u001f"))
  }
  cld_idx <- match(row_key(emm_df, key_vars), row_key(cld_df, key_vars))
  if (anyNA(cld_idx)) {
    stop("Unable to align compact-letter groups with estimated marginal means; specify 'trt' and 'by' explicitly.", call. = FALSE)
  }
  emm_df$Group <- gsub("[[:space:]]+", "", as.character(cld_df[[group_col]][cld_idx]))
  
  structure(
    list(
      means_table = emm_df,
      contrasts_table = pairs_df,
      method = paste0("emmeans (", method, ", adjust = '", adj_method, "')"),
      alpha = alpha,
      factor_name = paste(target_trt, collapse = " x "),
      by_factor = by,
      adjust = adj_method,
      estimand = "estimated marginal means",
      comparison_family = list(
        treatment = target_trt,
        by = by,
        adjust = adj_method,
        alpha = alpha,
        estimand = "estimated marginal means"
      ),
      is_nonparametric = FALSE
    ),
    class = c("agri_posthoc", "list")
  )
}

#' Print Method for agri_posthoc
#' @param x An object of class `"agri_posthoc"`.
#' @param ... Additional arguments.
#' @export
print.agri_posthoc <- function(x, ...) {
  cat(.header_box(paste0("agriDesignR: Post-Hoc Multiple Comparisons (", x$method, ")")))
  cat(paste0("  Factor Evaluated: ", x$factor_name, "\n"))
  if (!is.null(x$by_factor)) {
    cat(paste0("  Simple Effects  : Sliced by '", paste(x$by_factor, collapse = ", "), "'\n"))
  }
  if (!is.null(x$adjust)) {
    cat(paste0("  P-value Adjustment: ", x$adjust, "\n"))
  }
  if (!is.null(x$estimand)) {
    cat(paste0("  Estimand         : ", x$estimand, "\n"))
  }
  cat(paste0("  Significance (alpha): ", x$alpha, "\n\n"))
  
  cat(.section_box("Estimated Treatment Means & Significance Groups"))
  print(x$means_table, row.names = FALSE)
  
  if (!is.null(x$contrasts_table) && nrow(x$contrasts_table) > 0) {
    cat(.section_box("Pairwise Contrasts & Differences"))
    print(utils::head(x$contrasts_table, 15), row.names = FALSE)
    if (nrow(x$contrasts_table) > 15) {
      cat(paste0("  ... [Showing 15 of ", nrow(x$contrasts_table), " comparisons]\n"))
    }
  }
  
  cat(paste0("\n", paste0(rep("=", 70), collapse = ""), "\n\n"))
  invisible(x)
}

#' Helper to assign CLD letters from p-value matrix
#' @keywords internal
#' @noRd
.assign_cld <- function(p_mat, means, alpha = 0.05) {
  .validate_probability(alpha, "alpha")
  if (!is.numeric(means) || is.null(names(means)) || anyNA(means) ||
      anyDuplicated(names(means))) {
    stop("'means' must be a named numeric vector without missing or duplicate levels.", call. = FALSE)
  }
  p_mat <- as.matrix(p_mat)
  if (!is.numeric(p_mat)) {
    stop("Pairwise p-value matrix must be numeric.", call. = FALSE)
  }
  n <- length(means)
  if (n == 0L || nrow(p_mat) != n || ncol(p_mat) != n ||
      is.null(rownames(p_mat)) || is.null(colnames(p_mat)) ||
      !identical(rownames(p_mat), colnames(p_mat)) ||
      !setequal(rownames(p_mat), names(means))) {
    stop("Pairwise p-value matrix must be square and named with the same levels as 'means'.", call. = FALSE)
  }
  if (any(!is.na(p_mat) & (!is.finite(p_mat) | p_mat < 0 | p_mat > 1))) {
    stop("Pairwise p-values must be finite numbers between 0 and 1.", call. = FALSE)
  }
  off_diag <- !diag(n)
  if (anyNA(p_mat[off_diag])) {
    stop("Pairwise p-value matrix contains missing comparisons; cannot assign compact-letter groups.", call. = FALSE)
  }
  if (any(abs(p_mat[off_diag] - t(p_mat)[off_diag]) > 1e-8)) {
    stop("Pairwise p-value matrix must be symmetric.", call. = FALSE)
  }
  diag(p_mat) <- 1
  letters_out <- multcompView::multcompLetters(
    p_mat,
    compare = "<",
    threshold = alpha,
    Letters = c(letters, LETTERS, ".")
  )$Letters
  unname(letters_out[names(means)])
}
