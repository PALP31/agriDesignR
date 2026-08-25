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
  posthoc_vars <- unique(c(target_trt, by))
  missing_posthoc_vars <- setdiff(posthoc_vars, names(fit$data))
  if (length(missing_posthoc_vars) > 0L) {
    stop("Post-hoc factor columns not found in fitted data: ",
         paste(missing_posthoc_vars, collapse = ", "), call. = FALSE)
  }
  
  # --- 2. Non-Parametric Post-Hoc (Kruskal-Wallis / Dunn) ---
  if (fit$engine == "nonparametric" || method == "dunn") {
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
    full_p <- matrix(1, nrow = length(lvls), ncol = length(lvls), dimnames = list(lvls, lvls))
    for (r in rownames(p_mat)) {
      for (c in colnames(p_mat)) {
        if (!is.na(p_mat[r, c])) {
          full_p[r, c] <- p_mat[r, c]
          full_p[c, r] <- p_mat[r, c]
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
    
    grp_tab <- agri_res$groups
    grp_tab$Treatment <- rownames(grp_tab)
    names(grp_tab)[names(grp_tab) == target_trt[1]] <- "Mean"
    names(grp_tab)[names(grp_tab) == "groups"] <- "Group"
    
    means_df <- grp_tab[, c("Treatment", names(grp_tab)[!names(grp_tab) %in% c("Treatment", "Group")]), drop = FALSE]
    means_df$Group <- grp_tab$Group
    names(means_df)[1] <- target_trt[1]
    
    return(structure(
      list(
        means_table = means_df,
        contrasts_table = if (!is.null(agri_res$comparison)) agri_res$comparison else NULL,
        method = paste0("agricolae::", method, ".test"),
        alpha = alpha,
        factor_name = target_trt[1],
        by_factor = NULL,
        is_nonparametric = FALSE
      ),
      class = c("agri_posthoc", "list")
    ))
  }
  
  # --- 4. Robust emmeans Post-Hoc (LMM / GLMM / Multi-Factor / Simple Effects) ---
  em_emm <- tryCatch({
    if (is.null(by)) {
      emmeans::emmeans(fit$model, specs = target_trt, ...)
    } else {
      emmeans::emmeans(fit$model, specs = target_trt, by = by, ...)
    }
  }, error = function(e) {
    emmeans::emmeans(fit$model, specs = target_trt[1], ...)
  })
  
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
  
  pairs_res <- emmeans::contrast(em_emm, method = "pairwise", adjust = adj_method)
  pairs_df <- as.data.frame(pairs_res)
  
  emm_df <- as.data.frame(em_emm)
  
  # Group assignment by slice if 'by' is provided
  if (!is.null(by) && all(by %in% names(emm_df))) {
    # Process slice by slice
    slice_vars <- by
    emm_df$Slice_ID <- apply(emm_df[slice_vars], 1, paste, collapse = "_")
    unique_slices <- unique(emm_df$Slice_ID)
    
    emm_df$Group <- ""
    
    for (sl in unique_slices) {
      sl_rows <- which(emm_df$Slice_ID == sl)
      sl_sub <- emm_df[sl_rows, ]
      
      combo_names <- if (length(target_trt) == 1) {
        as.character(sl_sub[[target_trt[1]]])
      } else {
        apply(sl_sub[target_trt], 1, paste, collapse = " ")
      }
      
      means_vec <- if ("emmean" %in% names(sl_sub)) sl_sub$emmean else sl_sub[[ncol(sl_sub)]]
      names(means_vec) <- combo_names
      
      # Filter pairs for this slice
      p_mat <- matrix(1, nrow = length(combo_names), ncol = length(combo_names), dimnames = list(combo_names, combo_names))
      
      # Match slice in pairs_df
      pairs_sl <- pairs_df
      for (b_col in slice_vars) {
        if (b_col %in% names(pairs_sl)) {
          slice_val <- sl_sub[[b_col]][1]
          pairs_sl <- pairs_sl[pairs_sl[[b_col]] == slice_val, ]
        }
      }
      
      if (nrow(pairs_sl) > 0) {
        for (i in 1:nrow(pairs_sl)) {
          contrast_str <- as.character(pairs_sl$contrast[i])
          parts <- strsplit(contrast_str, " - ")[[1]]
          parts <- gsub("^\\(|\\)$", "", parts)
          if (length(parts) == 2 && parts[1] %in% combo_names && parts[2] %in% combo_names) {
            pval <- pairs_sl$p.value[i]
            p_mat[parts[1], parts[2]] <- pval
            p_mat[parts[2], parts[1]] <- pval
          }
        }
      }
      
      let_sl <- .assign_cld(p_mat, means_vec, alpha = alpha)
      emm_df$Group[sl_rows] <- let_sl[combo_names]
    }
    
    emm_df$Slice_ID <- NULL
    
  } else {
    # Full multi-factor without slicing
    combo_names <- if (length(target_trt) == 1) {
      as.character(emm_df[[target_trt[1]]])
    } else {
      apply(emm_df[target_trt], 1, paste, collapse = " ")
    }
    
    means_vec <- if ("emmean" %in% names(emm_df)) emm_df$emmean else emm_df[[ncol(emm_df)]]
    names(means_vec) <- combo_names
    
    p_mat <- matrix(1, nrow = length(combo_names), ncol = length(combo_names), dimnames = list(combo_names, combo_names))
    for (i in 1:nrow(pairs_df)) {
      contrast_str <- as.character(pairs_df$contrast[i])
      parts <- strsplit(contrast_str, " - ")[[1]]
      parts <- gsub("^\\(|\\)$", "", parts)
      if (length(parts) == 2 && parts[1] %in% combo_names && parts[2] %in% combo_names) {
        pval <- pairs_df$p.value[i]
        p_mat[parts[1], parts[2]] <- pval
        p_mat[parts[2], parts[1]] <- pval
      }
    }
    
    letters_vec <- .assign_cld(p_mat, means_vec, alpha = alpha)
    emm_df$Group <- letters_vec[combo_names]
  }
  
  structure(
    list(
      means_table = emm_df,
      contrasts_table = pairs_df,
      method = paste0("emmeans (", method, ", adjust = '", adj_method, "')"),
      alpha = alpha,
      factor_name = paste(target_trt, collapse = " x "),
      by_factor = by,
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
  n <- length(means)
  sorted_idx <- order(means, decreasing = TRUE)
  sorted_names <- names(means)[sorted_idx]
  
  letters_list <- character(n)
  names(letters_list) <- sorted_names
  
  current_letter_code <- 97 # 'a'
  
  for (i in 1:n) {
    i_name <- sorted_names[i]
    if (letters_list[i_name] == "") {
      curr_char <- rawToChar(as.raw(current_letter_code))
      letters_list[i_name] <- curr_char
      if (i < n) {
        for (j in (i + 1):n) {
          j_name <- sorted_names[j]
          if (p_mat[i_name, j_name] >= alpha) {
            letters_list[j_name] <- paste0(letters_list[j_name], curr_char)
          }
        }
      }
      current_letter_code <- current_letter_code + 1
    }
  }
  
  for (k in names(letters_list)) {
    if (letters_list[k] == "") letters_list[k] <- "a"
  }
  
  letters_list[names(means)]
}
