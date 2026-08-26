#' Publication-Ready High-Contrast Scientific Figures for Experimental Designs
#'
#' Generates publication-ready figures (bars or points with SE/CI error bars and
#' compact letter displays) styled for high-impact journals (Nature, Crop Science, JXB).
#' Supports single-factor, 2-way factorial (grouped bars), and 3-way factorial (grouped and faceted) designs.
#'
#' @param object An object of class `"agri_fitted_model"`, `"agri_posthoc"`, or `"agri_ranking"`.
#' @param type Plot type: `"bar"` (column plot with error bars) or `"point"` (point + error bar).
#' @param error_bar Statistic for error bars: `"se"` (Standard Error) or `"ci"` (95\% Confidence Interval).
#' @param palette Academic color palette: `"okabe_ito"`, `"forest"`, `"academic_dark"`, or `"grayscale"`.
#' @param x_var Optional character name of factor to place on X-axis.
#' @param group_var Optional character name of factor for color fill / grouping.
#' @param facet_var Optional character name of factor for panel faceting.
#' @param title Optional plot title. If `NULL`, auto-generated.
#' @param xlab Optional X-axis title.
#' @param ylab Optional Y-axis title.
#' @param posthoc Optional `"agri_posthoc"` object. If supplied, its estimates
#'   and grouping letters are used without recomputation.
#' @param trt Optional treatment factor(s) passed to \code{\link{agri_posthoc}}
#'   when `object` is a fitted model.
#' @param by Optional conditioning factor(s) passed to \code{\link{agri_posthoc}}
#'   when `object` is a fitted model.
#' @param posthoc_method Multiple-comparison method used for automatic letters.
#' @param posthoc_adjust Optional p-value adjustment passed to \code{\link{agri_posthoc}}.
#' @param posthoc_alpha Significance level used for automatic grouping letters.
#'
#' @return A `ggplot2` plot object that can be further customized or saved with \code{ggplot2::ggsave()}.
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
#' # 2-way factorial grouped plot:
#' p2 <- plot_publication(fit, type = "bar", x_var = "genotype", group_var = "temperature")
#' # print(p2)
#'
#' @export
plot_publication <- function(object,
                             type = c("bar", "point"),
                             error_bar = c("se", "ci"),
                             palette = c("okabe_ito", "forest", "academic_dark", "grayscale"),
                             x_var = NULL,
                             group_var = NULL,
                             facet_var = NULL,
                             title = NULL,
                             xlab = NULL,
                             ylab = NULL,
                             posthoc = NULL,
                             trt = NULL,
                             by = NULL,
                             posthoc_method = c("tukey", "lsd", "duncan", "scheffe", "bonferroni", "dunn"),
                             posthoc_adjust = NULL,
                             posthoc_alpha = 0.05) {
  
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required for plot_publication().", call. = FALSE)
  }
  
  type <- match.arg(type)
  error_bar <- match.arg(error_bar)
  palette <- match.arg(palette)

  posthoc_method <- match.arg(posthoc_method)
  .validate_probability(posthoc_alpha, "posthoc_alpha")
  if (!is.null(posthoc) && !inherits(posthoc, "agri_posthoc")) {
    stop("Argument 'posthoc' must be an 'agri_posthoc' object.", call. = FALSE)
  }
  if (!is.null(posthoc) && (!is.null(trt) || !is.null(by))) {
    stop("Use either 'posthoc' or 'trt'/'by', not both.", call. = FALSE)
  }

  is_fit <- inherits(object, "agri_fitted_model")
  factor_vars <- if (is_fit) object$treatment_factors else character()
  x_var_supplied <- !is.null(x_var)
  group_var_supplied <- !is.null(group_var)
  posthoc_override <- is_fit && (!is.null(trt) || !is.null(by))

  # Mappings define visual estimand for fitted models: compare group_var
  # within each x_var and facet_var level. trt/by can override this rule.
  if (is_fit) {
    if (length(factor_vars) == 0L) {
      stop("Fitted model does not declare treatment factors for publication plotting.", call. = FALSE)
    }
    if (posthoc_override) {
      # An explicit post-hoc family defines the visual estimand when mappings
      # are omitted: show treatment levels within each conditioning level.
      trt_map <- if (is.character(trt)) trt else character()
      by_map <- if (is.character(by)) by else character()
      if (is.null(x_var)) {
        x_var <- if (length(by_map) > 0L) {
          by_map[1L]
        } else if (length(trt_map) == 1L) {
          trt_map[1L]
        } else if (length(trt_map) > 1L) {
          trt_map[2L]
        } else if (length(factor_vars) >= 2L) {
          factor_vars[2L]
        } else {
          factor_vars[1L]
        }
      }
      if (is.null(group_var)) {
        group_var <- if (length(trt_map) > 0L) {
          trt_map[1L]
        } else {
          group_candidates <- setdiff(factor_vars, x_var)
          if (length(group_candidates) > 0L) group_candidates[1L] else x_var
        }
      }
      if (is.null(facet_var) && length(by_map) > 1L) facet_var <- by_map[2L]
    } else {
      if (is.null(x_var)) {
        x_var <- if (length(factor_vars) >= 2L) factor_vars[2L] else factor_vars[1L]
      }
      if (is.null(group_var)) {
        group_candidates <- setdiff(factor_vars, x_var)
        group_var <- if (length(group_candidates) > 0L) group_candidates[1L] else x_var
      }
      if (is.null(facet_var) && length(factor_vars) >= 3L) {
        facet_candidates <- setdiff(factor_vars, c(x_var, group_var))
        if (length(facet_candidates) > 0L) facet_var <- facet_candidates[1L]
      }
    }
  }

  post <- if (!is.null(posthoc)) {
    posthoc
  } else if (inherits(object, "agri_posthoc")) {
    object
  } else if (inherits(object, "agri_ranking")) {
    list(means_table = object$ranking_table, factor_name = object$factor_name)
  } else if (is_fit) {
    if (!is.null(trt) || !is.null(by)) {
      agri_posthoc(
        object,
        trt = trt,
        by = by,
        method = posthoc_method,
        adjust = posthoc_adjust,
        alpha = posthoc_alpha
      )
    } else {
      visual_by <- intersect(unique(c(x_var, facet_var)), factor_vars)
      visual_by <- setdiff(visual_by, group_var)
      if (length(factor_vars) >= 2L && group_var %in% factor_vars && length(visual_by) > 0L) {
        agri_posthoc(
          object,
          trt = group_var,
          by = visual_by,
          method = posthoc_method,
          adjust = posthoc_adjust,
          alpha = posthoc_alpha
        )
      } else {
        agri_posthoc(
          object,
          trt = factor_vars[1L],
          method = posthoc_method,
          adjust = posthoc_adjust,
          alpha = posthoc_alpha
        )
      }
    }
  } else {
    stop("Argument 'object' must be an 'agri_fitted_model', 'agri_posthoc', or 'agri_ranking' object.", call. = FALSE)
  }
  
  df_plot <- post$means_table
  non_stat_cols <- c("emmean", "Mean", "Median", "Mean_Estimate", "SE", "MAD", "df", "lower.CL", "upper.CL", "Group", "N", "Rank", "Delta_vs_Ctrl", "Percent_Gain", "Cohen_d", "Treatment_Combo")
  declared_cols <- if (!is.null(post$comparison_family)) {
    unique(c(post$comparison_family$treatment, post$comparison_family$by))
  } else if (!is.null(post$factor_name) && length(post$factor_name) == 1L) {
    post$factor_name
  } else {
    character()
  }
  trt_cols <- intersect(declared_cols, names(df_plot))
  if (length(trt_cols) == 0L) trt_cols <- setdiff(names(df_plot), non_stat_cols)
  if (length(trt_cols) == 0) trt_cols <- names(df_plot)[1]

  # Resolve X, Group, and Facet variables
  if (!x_var_supplied && !posthoc_override) {
    x_var <- if (length(trt_cols) >= 2) trt_cols[2] else trt_cols[1]
  }
  if (!group_var_supplied && !posthoc_override) {
    group_var <- if (length(trt_cols) >= 2 && x_var != trt_cols[1]) trt_cols[1] else if (length(trt_cols) >= 2) trt_cols[2] else x_var
  }
  if (is.null(facet_var) && length(trt_cols) >= 3) {
    facet_var <- trt_cols[3]
  }

  if (!x_var_supplied && !x_var %in% trt_cols) x_var <- trt_cols[1L]
  if (!group_var_supplied && !group_var %in% trt_cols) {
    group_var <- if (length(trt_cols) >= 2L) setdiff(trt_cols, x_var)[1L] else x_var
  }
  if (!is.character(x_var) || length(x_var) != 1L || !x_var %in% trt_cols) {
    stop("'x_var' must identify one treatment column in the post-hoc means table.", call. = FALSE)
  }
  if (!is.character(group_var) || length(group_var) != 1L || !group_var %in% trt_cols) {
    stop("'group_var' must identify one treatment column in the post-hoc means table.", call. = FALSE)
  }
  if (!is.null(facet_var) && (!is.character(facet_var) || length(facet_var) != 1L)) {
    stop("'facet_var' must be one character column name.", call. = FALSE)
  }
  if (!is.null(facet_var) && !facet_var %in% names(df_plot)) {
    # Preserve historical no-op for raw-data columns not estimated in post-hoc
    # means (for example, a block identifier).
    if (!is_fit || !facet_var %in% names(object$data)) {
      stop("'facet_var' must identify a column in the post-hoc means table.", call. = FALSE)
    }
    facet_var <- NULL
  }
  
  mean_val <- if ("emmean" %in% names(df_plot)) df_plot$emmean else if ("Mean" %in% names(df_plot)) df_plot$Mean else if ("Median" %in% names(df_plot)) df_plot$Median else if ("Mean_Estimate" %in% names(df_plot)) df_plot$Mean_Estimate else df_plot[[2]]
  
  se_val <- if ("SE" %in% names(df_plot)) df_plot$SE else if ("MAD" %in% names(df_plot)) df_plot$MAD else 0
  ci_available <- error_bar == "ci" &&
    all(c("lower.CL", "upper.CL") %in% names(df_plot))
  error_bar_label <- if (error_bar == "se") {
    if ("SE" %in% names(df_plot)) "SE" else if ("MAD" %in% names(df_plot)) "MAD" else "available uncertainty"
  } else {
    "95% CI"
  }
  if (error_bar == "se" && !"SE" %in% names(df_plot) && "MAD" %in% names(df_plot)) {
    warning("Standard errors are unavailable for this non-parametric result; showing MAD instead.", call. = FALSE)
  }
  if (ci_available) {
    lower_val <- df_plot$lower.CL
    upper_val <- df_plot$upper.CL
  } else if (error_bar == "ci" && "SE" %in% names(df_plot)) {
    df_val <- if ("df" %in% names(df_plot)) df_plot$df else Inf
    crit <- ifelse(is.finite(df_val), stats::qt(0.975, pmax(1, df_val)), stats::qnorm(0.975))
    lower_val <- mean_val - crit * se_val
    upper_val <- mean_val + crit * se_val
    error_bar_label <- "approx. 95% CI"
  } else {
    lower_val <- mean_val - se_val
    upper_val <- mean_val + se_val
    if (error_bar == "ci") {
      error_bar_label <- if ("MAD" %in% names(df_plot)) "MAD" else "available uncertainty"
      warning(
        "95% confidence limits are unavailable for this post-hoc object; showing the available uncertainty measure instead.",
        call. = FALSE
      )
    }
  }
  
  group_letters <- if ("Group" %in% names(df_plot)) df_plot$Group else ""
  
  plot_data <- df_plot
  plot_data$X_Factor <- as.factor(df_plot[[x_var]])
  plot_data$Group_Factor <- as.factor(df_plot[[group_var]])
  plot_data$Mean <- mean_val
  plot_data$Lower <- lower_val
  plot_data$Upper <- upper_val
  has_letters <- !is.null(group_letters) &&
    any(!is.na(group_letters) & nzchar(trimws(as.character(group_letters))))
  if (!"Group" %in% names(df_plot) || !has_letters) {
    warning(
      "No defensible compact-letter comparison is available for this plot; estimates will be shown without letters.",
      call. = FALSE
    )
    group_letters <- rep("", nrow(df_plot))
  }
  plot_data$Group_Letters <- group_letters
  
  colors_vec <- switch(
    palette,
    "okabe_ito" = c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7", "#999999"),
    "forest" = c("#2d6a4f", "#52b788", "#74c69d", "#95d5b2", "#b7e4c7", "#d8f3dc"),
    "academic_dark" = c("#00e5bc", "#4dadf7", "#ff6b6b", "#f1c40f", "#9b59b6", "#e67e22"),
    "grayscale" = c("#333333", "#666666", "#999999", "#cccccc", "#e6e6e6")
  )
  n_grp <- length(unique(plot_data$Group_Factor))
  if (n_grp > length(colors_vec)) {
    colors_vec <- grDevices::colorRampPalette(colors_vec)(n_grp)
  } else {
    colors_vec <- colors_vec[1:n_grp]
  }
  
  y_span <- max(plot_data$Upper, na.rm = TRUE) - min(plot_data$Lower, na.rm = TRUE)
  letter_offset <- y_span * 0.05
  
  is_multi <- (x_var != group_var)
  
  p <- if (is_multi) {
    ggplot2::ggplot(plot_data, ggplot2::aes(x = .data$X_Factor, y = .data$Mean, fill = .data$Group_Factor, color = .data$Group_Factor))
  } else {
    ggplot2::ggplot(plot_data, ggplot2::aes(x = .data$X_Factor, y = .data$Mean, fill = .data$X_Factor, color = .data$X_Factor))
  }
  
  if (type == "bar") {
    if (is_multi) {
      p <- p + ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.8), alpha = 0.85, width = 0.7, color = "black", linewidth = 0.4) +
        ggplot2::geom_errorbar(
          ggplot2::aes(ymin = .data$Lower, ymax = .data$Upper),
          position = ggplot2::position_dodge(width = 0.8),
          width = 0.25,
          color = "black",
          linewidth = 0.6
        ) +
        ggplot2::geom_text(
          ggplot2::aes(y = .data$Upper + letter_offset, label = .data$Group_Letters),
          position = ggplot2::position_dodge(width = 0.8),
          color = "black",
          fontface = "bold",
          size = 3.8
        )
    } else {
      p <- p + ggplot2::geom_col(alpha = 0.85, width = 0.65, color = "black", linewidth = 0.4) +
        ggplot2::geom_errorbar(
          ggplot2::aes(ymin = .data$Lower, ymax = .data$Upper),
          width = 0.2,
          color = "black",
          linewidth = 0.6
        ) +
        ggplot2::geom_text(
          ggplot2::aes(y = .data$Upper + letter_offset, label = .data$Group_Letters),
          color = "black",
          fontface = "bold",
          size = 4.0
        )
    }
  } else {
    if (is_multi) {
      p <- p + ggplot2::geom_point(position = ggplot2::position_dodge(width = 0.5), size = 3.5) +
        ggplot2::geom_errorbar(
          ggplot2::aes(ymin = .data$Lower, ymax = .data$Upper),
          position = ggplot2::position_dodge(width = 0.5),
          width = 0.2,
          linewidth = 0.6
        ) +
        ggplot2::geom_text(
          ggplot2::aes(y = .data$Upper + letter_offset, label = .data$Group_Letters),
          position = ggplot2::position_dodge(width = 0.5),
          fontface = "bold",
          size = 3.8
        )
    } else {
      p <- p + ggplot2::geom_point(size = 3.5) +
        ggplot2::geom_errorbar(
          ggplot2::aes(ymin = .data$Lower, ymax = .data$Upper),
          width = 0.2,
          linewidth = 0.6
        ) +
        ggplot2::geom_text(
          ggplot2::aes(y = .data$Upper + letter_offset, label = .data$Group_Letters),
          fontface = "bold",
          size = 4.0
        )
    }
  }
  
  if (!is.null(facet_var) && facet_var %in% names(plot_data)) {
    p <- p + ggplot2::facet_wrap(.build_one_sided_formula(facet_var))
  }
  
  p <- p +
    ggplot2::scale_fill_manual(values = colors_vec) +
    ggplot2::scale_color_manual(values = colors_vec) +
    ggplot2::labs(
      title = if (!is.null(title)) title else paste0("Treatment Effects: ", paste(trt_cols, collapse = " x ")),
      x = if (!is.null(xlab)) xlab else x_var,
      y = if (!is.null(ylab)) ylab else paste0("Estimated Mean (+/- ", error_bar_label, ")"),
      fill = group_var,
      color = group_var
    ) +
    ggplot2::theme_classic(base_size = 13) +
    ggplot2::theme(
      legend.position = if (is_multi) "top" else "none",
      plot.title = ggplot2::element_text(face = "bold", hjust = 0.5, margin = ggplot2::margin(b = 10)),
      axis.title = ggplot2::element_text(face = "bold"),
      panel.grid.major.y = ggplot2::element_line(color = "#ebebeb", linetype = "dashed"),
      strip.background = ggplot2::element_rect(fill = "#f2f2f2", color = NA),
      strip.text = ggplot2::element_text(face = "bold")
    )
  
  p
}
