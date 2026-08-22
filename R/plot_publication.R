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
                             ylab = NULL) {
  
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required for plot_publication().", call. = FALSE)
  }
  
  type <- match.arg(type)
  error_bar <- match.arg(error_bar)
  palette <- match.arg(palette)
  
  post <- if (inherits(object, "agri_posthoc")) {
    object
  } else if (inherits(object, "agri_ranking")) {
    list(means_table = object$ranking_table, factor_name = object$factor_name)
  } else if (inherits(object, "agri_fitted_model")) {
    agri_posthoc(object)
  } else {
    stop("Argument 'object' must be an 'agri_fitted_model', 'agri_posthoc', or 'agri_ranking' object.", call. = FALSE)
  }
  
  df_plot <- post$means_table
  non_stat_cols <- c("emmean", "Mean", "Median", "Mean_Estimate", "SE", "MAD", "df", "lower.CL", "upper.CL", "Group", "N", "Rank", "Delta_vs_Ctrl", "Percent_Gain", "Cohen_d", "Treatment_Combo")
  trt_cols <- setdiff(names(df_plot), non_stat_cols)
  if (length(trt_cols) == 0) trt_cols <- names(df_plot)[1]
  
  # Resolve X, Group, and Facet variables
  if (is.null(x_var)) {
    x_var <- if (length(trt_cols) >= 2) trt_cols[2] else trt_cols[1]
  }
  if (is.null(group_var)) {
    group_var <- if (length(trt_cols) >= 2 && x_var != trt_cols[1]) trt_cols[1] else if (length(trt_cols) >= 2) trt_cols[2] else x_var
  }
  if (is.null(facet_var) && length(trt_cols) >= 3) {
    facet_var <- trt_cols[3]
  }
  
  mean_val <- if ("emmean" %in% names(df_plot)) df_plot$emmean else if ("Mean" %in% names(df_plot)) df_plot$Mean else if ("Median" %in% names(df_plot)) df_plot$Median else if ("Mean_Estimate" %in% names(df_plot)) df_plot$Mean_Estimate else df_plot[[2]]
  
  se_val <- if ("SE" %in% names(df_plot)) df_plot$SE else if ("MAD" %in% names(df_plot)) df_plot$MAD else 0
  
  lower_val <- if (error_bar == "ci" && "lower.CL" %in% names(df_plot)) {
    df_plot$lower.CL
  } else {
    mean_val - se_val
  }
  
  upper_val <- if (error_bar == "ci" && "upper.CL" %in% names(df_plot)) {
    df_plot$upper.CL
  } else {
    mean_val + se_val
  }
  
  group_letters <- if ("Group" %in% names(df_plot)) df_plot$Group else ""
  
  plot_data <- df_plot
  plot_data$X_Factor <- as.factor(df_plot[[x_var]])
  plot_data$Group_Factor <- as.factor(df_plot[[group_var]])
  plot_data$Mean <- mean_val
  plot_data$Lower <- lower_val
  plot_data$Upper <- upper_val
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
    p <- p + ggplot2::facet_wrap(stats::as.formula(paste0("~ ", facet_var)))
  }
  
  p <- p +
    ggplot2::scale_fill_manual(values = colors_vec) +
    ggplot2::scale_color_manual(values = colors_vec) +
    ggplot2::labs(
      title = if (!is.null(title)) title else paste0("Treatment Effects: ", paste(trt_cols, collapse = " x ")),
      x = if (!is.null(xlab)) xlab else x_var,
      y = if (!is.null(ylab)) ylab else paste0("Estimated Mean (± ", if (error_bar == "se") "SE" else "95% CI", ")"),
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
