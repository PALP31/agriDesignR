#' Generate Randomized Experimental Layouts and Greenhouse/Field Planting Maps
#'
#' Generates fully randomized field or greenhouse layouts for single-factor, 2-way, and 3-way
#' factorials across CRD, RCBD, Split-Plot, and Split-Split-Plot designs,
#' providing unique plot IDs, randomized spatial coordinates (Row, Col, Table/Block),
#' exportable data-collection CSV sheets, and visual 2D bench croquis.
#'
#' @param design Design type: `"RCBD"` (Randomized Complete Block Design),
#'   `"CRD"` (Completely Randomized Design),
#'   `"Split-Plot"` (Parcelas Divididas, 2 factors), or
#'   `"Split-Split-Plot"` (Parcelas Sub-Subdivididas, 3 factors).
#' @param treatments Named list of treatment factor names and their levels.
#'   For Split-Plot: list with main-plot first, then sub-plot.
#'   For Split-Split-Plot: list with main-plot first, sub-plot second, sub-sub-plot third.
#' @param replications Number of blocks (for RCBD/Split-Plot) or replicates (for CRD).
#' @param seed Optional integer seed for reproducible random allocation.
#' @param output_csv Optional file path to export the ready-to-fill phenotyping template (e.g., `"planting_plan.csv"`).
#'
#' @return An S3 object of class `"agri_layout"` containing:
#' \describe{
#'   \item{layout_table}{Data frame with plot IDs, block, spatial coordinates, treatment assignments, and an empty response column.}
#'   \item{design}{Experimental design type.}
#'   \item{treatments}{Treatment factors list.}
#'   \item{replications}{Number of blocks or replicates.}
#'   \item{seed}{Random seed used.}
#' }
#'
#' @examples
#' # Generate greenhouse 3-way factorial layout (Temp x Irrigation x Genotype)
#' lay_3way <- generate_layout(
#'   design = "RCBD",
#'   treatments = list(
#'     temp = c("22C", "36C"),
#'     irrigation = c("WW", "Drought"),
#'     genotype = paste0("G", 1:4)
#'   ),
#'   replications = 3,
#'   seed = 42
#' )
#' print(lay_3way)
#'
#' @export
generate_layout <- function(design = c("RCBD", "CRD", "Split-Plot", "Split-Split-Plot"),
                            treatments = list(),
                            replications = 4,
                            seed = NULL,
                            output_csv = NULL) {
  
  design <- match.arg(design)
  
  if (!is.null(seed)) {
    set.seed(seed)
  }
  
  if (length(treatments) == 0) {
    stop("Provide at least one treatment factor with levels in 'treatments' list.", call. = FALSE)
  }
  
  df_res <- NULL
  trt_names <- names(treatments)
  
  # --- 1. Layout Generation by Design ---
  if (design == "CRD") {
    grid_trt <- expand.grid(treatments, stringsAsFactors = FALSE)
    n_combos <- nrow(grid_trt)
    total_units <- n_combos * replications
    
    all_units <- do.call(rbind, replicate(replications, grid_trt, simplify = FALSE))
    rand_order <- sample(nrow(all_units))
    all_units <- all_units[rand_order, , drop = FALSE]
    
    all_units$Plot_ID <- paste0("P_", sprintf("%03d", 1:total_units))
    all_units$Rep <- rep(1:replications, length.out = total_units)[order(rand_order)]
    all_units$response_value <- NA_real_
    
    final_cols <- c("Plot_ID", "Rep", trt_names, "response_value")
    df_res <- all_units[, final_cols]
    
  } else if (design == "RCBD") {
    grid_trt <- expand.grid(treatments, stringsAsFactors = FALSE)
    
    block_dfs <- list()
    plot_counter <- 1
    
    for (b in 1:replications) {
      block_name <- paste0("Block_", b)
      rand_idx <- sample(nrow(grid_trt))
      b_df <- grid_trt[rand_idx, , drop = FALSE]
      b_df$Block <- block_name
      b_df$Position_in_Block <- 1:nrow(b_df)
      b_df$Plot_ID <- paste0("P_", sprintf("%03d", plot_counter:(plot_counter + nrow(b_df) - 1)))
      plot_counter <- plot_counter + nrow(b_df)
      block_dfs[[b]] <- b_df
    }
    
    df_res <- do.call(rbind, block_dfs)
    df_res$response_value <- NA_real_
    final_cols <- c("Plot_ID", "Block", "Position_in_Block", trt_names, "response_value")
    df_res <- df_res[, final_cols]
    
  } else if (design == "Split-Plot") {
    if (length(treatments) < 2) {
      stop("Split-Plot design requires at least 2 factors (whole-plot and sub-plot).", call. = FALSE)
    }
    main_name <- trt_names[1]
    sub_name <- trt_names[2]
    main_lvls <- treatments[[1]]
    sub_lvls <- treatments[[2]]
    
    block_dfs <- list()
    plot_counter <- 1
    
    for (b in 1:replications) {
      block_name <- paste0("Block_", b)
      rand_main <- sample(main_lvls)
      
      for (w in 1:length(rand_main)) {
        main_val <- rand_main[w]
        whole_plot_label <- paste0(block_name, "_WP", w)
        
        rand_sub <- sample(sub_lvls)
        n_sub <- length(rand_sub)
        
        sub_df <- data.frame(
          Block = rep(block_name, n_sub),
          Whole_Plot = rep(whole_plot_label, n_sub),
          stringsAsFactors = FALSE
        )
        sub_df[[main_name]] <- rep(main_val, n_sub)
        sub_df[[sub_name]] <- rand_sub
        sub_df$Sub_Plot_Pos <- 1:n_sub
        sub_df$Plot_ID <- paste0("P_", sprintf("%03d", plot_counter:(plot_counter + n_sub - 1)))
        plot_counter <- plot_counter + n_sub
        
        block_dfs[[length(block_dfs) + 1]] <- sub_df
      }
    }
    
    df_res <- do.call(rbind, block_dfs)
    df_res$response_value <- NA_real_
    final_cols <- c("Plot_ID", "Block", "Whole_Plot", main_name, sub_name, "Sub_Plot_Pos", "response_value")
    df_res <- df_res[, final_cols]
    
  } else if (design == "Split-Split-Plot") {
    if (length(treatments) < 3) {
      stop("Split-Split-Plot design requires 3 factors (main-plot, sub-plot, sub-sub-plot).", call. = FALSE)
    }
    main_name <- trt_names[1]
    sub_name <- trt_names[2]
    subsub_name <- trt_names[3]
    
    main_lvls <- treatments[[1]]
    sub_lvls <- treatments[[2]]
    subsub_lvls <- treatments[[3]]
    
    block_dfs <- list()
    plot_counter <- 1
    
    for (b in 1:replications) {
      block_name <- paste0("Block_", b)
      rand_main <- sample(main_lvls)
      
      for (w in 1:length(rand_main)) {
        main_val <- rand_main[w]
        whole_plot_label <- paste0(block_name, "_WP", w)
        rand_sub <- sample(sub_lvls)
        
        for (s in 1:length(rand_sub)) {
          sub_val <- rand_sub[s]
          sub_plot_label <- paste0(whole_plot_label, "_SP", s)
          rand_subsub <- sample(subsub_lvls)
          n_ss <- length(rand_subsub)
          
          ss_df <- data.frame(
            Block = rep(block_name, n_ss),
            Whole_Plot = rep(whole_plot_label, n_ss),
            Sub_Plot = rep(sub_plot_label, n_ss),
            stringsAsFactors = FALSE
          )
          ss_df[[main_name]] <- rep(main_val, n_ss)
          ss_df[[sub_name]] <- rep(sub_val, n_ss)
          ss_df[[subsub_name]] <- rand_subsub
          ss_df$Sub_Sub_Plot_Pos <- 1:n_ss
          ss_df$Plot_ID <- paste0("P_", sprintf("%03d", plot_counter:(plot_counter + n_ss - 1)))
          plot_counter <- plot_counter + n_ss
          
          block_dfs[[length(block_dfs) + 1]] <- ss_df
        }
      }
    }
    
    df_res <- do.call(rbind, block_dfs)
    df_res$response_value <- NA_real_
    final_cols <- c("Plot_ID", "Block", "Whole_Plot", "Sub_Plot", main_name, sub_name, subsub_name, "Sub_Sub_Plot_Pos", "response_value")
    df_res <- df_res[, final_cols]
  }
  
  if (!is.null(output_csv)) {
    utils::write.csv(df_res, file = output_csv, row.names = FALSE)
    message(paste0("Planting template CSV successfully exported to: ", output_csv))
  }
  
  structure(
    list(
      layout_table = df_res,
      design = design,
      treatments = treatments,
      replications = replications,
      seed = seed,
      output_csv = output_csv
    ),
    class = c("agri_layout", "list")
  )
}

#' Print Method for agri_layout
#' @param x An object of class `"agri_layout"`.
#' @param ... Additional arguments.
#' @export
print.agri_layout <- function(x, ...) {
  cat(.header_box(paste0("agriDesignR: Randomized Experimental Layout (", x$design, ")")))
  
  cat(paste0("  Design Type    : ", x$design, "\n"))
  cat(paste0("  Factor Count   : ", length(x$treatments), "-Way Factorial (", paste(names(x$treatments), collapse = " x "), ")\n"))
  cat(paste0("  Replications   : ", x$replications, " blocks / reps\n"))
  cat(paste0("  Total Units    : ", nrow(x$layout_table), " experimental plots / pots\n"))
  if (!is.null(x$seed)) cat(paste0("  Random Seed    : ", x$seed, "\n"))
  cat("\n")
  
  cat(.section_box("First 15 Randomized Planting Units (Preview)"))
  print(head(x$layout_table, 15), row.names = FALSE)
  if (nrow(x$layout_table) > 15) {
    cat(paste0("  ... [Total: ", nrow(x$layout_table), " plots. Use '$layout_table' to access full data]\n"))
  }
  
  cat(paste0("\n", paste0(rep("=", 70), collapse = ""), "\n"))
  cat("  Tip: Print or export to CSV. Fill 'response_value' during harvest, then run 'fit_experiment()'.\n\n")
  invisible(x)
}

#' Plot Method for agri_layout (2D Spatial Greenhouse / Field Map)
#' @param x An object of class `"agri_layout"`.
#' @param ... Additional arguments.
#' @export
plot.agri_layout <- function(x, ...) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required to plot experimental layouts.", call. = FALSE)
  }
  
  df <- x$layout_table
  trt_names <- names(x$treatments)
  fill_var <- trt_names[1]
  
  if (x$design == "RCBD") {
    # If 2 or 3 factors, build label
    label_expr <- if (length(trt_names) == 1) {
      paste0(df$Plot_ID, "\n", df[[trt_names[1]]])
    } else if (length(trt_names) == 2) {
      paste0(df$Plot_ID, "\n", df[[trt_names[1]]], "\n", df[[trt_names[2]]])
    } else {
      paste0(df$Plot_ID, "\n", df[[trt_names[1]]], ":", df[[trt_names[2]]], "\n", df[[trt_names[3]]])
    }
    
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$Position_in_Block, y = .data$Block, fill = as.factor(.data[[fill_var]]))) +
      ggplot2::geom_tile(color = "white", linewidth = 1.2, width = 0.9, height = 0.85) +
      ggplot2::geom_text(ggplot2::aes(label = label_expr), size = 2.8, fontface = "bold", color = "#1a1a1a") +
      ggplot2::labs(
        title = paste0("Randomized Greenhouse / Field Layout (", x$design, ", ", length(trt_names), "-Way Factorial)"),
        subtitle = "Each row represents a Block / Table; columns represent randomized pot positions",
        x = "Position within Block / Table",
        y = "Block / Bench ID",
        fill = fill_var
      ) +
      ggplot2::scale_fill_brewer(palette = "Set3") +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(
        panel.grid = ggplot2::element_blank(),
        plot.title = ggplot2::element_text(face = "bold", hjust = 0.5),
        plot.subtitle = ggplot2::element_text(hjust = 0.5, size = 10, color = "gray30")
      )
    return(p)
  } else {
    df$Unit_Idx <- 1:nrow(df)
    cols_n <- min(10, nrow(df))
    df$Grid_Col <- (df$Unit_Idx - 1) %% cols_n + 1
    df$Grid_Row <- (df$Unit_Idx - 1) %/% cols_n + 1
    
    label_expr <- if (length(trt_names) == 1) {
      paste0(df$Plot_ID, "\n", df[[trt_names[1]]])
    } else {
      paste0(df$Plot_ID, "\n", df[[trt_names[1]]], ":", df[[trt_names[2]]])
    }
    
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$Grid_Col, y = as.factor(.data$Grid_Row), fill = as.factor(.data[[fill_var]]))) +
      ggplot2::geom_tile(color = "white", linewidth = 1.2, width = 0.9, height = 0.8) +
      ggplot2::geom_text(ggplot2::aes(label = label_expr), size = 2.8, fontface = "bold") +
      ggplot2::labs(
        title = paste0("Randomized Layout Map (", x$design, ")"),
        x = "Grid Column",
        y = "Grid Row / Bench",
        fill = fill_var
      ) +
      ggplot2::scale_fill_brewer(palette = "Set3") +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(panel.grid = ggplot2::element_blank())
    return(p)
  }
}
