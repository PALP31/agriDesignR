#' Generate Randomized Experimental Layouts and Greenhouse/Field Planting Maps
#'
#' Generates fully randomized field or greenhouse layouts for single-factor, 2-way, and 3-way
#' factorials across CRD (DCA), RCBD (DBCA), Split-Plot, and Split-Split-Plot designs,
#' providing unique plot IDs, randomized spatial coordinates (Row, Col, Table/Block),
#' exportable data-collection CSV sheets, and publication-grade 2D bench croquis.
#'
#' @param design Design type: `"RCBD"` (DBCA / Bloques Completos al Azar),
#'   `"CRD"` (DCA / Completamente al Azar),
#'   `"Split-Plot"` (Parcelas Divididas, 2 factors with physical restriction), or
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
#' # Generate greenhouse DBCA layout for 5 genotyes across 4 tables/blocks
#' lay_rcbd <- generate_layout(
#'   design = "RCBD",
#'   treatments = list(genotype = paste0("G", 1:5)),
#'   replications = 4,
#'   seed = 42
#' )
#' print(lay_rcbd)
#' # plot(lay_rcbd)
#'
#' @export
generate_layout <- function(design = c("RCBD", "CRD", "Split-Plot", "Split-Split-Plot"),
                            treatments = list(),
                            replications = 4,
                            seed = NULL,
                            output_csv = NULL) {
  
  design <- match.arg(design)

  if (length(treatments) == 0) {
    stop("Provide at least one treatment factor with levels in 'treatments' list.", call. = FALSE)
  }

  .validate_name_vector(names(treatments), "treatments", allow_null = FALSE)
  if (any(vapply(treatments, function(x) is.null(x) || length(x) == 0L, logical(1)))) {
    stop("Each treatment factor must contain at least one level.", call. = FALSE)
  }
  if (any(vapply(treatments, function(x) anyNA(x) || anyDuplicated(as.character(x)), logical(1)))) {
    stop("Treatment levels must be non-missing and unique within each factor.", call. = FALSE)
  }
  replications_int <- suppressWarnings(as.integer(replications))
  if (length(replications) != 1L || !is.numeric(replications) ||
      !is.finite(replications) || is.na(replications_int) || replications < 1 || replications != replications_int) {
    stop("'replications' must be one positive integer.", call. = FALSE)
  }
  replications <- replications_int

  if (!is.null(seed)) {
    seed_int <- suppressWarnings(as.integer(seed))
    if (length(seed) != 1L || !is.numeric(seed) || !is.finite(seed) ||
        is.na(seed_int) || seed != seed_int) {
      stop("'seed' must be one finite integer.", call. = FALSE)
    }
    had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    old_seed <- if (had_seed) get(".Random.seed", envir = .GlobalEnv) else NULL
    on.exit({
      if (had_seed) {
        assign(".Random.seed", old_seed, envir = .GlobalEnv)
      } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
        rm(".Random.seed", envir = .GlobalEnv)
      }
    }, add = TRUE)
    set.seed(seed_int)
  }

  if (!is.null(output_csv) && (length(output_csv) != 1L || !is.character(output_csv) ||
                               is.na(output_csv) || !nzchar(output_csv))) {
    stop("'output_csv' must be one non-empty character path or NULL.", call. = FALSE)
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
      block_name <- paste0("Mesa_", b, " (Bloque ", b, ")")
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
      block_name <- paste0("Mesa_", b, " (Bloque ", b, ")")
      rand_main <- sample(main_lvls)
      pos_counter <- 1
      
      for (w in 1:length(rand_main)) {
        main_val <- rand_main[w]
        whole_plot_label <- paste0("WP", w, ": ", main_val)
        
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
        sub_df$Position_in_Block <- pos_counter:(pos_counter + n_sub - 1)
        pos_counter <- pos_counter + n_sub
        sub_df$Plot_ID <- paste0("P_", sprintf("%03d", plot_counter:(plot_counter + n_sub - 1)))
        plot_counter <- plot_counter + n_sub
        
        block_dfs[[length(block_dfs) + 1]] <- sub_df
      }
    }
    
    df_res <- do.call(rbind, block_dfs)
    df_res$response_value <- NA_real_
    final_cols <- c("Plot_ID", "Block", "Whole_Plot", "Position_in_Block", main_name, sub_name, "Sub_Plot_Pos", "response_value")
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
      block_name <- paste0("Mesa_", b, " (Bloque ", b, ")")
      rand_main <- sample(main_lvls)
      pos_counter <- 1
      
      for (w in 1:length(rand_main)) {
        main_val <- rand_main[w]
        whole_plot_label <- paste0("WP", w, ": ", main_val)
        rand_sub <- sample(sub_lvls)
        
        for (s in 1:length(rand_sub)) {
          sub_val <- rand_sub[s]
          sub_plot_label <- paste0(whole_plot_label, " > SP", s, ": ", sub_val)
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
          ss_df$Position_in_Block <- pos_counter:(pos_counter + n_ss - 1)
          pos_counter <- pos_counter + n_ss
          ss_df$Plot_ID <- paste0("P_", sprintf("%03d", plot_counter:(plot_counter + n_ss - 1)))
          plot_counter <- plot_counter + n_ss
          
          block_dfs[[length(block_dfs) + 1]] <- ss_df
        }
      }
    }
    
    df_res <- do.call(rbind, block_dfs)
    df_res$response_value <- NA_real_
    final_cols <- c("Plot_ID", "Block", "Whole_Plot", "Sub_Plot", "Position_in_Block", main_name, sub_name, subsub_name, "Sub_Sub_Plot_Pos", "response_value")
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
  cat(paste0("  Replications   : ", x$replications, " blocks / benches / reps\n"))
  cat(paste0("  Total Units    : ", nrow(x$layout_table), " experimental plots / pots\n"))
  if (!is.null(x$seed)) cat(paste0("  Random Seed    : ", x$seed, "\n"))
  cat("\n")
  
  cat(.section_box("First 15 Randomized Planting Units (Preview)"))
  print(utils::head(x$layout_table, 15), row.names = FALSE)
  if (nrow(x$layout_table) > 15) {
    cat(paste0("  ... [Total: ", nrow(x$layout_table), " pots/plots. Access full data with '$layout_table']\n"))
  }
  
  cat(paste0("\n", paste0(rep("=", 70), collapse = ""), "\n"))
  cat("  Tip: Print or export to CSV. Fill 'response_value' during harvest, then run 'fit_experiment()'.\n\n")
  invisible(x)
}

#' Plot Method for agri_layout (2D Spatial Greenhouse Bench & Field Croquis)
#' @param x An object of class `"agri_layout"`.
#' @param ... Additional arguments.
#' @export
plot.agri_layout <- function(x, ...) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required to plot experimental layouts.", call. = FALSE)
  }
  
  df <- x$layout_table
  trt_names <- names(x$treatments)
  
  # Distinguish layout type
  if (x$design %in% c("RCBD", "Split-Plot", "Split-Split-Plot")) {
    
    # Format comprehensive, human-readable labels for each experimental unit
    unit_labels <- character(nrow(df))
    for (i in 1:nrow(df)) {
      pid <- df$Plot_ID[i]
      if (length(trt_names) == 1) {
        unit_labels[i] <- paste0(pid, "\n", df[[trt_names[1]]][i])
      } else if (length(trt_names) == 2) {
        unit_labels[i] <- paste0(pid, "\n", df[[trt_names[1]]][i], "\n", df[[trt_names[2]]][i])
      } else {
        unit_labels[i] <- paste0(pid, "\n", df[[trt_names[1]]][i], ":", df[[trt_names[2]]][i], "\n", df[[trt_names[3]]][i])
      }
    }
    df$Unit_Label <- unit_labels
    
    fill_col_name <- trt_names[1]
    df$Fill_Factor <- as.factor(df[[fill_col_name]])
    
    # Build clean discrete X-axis labels
    df$Pos_Factor <- factor(
      paste0("Pos ", sprintf("%02d", df$Position_in_Block)),
      levels = paste0("Pos ", sprintf("%02d", sort(unique(df$Position_in_Block))))
    )
    
    # Reverse Block factor so Mesa 1 is at the top
    unique_blocks <- unique(df$Block)
    df$Block_Factor <- factor(df$Block, levels = rev(unique_blocks))
    
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$Pos_Factor, y = .data$Block_Factor, fill = .data$Fill_Factor)) +
      ggplot2::geom_tile(color = "white", linewidth = 1.8, width = 0.92, height = 0.82) +
      ggplot2::geom_text(
        ggplot2::aes(label = .data$Unit_Label),
        size = if (length(trt_names) >= 2) 2.9 else 3.4,
        fontface = "bold",
        lineheight = 0.88,
        color = "#111827"
      ) +
      ggplot2::scale_fill_brewer(palette = "Set3") +
      ggplot2::labs(
        title = paste0("Croquis Espacial 2D del Ensayo en Invernadero / Campo (", x$design, ")"),
        subtitle = paste0("Cada fila representa una Mesa / Bloque independiente; cada casilla es una Maceta / Unidad Experimental (Plot ID + Tratamiento)"),
        x = "Posicion de la Maceta en la Mesa (Columna)",
        y = "Mesa de Invernadero / Bloque",
        fill = fill_col_name
      ) +
      ggplot2::theme_minimal(base_size = 13) +
      ggplot2::theme(
        panel.grid = ggplot2::element_blank(),
        plot.title = ggplot2::element_text(face = "bold", size = 14, hjust = 0.5),
        plot.subtitle = ggplot2::element_text(size = 10, color = "#4b5563", hjust = 0.5, margin = ggplot2::margin(b = 12)),
        axis.title = ggplot2::element_text(face = "bold", size = 11),
        axis.text.x = ggplot2::element_text(angle = if (length(unique(df$Position_in_Block)) > 8) 45 else 0, hjust = if (length(unique(df$Position_in_Block)) > 8) 1 else 0.5, face = "bold"),
        axis.text.y = ggplot2::element_text(face = "bold", size = 11),
        legend.position = "top",
        legend.title = ggplot2::element_text(face = "bold")
      )
    
    return(p)
    
  } else {
    # CRD (DCA) - Completely Randomized Grid
    df$Unit_Idx <- 1:nrow(df)
    n_cols <- min(8, ceiling(sqrt(nrow(df))))
    df$Col_Grid <- paste0("Col ", ((df$Unit_Idx - 1) %% n_cols) + 1)
    df$Row_Grid <- paste0("Fila ", ((df$Unit_Idx - 1) %/% n_cols) + 1)
    
    unit_labels <- paste0(df$Plot_ID, "\n", df[[trt_names[1]]])
    df$Unit_Label <- unit_labels
    df$Fill_Factor <- as.factor(df[[trt_names[1]]])
    
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$Col_Grid, y = .data$Row_Grid, fill = .data$Fill_Factor)) +
      ggplot2::geom_tile(color = "white", linewidth = 1.8, width = 0.92, height = 0.85) +
      ggplot2::geom_text(ggplot2::aes(label = .data$Unit_Label), size = 3.2, fontface = "bold", color = "#111827") +
      ggplot2::scale_fill_brewer(palette = "Set3") +
      ggplot2::labs(
        title = "Croquis Espacial 2D: Diseno Completamente al Azar (DCA / CRD)",
        subtitle = "Camara de cultivo / Espacio homogeneo sin bloques; distribucion 100% aleatoria de macetas / unidades",
        x = "Columna en Camara",
        y = "Fila en Camara",
        fill = trt_names[1]
      ) +
      ggplot2::theme_minimal(base_size = 13) +
      ggplot2::theme(
        panel.grid = ggplot2::element_blank(),
        plot.title = ggplot2::element_text(face = "bold", size = 14, hjust = 0.5),
        plot.subtitle = ggplot2::element_text(size = 10, color = "#4b5563", hjust = 0.5),
        legend.position = "top"
      )
    
    return(p)
  }
}
