#' Audit and Diagnose Experimental Design Structure
#'
#' Evaluates the structure of an agricultural or biological experimental dataset,
#' auditing treatment balance, blocking completeness, hierarchical split-plot structures,
#' repeated measures, missing experimental units, and response variable distribution.
#'
#' @param data A `data.frame` or `tibble` containing the experimental data.
#' @param response Character string with the column name of the response variable.
#' @param treatment Character vector specifying one or more treatment factor column names.
#' @param block Optional character string specifying the blocking factor column name (e.g., `"block"`, `"replicate"`).
#' @param main_plot Optional character string for split-plot designs specifying the whole-plot factor.
#' @param sub_plot Optional character string for split-plot designs specifying the sub-plot factor.
#' @param sub_sub_plot Optional character string for split-split-plot designs.
#' @param time Optional character string specifying the time factor column for repeated measures.
#' @param subject Optional character string specifying the experimental unit or subject ID for longitudinal/repeated data.
#' @param row Optional character string for row-column or Latin square designs.
#' @param col Optional character string for row-column or Latin square designs.
#' @param covariates Optional character vector of continuous baseline covariates.
#'
#' @return An S3 object of class `"agri_design_check"` containing:
#' \describe{
#'   \item{design_type}{Detected canonical experimental design (e.g. CRD, RCBD, Split-Plot, Repeated Measures).}
#'   \item{balance_status}{Character indicating whether the design is `"balanced"`, `"unbalanced"` (unequal replication), or `"incomplete"` (missing cells).}
#'   \item{treatment_summary}{Detailed replication table and summary statistics across treatment combinations.}
#'   \item{blocking_summary}{Audit of block sizes and orthogonality with treatments (if blocking is specified).}
#'   \item{hierarchy_summary}{Summary of whole-plot and sub-plot error levels (if split-plot is specified).}
#'   \item{repeated_summary}{Summary of time-point intervals and subject completeness (if repeated measures is specified).}
#'   \item{response_audit}{Audit of missingness, range, zeros, and suggested distributional family.}
#'   \item{covariates_summary}{Summary and correlation of continuous covariates with response.}
#'   \item{warnings}{List of potential statistical risks (e.g. low block degrees of freedom, empty cells, boundary singularity alerts).}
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
#' print(diag)
#'
#' @export
check_design <- function(data,
                         response,
                         treatment = NULL,
                         block = NULL,
                         main_plot = NULL,
                         sub_plot = NULL,
                         sub_sub_plot = NULL,
                         time = NULL,
                         subject = NULL,
                         row = NULL,
                         col = NULL,
                         covariates = NULL) {

  # --- 1. Input Validation ---
  if (missing(response)) {
    stop("Argument 'response' must be provided.", call. = FALSE)
  }
  .validate_name(response, "response", allow_null = FALSE)
  .validate_name(block, "block")
  .validate_name(main_plot, "main_plot")
  .validate_name(sub_plot, "sub_plot")
  .validate_name(sub_sub_plot, "sub_sub_plot")
  .validate_name(time, "time")
  .validate_name(subject, "subject")
  .validate_name(row, "row")
  .validate_name(col, "col")
  .validate_name_vector(covariates, "covariates")
  
  # Auto-resolve treatment vector if split-plot is used
  if (is.null(treatment)) {
    if (!is.null(main_plot) || !is.null(sub_plot)) {
      treatment <- c(main_plot, sub_plot, sub_sub_plot)
      treatment <- treatment[!sapply(treatment, is.null)]
    }
  }
  
  if (is.null(treatment) && is.null(main_plot)) {
    stop("At least one 'treatment' factor or 'main_plot'/'sub_plot' factors must be provided.", call. = FALSE)
  }

  .validate_name_vector(treatment, "treatment")
  all_factors <- unique(c(treatment, block, main_plot, sub_plot, sub_sub_plot,
                          time, subject, row, col, covariates))
  .validate_data_columns(data, response, all_factors)
  
  # --- 2. Response Variable Diagnostics ---
  y_raw <- data[[response]]
  resp_diag <- .diagnose_response(y_raw, response)
  
  warnings_list <- character(0)
  
  if (resp_diag$pct_na > 15) {
    warnings_list <- c(warnings_list, paste0("High missingness in response '", response, "' (", resp_diag$pct_na, "% NA). Check for selective attrition."))
  }
  if (resp_diag$n_observed == 0L) {
    warnings_list <- c(warnings_list, paste0("Response '", response, "' contains no observed values; model fitting is not possible until data are supplied."))
  }
  
  # --- 3. Treatment Structure and Balance Audit ---
  df_clean <- data
  for (f in treatment) {
    df_clean[[f]] <- as.factor(df_clean[[f]])
  }
  
  if (length(treatment) == 1) {
    trt_combos <- df_clean[[treatment[1]]]
    trt_levels_count <- nlevels(trt_combos)
    trt_freq <- as.data.frame(table(Treatment = trt_combos))
    names(trt_freq) <- c(treatment[1], "N_Obs")
  } else {
    trt_combos <- interaction(df_clean[treatment], sep = ":", drop = FALSE)
    trt_levels_count <- length(unique(trt_combos))
    trt_freq <- as.data.frame(table(df_clean[treatment]))
    names(trt_freq)[ncol(trt_freq)] <- "N_Obs"
  }
  
  n_reps <- trt_freq$N_Obs
  n_zero_cells <- sum(n_reps == 0)
  is_balanced <- length(unique(n_reps[n_reps > 0])) == 1 && n_zero_cells == 0
  
  if (n_zero_cells > 0) {
    balance_status <- "incomplete_cells"
    warnings_list <- c(warnings_list, paste0("Experimental design contains ", n_zero_cells, " unobserved treatment combinations (empty cells). Standard full-factorial ANOVA cannot estimate all interaction terms."))
  } else if (is_balanced) {
    balance_status <- "balanced"
  } else {
    balance_status <- "unbalanced"
    warnings_list <- c(warnings_list, "Unequal replication across treatments detected. Type III Sum of Squares or REML mixed modeling is strongly recommended instead of classic Type I ANOVA.")
  }
  
  trt_summary <- list(
    factors = treatment,
    n_factors = length(treatment),
    levels_per_factor = sapply(df_clean[treatment], nlevels),
    total_combinations = nrow(trt_freq),
    replications_table = trt_freq,
    min_rep = min(n_reps),
    max_rep = max(n_reps),
    median_rep = stats::median(n_reps),
    is_balanced = is_balanced,
    empty_cells = n_zero_cells
  )
  
  # --- 4. Blocking and Orthogonality Audit ---
  blocking_summary <- NULL
  if (!is.null(block)) {
    df_clean[[block]] <- as.factor(df_clean[[block]])
    n_blocks <- nlevels(df_clean[[block]])
    
    # Cross table Block x Treatment
    if (length(treatment) == 1) {
      tbl_block_trt <- table(Block = df_clean[[block]], Treatment = df_clean[[treatment[1]]])
    } else {
      tbl_block_trt <- table(Block = df_clean[[block]], Treatment = trt_combos)
    }
    
    has_all_trts_per_block <- all(tbl_block_trt > 0)
    equal_cell_size <- length(unique(as.vector(tbl_block_trt))) == 1
    
    is_complete_block <- has_all_trts_per_block && equal_cell_size
    
    if (n_blocks < 3) {
      warnings_list <- c(warnings_list, paste0("Only ", n_blocks, " blocks detected. Random effect variance for blocks cannot be reliably estimated with < 5 levels (risk of boundary singularity). Treat Block as FIXED effect."))
    } else if (n_blocks < 5) {
      warnings_list <- c(warnings_list, paste0("Block factor has ", n_blocks, " levels. In lme4::lmer, random effect variance may collapse to 0. Consider REML with Kenward-Roger df or fixed blocks."))
    }
    
    if (!has_all_trts_per_block) {
      warnings_list <- c(warnings_list, "Incomplete block design detected (not all treatments appear in every block). Standard RCBD assumptions do not hold; use mixed model with (1|Block).")
    }
    
    blocking_summary <- list(
      block_name = block,
      n_blocks = n_blocks,
      is_complete = is_complete_block,
      table_block_trt = tbl_block_trt
    )
  }
  
  # --- 5. Hierarchy and Split-Plot Structure Audit ---
  hierarchy_summary <- NULL
  is_split_plot <- FALSE
  is_split_split_plot <- FALSE
  
  if (!is.null(main_plot) && !is.null(sub_plot)) {
    is_split_plot <- TRUE
    df_clean[[main_plot]] <- as.factor(df_clean[[main_plot]])
    df_clean[[sub_plot]] <- as.factor(df_clean[[sub_plot]])
    
    a_levels <- nlevels(df_clean[[main_plot]])
    b_levels <- nlevels(df_clean[[sub_plot]])
    b_blocks <- if (!is.null(block)) nlevels(df_clean[[block]]) else 1
    
    block_values <- if (!is.null(block)) df_clean[[block]] else factor(rep("block_1", nrow(df_clean)))
    whole_plots <- interaction(block_values, df_clean[[main_plot]], drop = TRUE)
    n_whole_plots <- length(unique(whole_plots))
    
    df_error_a <- if (b_blocks > 1) (b_blocks - 1) * (a_levels - 1) else NA_integer_
    df_error_b <- if (b_blocks > 1) a_levels * (b_blocks - 1) * (b_levels - 1) else NA_integer_
    
    if (!is.null(sub_sub_plot)) {
      is_split_split_plot <- TRUE
      df_clean[[sub_sub_plot]] <- as.factor(df_clean[[sub_sub_plot]])
      c_levels <- nlevels(df_clean[[sub_sub_plot]])
    }
    
    hierarchy_summary <- list(
      main_plot = main_plot,
      main_plot_levels = a_levels,
      sub_plot = sub_plot,
      sub_plot_levels = b_levels,
      sub_sub_plot = sub_sub_plot,
      n_whole_plots = n_whole_plots,
      df_error_a = df_error_a,
      df_error_b = df_error_b
    )
    
    if (!is.na(df_error_a) && df_error_a < 6) {
      warnings_list <- c(warnings_list, paste0("Whole-plot error degrees of freedom is very low (df = ", df_error_a, "). Statistical power for testing main-plot factor '", main_plot, "' will be severely limited."))
    }
  }
  
  # --- 6. Repeated Measures / Longitudinal Audit ---
  repeated_summary <- NULL
  is_repeated <- FALSE
  if (!is.null(time) && !is.null(subject)) {
    is_repeated <- TRUE
    df_clean[[time]] <- as.factor(df_clean[[time]])
    df_clean[[subject]] <- as.factor(df_clean[[subject]])
    
    n_times <- nlevels(df_clean[[time]])
    n_subjects <- nlevels(df_clean[[subject]])
    
    tbl_subj_time <- table(Subject = df_clean[[subject]], Time = df_clean[[time]])
    missing_timepoints <- sum(tbl_subj_time == 0)
    
    repeated_summary <- list(
      time_var = time,
      n_timepoints = n_times,
      subject_var = subject,
      n_subjects = n_subjects,
      missing_timepoints = missing_timepoints,
      is_regular = missing_timepoints == 0
    )
    
    if (missing_timepoints > 0) {
      warnings_list <- c(warnings_list, paste0("Repeated measures design has ", missing_timepoints, " missing subject-time cells. Repeated measures ANOVA will fail or discard incomplete subjects; use LMM with (1|Subject) or corAR1 in nlme/glmmTMB."))
    }
  }
  
  # --- 7. Latin Square / Row-Column Audit ---
  row_col_summary <- NULL
  is_latin_square <- FALSE
  is_row_col <- FALSE
  if (!is.null(row) && !is.null(col)) {
    df_clean[[row]] <- as.factor(df_clean[[row]])
    df_clean[[col]] <- as.factor(df_clean[[col]])
    n_r <- nlevels(df_clean[[row]])
    n_c <- nlevels(df_clean[[col]])
    n_t <- trt_summary$total_combinations
    
    if (n_r == n_c && n_r == n_t) {
      is_latin_square <- TRUE
    } else {
      is_row_col <- TRUE
    }
    
    row_col_summary <- list(
      row_var = row,
      n_rows = n_r,
      col_var = col,
      n_cols = n_c,
      is_latin_square = is_latin_square
    )
  }
  
  # --- 8. Covariates Audit ---
  covariates_summary <- NULL
  if (!is.null(covariates) && length(covariates) > 0) {
    cov_list <- list()
    for (cov_name in covariates) {
      cov_val <- data[[cov_name]]
      is_num <- is.numeric(cov_val)
      cor_y <- if (is_num && resp_diag$is_numeric) stats::cor(cov_val, y_raw, use = "pairwise.complete.obs") else NA_real_
      cov_list[[cov_name]] <- list(
        name = cov_name,
        is_numeric = is_num,
        n_na = sum(is.na(cov_val)),
        correlation_with_response = round(cor_y, 3)
      )
    }
    covariates_summary <- cov_list
  }
  
  # --- 9. Experimental Design Classification ---
  detected_design <- if (is_repeated) {
    if (is_split_plot) "Repeated-Measures Split-Plot Design"
    else if (!is.null(block)) "Repeated-Measures Randomized Complete Block Design (RM-RCBD)"
    else "Repeated-Measures Completely Randomized Design (RM-CRD)"
  } else if (is_split_split_plot) {
    "Split-Split-Plot Design (Parcelas Sub-Subdivididas)"
  } else if (is_split_plot) {
    "Split-Plot Design (Parcelas Divididas)"
  } else if (is_latin_square) {
    "Latin Square Design (Cuadro Latino)"
  } else if (is_row_col) {
    "Row-Column Design (Diseno Fila-Columna)"
  } else if (!is.null(block)) {
    if (blocking_summary$is_complete) {
      "Randomized Complete Block Design (RCBD / DBCA)"
    } else {
      "Incomplete Block Design (IBD / DBIA)"
    }
  } else {
    "Completely Randomized Design (CRD / DCA)"
  }
  
  structure(
    list(
      data_name = deparse(substitute(data)),
      response_name = response,
      design_type = detected_design,
      balance_status = balance_status,
      treatment_summary = trt_summary,
      blocking_summary = blocking_summary,
      hierarchy_summary = hierarchy_summary,
      repeated_summary = repeated_summary,
      row_col_summary = row_col_summary,
      response_audit = resp_diag,
      covariates_summary = covariates_summary,
      warnings = warnings_list,
      input_specs = list(
        treatment = treatment,
        block = block,
        main_plot = main_plot,
        sub_plot = sub_plot,
        sub_sub_plot = sub_sub_plot,
        time = time,
        subject = subject,
        row = row,
        col = col,
        covariates = covariates
      )
    ),
    class = c("agri_design_check", "list")
  )
}
