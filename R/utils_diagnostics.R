# Internal utilities for experimental design diagnostics and formatting

#' Format Console Header
#' @keywords internal
#' @noRd
.header_box <- function(title, width = 70) {
  bar <- paste0(rep("=", width), collapse = "")
  paste0("\n", bar, "\n  ", title, "\n", bar, "\n")
}

#' Format Section Subheader
#' @keywords internal
#' @noRd
.section_box <- function(title, width = 70) {
  bar <- paste0(rep("-", width), collapse = "")
  paste0("\n", title, "\n", bar, "\n")
}

#' Validate response variable characteristics
#' @keywords internal
#' @noRd
.diagnose_response <- function(y, var_name = "") {
  n_total <- length(y)
  n_na <- sum(is.na(y))
  pct_na <- round(100 * n_na / n_total, 2)
  y_clean <- y[!is.na(y)]
  
  is_num <- is.numeric(y_clean)
  is_integer_like <- is_num && all(y_clean == floor(y_clean)) && all(y_clean >= 0)
  has_negatives <- is_num && any(y_clean < 0)
  has_zeros <- is_num && any(y_clean == 0)
  pct_zeros <- if (is_num) round(100 * sum(y_clean == 0) / length(y_clean), 2) else 0
  
  is_binary <- is_num && all(y_clean %in% c(0, 1))
  is_proportion <- is_num && all(y_clean >= 0 & y_clean <= 1) && !is_binary && any(y_clean != floor(y_clean))
  
  is_rate_name <- grepl("pct|percent|porcent|tasa|rate|prop|severidad|incidencia", tolower(var_name))
  is_percentage <- is_num && all(y_clean >= 0 & y_clean <= 100) && is_rate_name && any(y_clean != floor(y_clean))
  
  skewness_est <- if (is_num && length(y_clean) > 2) {
    m3 <- mean((y_clean - mean(y_clean))^3)
    s3 <- (sd(y_clean))^3
    m3 / s3
  } else {
    NA_real_
  }
  
  suggested_family <- if (is_binary) {
    "binomial (binary logistic)"
  } else if (is_proportion) {
    "beta or binomial (proportions in [0, 1])"
  } else if (is_percentage) {
    "beta (after dividing by 100) or gaussian"
  } else if (is_integer_like && max(y_clean) > 1) {
    if (pct_zeros > 25) "zero-inflated poisson / negative binomial" else "poisson or negative binomial"
  } else if (has_negatives) {
    "gaussian (normal linear model)"
  } else if (is_num && !has_negatives && !is.na(skewness_est) && abs(skewness_est) > 1.3) {
    "gamma (log link) or gaussian with log/Box-Cox transformation"
  } else {
    "gaussian (standard normal linear model)"
  }
  
  list(
    n_total = n_total,
    n_na = n_na,
    pct_na = pct_na,
    is_numeric = is_num,
    is_integer_like = is_integer_like,
    has_negatives = has_negatives,
    has_zeros = has_zeros,
    pct_zeros = pct_zeros,
    is_proportion = is_proportion,
    is_percentage = is_percentage,
    is_binary = is_binary,
    skewness = skewness_est,
    suggested_family = suggested_family
  )
}
