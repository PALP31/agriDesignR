# Internal input validation helpers shared by public modeling functions.

.validate_name <- function(value, argument, allow_null = TRUE) {
  if (is.null(value) && allow_null) {
    return(invisible(NULL))
  }
  if (!is.character(value) || length(value) != 1L || is.na(value) || !nzchar(value) ||
      grepl("`", value, fixed = TRUE)) {
    stop("'", argument, "' must be one non-empty character string without backticks.", call. = FALSE)
  }
  invisible(value)
}

.validate_name_vector <- function(value, argument, allow_null = TRUE) {
  if (is.null(value) && allow_null) {
    return(invisible(NULL))
  }
  if (!is.character(value) || length(value) == 0L || anyNA(value) ||
      any(!nzchar(value)) || anyDuplicated(value) || any(grepl("`", value, fixed = TRUE))) {
    stop("'", argument, "' must contain unique, non-empty character names without backticks.", call. = FALSE)
  }
  invisible(value)
}

# Resolve declared treatment roles; formula terms cannot distinguish
# covariates, blocks, time, or subjects reliably.
.resolve_treatment_factors <- function(specs) {
  if (is.null(specs)) return(character())

  treatment <- unique(c(
    specs$treatment,
    specs$main_plot,
    specs$sub_plot,
    specs$sub_sub_plot
  ))
  treatment <- treatment[!is.na(treatment) & nzchar(treatment)]

  excluded <- unique(c(
    specs$covariates,
    specs$block,
    specs$time,
    specs$subject,
    specs$row,
    specs$col
  ))
  as.character(setdiff(treatment, excluded))
}

.validate_data_columns <- function(data, response, fields = character()) {
  if (!is.data.frame(data)) {
    stop("Argument 'data' must be a data.frame or tibble.", call. = FALSE)
  }
  if (length(response) != 1L || !is.character(response) || is.na(response) ||
      !nzchar(response) || !response %in% names(data)) {
    stop("Response variable '", paste(response, collapse = ", "), "' not found in 'data'.", call. = FALSE)
  }
  fields <- unique(fields[!is.na(fields) & nzchar(fields)])
  missing_cols <- setdiff(fields, names(data))
  if (length(missing_cols) > 0L) {
    stop("Columns not found in 'data': ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  if (nrow(data) == 0L) {
    stop("'data' must contain at least one observation.", call. = FALSE)
  }
  invisible(data)
}

.validate_probability <- function(value, argument) {
  if (length(value) != 1L || !is.numeric(value) || !is.finite(value) ||
      value <= 0 || value >= 1) {
    stop("'", argument, "' must be one finite number strictly between 0 and 1.", call. = FALSE)
  }
  invisible(value)
}

.quote_formula_name <- function(value) {
  value <- as.character(value)
  needs_quotes <- !grepl("^[.A-Za-z][.A-Za-z0-9_]*$", value) |
    value %in% c("if", "else", "repeat", "while", "function", "for", "in", "next", "break", "TRUE", "FALSE", "NULL", "Inf", "NaN", "NA")
  quoted <- value
  quoted[needs_quotes] <- paste0("`", gsub("`", "``", value[needs_quotes], fixed = TRUE), "`")
  quoted
}

.build_formula <- function(response, fixed_terms, random_terms = character()) {
  fixed_terms <- fixed_terms[!is.na(fixed_terms) & nzchar(fixed_terms)]
  random_terms <- random_terms[!is.na(random_terms) & nzchar(random_terms)]
  if (length(fixed_terms) == 0L) {
    stop("At least one fixed-effect term is required to build a model formula.", call. = FALSE)
  }
  stats::reformulate(c(fixed_terms, random_terms), response = .quote_formula_name(response))
}

.split_random_terms <- function(random_terms) {
  if (is.null(random_terms) || length(random_terms) == 0L) {
    return(character())
  }
  random_terms <- as.character(random_terms)
  if (length(random_terms) == 1L && grepl(" + ", random_terms, fixed = TRUE)) {
    random_terms <- strsplit(random_terms, " + ", fixed = TRUE)[[1L]]
  }
  random_terms[!is.na(random_terms) & nzchar(random_terms)]
}

.build_formula_with_random <- function(fixed_formula, random_terms = character()) {
  if (!inherits(fixed_formula, "formula")) {
    stop("'fixed_formula' must be a formula.", call. = FALSE)
  }
  random_terms <- .split_random_terms(random_terms)
  if (length(random_terms) == 0L) {
    return(fixed_formula)
  }
  fixed_terms <- attr(stats::terms(fixed_formula), "term.labels")
  if (length(fixed_terms) == 0L) {
    stop("At least one fixed-effect term is required to build a model formula.", call. = FALSE)
  }
  .build_formula(all.vars(fixed_formula)[1L], fixed_terms, random_terms)
}

.build_one_sided_formula <- function(term) {
  .validate_name(term, "term", allow_null = FALSE)
  stats::as.formula(call("~", as.name(term)))
}

.build_nlme_random_formula <- function(group, nested = NULL) {
  .validate_name(group, "group", allow_null = FALSE)
  .validate_name(nested, "nested")
  grouping <- if (is.null(nested)) {
    as.name(group)
  } else {
    call("/", as.name(group), as.name(nested))
  }
  stats::as.formula(call("~", call("|", 1, grouping)))
}

.validate_family_response <- function(y, family) {
  observed <- y[!is.na(y)]
  if (length(observed) == 0L) {
    stop("Response contains no observed values for family '", family, "'.", call. = FALSE)
  }
  if (is.numeric(observed) && any(!is.finite(observed))) {
    stop("Response contains non-finite values for family '", family, "'.", call. = FALSE)
  }
  if (family %in% c("poisson", "nbinom2")) {
    if (!is.numeric(observed) || any(observed < 0) || any(observed != floor(observed))) {
      stop("Family '", family, "' requires non-negative integer response values.", call. = FALSE)
    }
  } else if (family == "gamma") {
    if (!is.numeric(observed) || any(observed <= 0)) {
      stop("Family 'gamma' requires strictly positive numeric response values.", call. = FALSE)
    }
  } else if (family == "beta") {
    if (!is.numeric(observed) || any(observed <= 0) || any(observed >= 1)) {
      stop("Family 'beta' requires numeric response values strictly between 0 and 1; use a suitable zero/one-inflated model for boundary values.", call. = FALSE)
    }
  } else if (family == "binomial") {
    if (is.factor(observed)) {
      if (nlevels(observed) != 2L) stop("Family 'binomial' requires a two-level factor or values in [0, 1].", call. = FALSE)
    } else if (!is.numeric(observed) || any(observed < 0) || any(observed > 1)) {
      stop("Family 'binomial' requires a two-level factor or numeric response values in [0, 1].", call. = FALSE)
    }
  }
  invisible(y)
}
