`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

is_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}

is_null_or_string <- function(x) {
  is.null(x) || is_string(x)
}

stop_bad_arg <- function(arg, message) {
  stop(sprintf("`%s` %s", arg, message), call. = FALSE)
}

new_swim_issue <- function(severity, code, location, field, message, suggestion = "") {
  data.frame(
    severity = severity,
    code = code,
    location = location,
    field = field,
    message = message,
    suggestion = suggestion,
    stringsAsFactors = FALSE
  )
}

empty_swim_issues <- function() {
  data.frame(
    severity = character(),
    code = character(),
    location = character(),
    field = character(),
    message = character(),
    suggestion = character(),
    stringsAsFactors = FALSE
  )
}

bind_swim_issues <- function(...) {
  pieces <- list(...)
  pieces <- pieces[vapply(pieces, nrow, integer(1)) > 0L]
  if (length(pieces) == 0L) {
    return(empty_swim_issues())
  }
  do.call(rbind, pieces)
}

check_string_arg <- function(value, arg) {
  if (!is_string(value)) {
    stop_bad_arg(arg, "must be a single non-empty string.")
  }
  invisible(value)
}

check_null_or_string_arg <- function(value, arg) {
  if (!is_null_or_string(value)) {
    stop_bad_arg(arg, "must be NULL or a single non-empty string.")
  }
  invisible(value)
}

check_choice <- function(value, choices, arg) {
  check_string_arg(value, arg)
  if (!value %in% choices) {
    stop_bad_arg(arg, sprintf("must be one of: %s.", paste(shQuote(choices), collapse = ", ")))
  }
  invisible(value)
}

check_positive_number <- function(value, arg) {
  if (!is.numeric(value) || length(value) != 1L || is.na(value) || value <= 0) {
    stop_bad_arg(arg, "must be a single positive number.")
  }
  invisible(value)
}

check_non_negative_number <- function(value, arg) {
  if (!is.numeric(value) || length(value) != 1L || is.na(value) || value < 0) {
    stop_bad_arg(arg, "must be a single non-negative number.")
  }
  invisible(value)
}

check_numeric_vector <- function(value, arg, length = NULL) {
  if (!is.numeric(value) || anyNA(value)) {
    stop_bad_arg(arg, "must be a numeric vector without missing values.")
  }
  if (!is.null(length) && length(value) != length) {
    stop_bad_arg(arg, sprintf("must be a numeric vector of length %d.", length))
  }
  invisible(value)
}

check_positive_integer <- function(value, arg) {
  if (!is.numeric(value) || length(value) != 1L || is.na(value) || value < 1 || value != as.integer(value)) {
    stop_bad_arg(arg, "must be a single positive integer.")
  }
  invisible(value)
}

required_columns_issue <- function(data, columns, location) {
  missing <- setdiff(columns, names(data))
  if (length(missing) == 0L) {
    return(empty_swim_issues())
  }
  do.call(
    rbind,
    lapply(missing, function(column) {
      new_swim_issue(
        severity = "error",
        code = "missing_required_column",
        location = location,
        field = column,
        message = sprintf("Required column `%s` is missing from `%s`.", column, location),
        suggestion = sprintf("Add `%s` to `%s` or update `swim_mapping()`.", column, location)
      )
    })
  )
}
