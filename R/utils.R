#' Internal validation helpers
#'
#' Shared input checks for the exported functions, so each
#' check lives in exactly one place.
#'
#' @keywords internal
#' @noRd
NULL

check_probability <- function(x, name) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) ||
      !is.finite(x) || x <= 0 || x >= 1) {
    stop(name, " must be a single number strictly between 0 and 1",
         call. = FALSE)
  }
  invisible(x)
}

check_conf_level <- function(x) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) ||
      !is.finite(x) || x <= 0 || x >= 1) {
    stop("conf_level must be a single number between 0 and 1",
         call. = FALSE)
  }
  invisible(x)
}

check_positive_count <- function(x, name) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) ||
      !is.finite(x) || x < 1 || x != floor(x) || x > 1e12) {
    stop(name, " must be a positive whole number of at most 1e12",
         call. = FALSE)
  }
  invisible(x)
}

# Print helpers: a NULL, empty, missing, or non-finite component
# prints as NA instead of vanishing or printing in scientific
# notation (a required total of 1e15 must not print as 1e+15).
fmt_rate <- function(x) {
  if (is.null(x) || length(x) != 1L || !is.numeric(x) ||
      is.na(x) || !is.finite(x)) {
    return("NA")
  }
  out <- sprintf("%.3f", x)
  if (out == "-0.000") "0.000" else out
}

# Safe field access for print methods: a component replaced by
# NA, NULL, or any non-list value yields NULL (printed as NA)
# instead of an error from $ or [[ on an atomic vector.
component_field <- function(x, name, field) {
  comp <- x[[name]]
  if (!is.list(comp) || is.null(comp[[field]])) {
    return(NULL)
  }
  comp[[field]]
}

# Ceiling tolerant of floating point error: a mathematically
# whole quotient such as 139 / 0.1 can evaluate slightly above
# the integer and a plain ceiling would add one label.
ceil_eps <- function(x) {
  # Snap a quotient within 1e-9 relative of a whole number to
  # that number: rounding in 1 - prevalence near 1 otherwise
  # adds one label at high prevalence.
  r <- round(x)
  # Snap down only: a quotient a hair above a whole number is
  # floating point error, but a quotient below a whole number
  # is a real fraction and its ceiling is that whole number.
  # Snapping both ways undercounted extreme counts by one.
  ifelse(x > r & (x - r) <= pmin(1e-4, pmax(1e-9, 1e-12 * abs(x))),
           pmax(1, r),
         pmax(1, ceiling(x)))
}

# Shortest decimal form that round trips to the same double,
# so 0.95 prints as 0.95 and 0.99999999999 does not print as 1.
fmt_num <- function(x) {
  if (is.null(x) || length(x) != 1L || !is.numeric(x) ||
      is.na(x) || !is.finite(x)) {
    return("NA")
  }
  for (digits in 15:17) {
    s <- trimws(formatC(x, format = "g", digits = digits,
                        decimal.mark = "."))
    if (isTRUE(as.numeric(s) == x)) return(s)
  }
  trimws(formatC(x, format = "g", digits = 17,
                 decimal.mark = "."))
}

fmt_count <- function(x) {
  if (is.null(x) || length(x) != 1L || !is.numeric(x) ||
      is.na(x) || !is.finite(x)) {
    return("NA")
  }
  formatC(x, format = "f", digits = 0, big.mark = ",")
}

#' Convert 0/1, logical, or two level factor labels to integer 0/1.
#' @keywords internal
#' @noRd
as_binary_labels <- function(x, name) {
  if (is.factor(x)) {
    if (anyNA(levels(x))) {
      stop(name, " factor has NA as a level; missing labels ",
           "(NA) are not supported; remove or impute first",
           call. = FALSE)
    }
    if (nlevels(x) != 2L) {
      stop(name, " factor must have exactly 2 levels", call. = FALSE)
    }
    return(as.integer(x) - 1L)
  }
  if (is.logical(x)) {
    return(as.integer(x))
  }
  if (is.numeric(x)) {
    if (any(!x %in% c(0, 1))) {
      stop(name, " numeric labels must be 0/1", call. = FALSE)
    }
    return(as.integer(x))
  }
  stop(name, " must be 0/1 numeric, logical, or a 2-level factor",
       call. = FALSE)
}

#' Wilson score interval for a binomial proportion.
#' @keywords internal
#' @noRd
wilson_interval <- function(successes, trials, z) {
  if (trials == 0) {
    return(data.frame(estimate = NA_real_, lower = NA_real_,
                      upper = NA_real_))
  }
  p <- successes / trials
  den <- 1 + z^2 / trials
  center <- (p + z^2 / (2 * trials)) / den
  half <- (z / den) * sqrt(p * (1 - p) / trials +
                             z^2 / (4 * trials^2))
  data.frame(estimate = p,
             lower = max(0, center - half),
             upper = min(1, center + half))
}
