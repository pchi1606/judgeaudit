#' Analyze a human gold standard audit of an AI judge
#'
#' Given paired human gold labels and judge labels on the same
#' items, returns the confusion matrix, observed agreement,
#' Cohen's kappa with an asymptotic confidence interval,
#' sensitivity and specificity with Wilson score intervals, and
#' human versus judge (apparent) prevalence.
#'
#' A kappa paradox warning is flagged when observed agreement
#' is high (>= 0.8), either margin's
#' prevalence is extreme (< 0.1 or > 0.9) and kappa is much lower
#' than observed agreement (agreement - kappa > 0.2): high
#' agreement with low kappa driven by skewed marginals, not
#' necessarily by a bad judge. The kappa standard error uses the
#' approximation \code{sqrt(po(1-po) / (n (1-pe)^2))}, which
#' ignores the sampling variability of the chance agreement term
#' and can understate the true uncertainty; the reported interval
#' is a Wald interval on that approximate standard error, clamped
#' to \[-1, 1\], and should be treated as approximate. If one
#' class is absent from the human labels, the corresponding
#' sensitivity or specificity is undefined (`NA`) and a warning
#' is issued.
#'
#' Edge cases: kappa is `NA`, with `NA` standard error and
#' interval, only when chance agreement `pe` is 1, which needs
#' both margins constant in the same class (every human and
#' judge label 0, or every label 1), so kappa is a 0/0 form.
#' One constant margin alone does not make kappa `NA`: if, say,
#' every human label is 0 but the judge varies, kappa is 0 and
#' sensitivity is `NA` with a warning, while specificity is
#' still estimated. Perfect agreement with both classes present
#' gives kappa 1 with standard error 0 and interval \[1, 1\].
#' At least 4 paired labels are required; that floor only keeps
#' the arithmetic defined and is far below a useful audit size
#' (see `judge_design()`).
#'
#' @param human Human gold labels: numeric or logical 0/1, or a
#'   two level factor (second level treated as positive). Missing
#'   labels (`NA`) are not supported and are an error; remove or
#'   impute them first. If both
#'   `human` and `judge` are factors, they must have identical
#'   levels in the same order; a mismatch is an error, not a
#'   silent recoding. If exactly one input is a factor whose
#'   levels are `0`/`1` (or `FALSE`/`TRUE`) and the other is
#'   numeric or logical, the factor's second level must be the
#'   positive value (`1` or `TRUE`); reversed levels are an
#'   error, not a silent inversion. A factor with `NA` as a
#'   level is likewise a missing label error.
#' @param judge Judge labels, same coding and length as `human`.
#' @param conf_level Confidence level, default 0.95.
#' @return An object of class `"judge_audit"`: a list with
#'   components `n`, `confusion` (2x2 matrix, rows = human,
#'   columns = judge), `agreement` (point estimate),
#'   `kappa` (data frame: `estimate`, `se`, `lower`, `upper`),
#'   `sensitivity` and `specificity` (data frames: `estimate`,
#'   `lower`, `upper`, Wilson score intervals),
#'   `prevalence_human`, `prevalence_judge`,
#'   `kappa_undefined` (logical, `TRUE` only for the
#'   genuine undefined kappa), `kappa_paradox_warning`
#'   (logical), `warning_message`
#'   (`NA` when no kappa paradox is flagged), `conf_level`, and
#'   `kappa_se_note`. The `kappa` estimate, standard error, and
#'   interval are `NA` when chance agreement is 1 (both margins
#'   constant in the same class; see Details), and the
#'   sensitivity or
#'   specificity estimate and interval are `NA` when the
#'   corresponding human class is absent.
#' @family judge audit functions
#' @references
#' Cohen, J. (1960). A coefficient of agreement for nominal
#' scales. *Educational and Psychological Measurement*, 20(1),
#' 37 to 46.
#'
#' Wilson, E. B. (1927). Probable inference, the law of
#' succession, and statistical inference. *Journal of the
#' American Statistical Association*, 22(158), 209 to 212.
#' @examples
#' h <- c(1, 1, 0, 0, 1, 0, 1, 0, 0, 1)
#' j <- c(1, 0, 0, 0, 1, 0, 1, 1, 0, 1)
#' judge_audit(h, j)
#' @export
judge_audit <- function(human, judge, conf_level = 0.95) {
  if (length(human) != length(judge)) {
    stop("human and judge must have the same length", call. = FALSE)
  }
  if (length(human) < 4L) {
    stop("need at least 4 paired labels", call. = FALSE)
  }
  if (anyNA(human) || anyNA(judge)) {
    stop("missing labels (NA) are not supported; ",
         "remove or impute first", call. = FALSE)
  }
  check_conf_level(conf_level)
  if (is.factor(human) && is.factor(judge) &&
      !identical(levels(human), levels(judge))) {
    stop("human and judge factors must have identical levels in ",
         "the same order (the second level is the positive ",
         "class); human levels are (",
         paste(levels(human), collapse = ", "),
         ") but judge levels are (",
         paste(levels(judge), collapse = ", "), ")", call. = FALSE)
  }
  # Factor paired with numeric/logical labels: if the factor
  # levels name the 0/1 (or FALSE/TRUE) values in reverse order,
  # the second-level rule would silently invert that input
  # against the numeric coding. That is an error, exactly as a
  # factor/factor level mismatch is.
  check_factor_polarity <- function(fac, other, fac_name) {
    if (is.factor(fac) && !is.factor(other) &&
        (is.numeric(other) || is.logical(other))) {
      lv <- levels(fac)
      if (identical(lv, c("1", "0")) ||
          identical(lv, c("TRUE", "FALSE"))) {
        stop(fac_name, " factor levels are (",
             paste(lv, collapse = ", "),
             ") but the other input is numeric/logical 0/1; ",
             "the second factor level is the positive class, ",
             "so this would silently invert ", fac_name,
             ". Reorder the levels so the positive value ",
             "is second.", call. = FALSE)
      }
    }
  }
  check_factor_polarity(human, judge, "human")
  check_factor_polarity(judge, human, "judge")
  h <- as_binary_labels(human, "human")
  j <- as_binary_labels(judge, "judge")
  n <- length(h)
  z <- stats::qnorm(1 - (1 - conf_level) / 2)
  # Numeric, not integer, counts: no integer overflow however
  # large the audit, and an absent class gives an explicit NA
  # rate with a warning below rather than a vanished prevalence.
  tp <- as.numeric(sum(h == 1 & j == 1))
  fn <- as.numeric(sum(h == 1 & j == 0))
  fp <- as.numeric(sum(h == 0 & j == 1))
  tn <- as.numeric(sum(h == 0 & j == 0))
  cm <- matrix(c(tn, fp, fn, tp), nrow = 2, byrow = TRUE,
               dimnames = list(human = c("0", "1"),
                               judge = c("0", "1")))
  po <- (tp + tn) / n
  prev_h <- mean(h)
  prev_j <- mean(j)
  pe <- prev_h * prev_j + (1 - prev_h) * (1 - prev_j)
  kappa <- if (pe < 1) (po - pe) / (1 - pe) else NA_real_
  # Asymptotic SE of kappa: the common large sample approximation
  # var = po(1-po) / (n (1-pe)^2); documented as approximate.
  kappa_se <- if (!is.na(kappa)) {
    sqrt(po * (1 - po) / (n * (1 - pe)^2))
  } else {
    NA_real_
  }
  if (tp + fn == 0) {
    warning("no human positive cases: sensitivity is undefined ",
            "(NA)", call. = FALSE)
  }
  if (tn + fp == 0) {
    warning("no human negative cases: specificity is undefined ",
            "(NA)", call. = FALSE)
  }
  sens <- wilson_interval(tp, tp + fn, z)
  spec <- wilson_interval(tn, tn + fp, z)
  paradox <- is.finite(kappa) && po >= 0.8 &&
    (prev_h < 0.1 || prev_h > 0.9 ||
     prev_j < 0.1 || prev_j > 0.9) && (po - kappa > 0.2)
  out <- list(
    n = n, confusion = cm, agreement = po,
    kappa = data.frame(
      estimate = kappa, se = kappa_se,
      lower = if (!is.na(kappa)) {
        max(-1, kappa - z * kappa_se)
      } else {
        NA_real_
      },
      upper = if (!is.na(kappa)) {
        min(1, kappa + z * kappa_se)
      } else {
        NA_real_
      }),
    sensitivity = sens, specificity = spec,
    prevalence_human = prev_h, prevalence_judge = prev_j,
    kappa_undefined = is.na(kappa),
    kappa_paradox_warning = paradox,
    warning_message = if (paradox) {
      paste0("Kappa paradox likely: extreme prevalence with high ",
             "observed agreement but much lower kappa. Report ",
             "sensitivity/specificity and prevalence alongside ",
             "kappa.")
    } else {
      NA_character_
    },
    conf_level = conf_level,
    kappa_se_note = paste0(
      "Kappa SE uses the approximation ",
      "sqrt(po(1-po)/(n(1-pe)^2)), which ignores the sampling ",
      "variability of pe and can understate uncertainty; the ",
      "kappa CI is a Wald interval on that SE, clamped to ",
      "[-1, 1], and is approximate."))
  class(out) <- "judge_audit"
  return(out)
}

#' @export
print.judge_audit <- function(x, ...) {
  cat("judgeaudit audit, n =", fmt_count(x[["n"]]), "\n")
  cat("Confusion (rows=human, cols=judge):\n")
  cm <- x[["confusion"]]
  if (is.matrix(cm) && is.numeric(cm) && nrow(cm) == 2L &&
      ncol(cm) == 2L) {
    # Full counts, never scientific notation.
    cells <- matrix(vapply(cm, fmt_count, character(1)), nrow = 2)
    rn <- rownames(cm)
    cn <- colnames(cm)
    if (is.null(rn)) rn <- c("0", "1")
    if (is.null(cn)) cn <- c("0", "1")
    cat(sprintf("      judge %s %s\n", cn[1], cn[2]))
    cat(sprintf("human %s %s %s\n", rn[1], cells[1, 1], cells[1, 2]))
    cat(sprintf("human %s %s %s\n", rn[2], cells[2, 1], cells[2, 2]))
  } else {
    cat("NA\n")
  }
  kappa_est <- component_field(x, "kappa", "estimate")
  if (is.null(kappa_est) || length(kappa_est) != 1L ||
      !is.numeric(kappa_est)) {
    cat(sprintf(paste0("Agreement=%s  Kappa=NA (missing or ",
                       "malformed kappa component)\n"),
                fmt_rate(x[["agreement"]])))
  } else if (is.na(kappa_est) &&
             isTRUE(x[["kappa_undefined"]])) {
    cat(sprintf(paste0("Agreement=%s  Kappa=NA (undefined: ",
                       "chance agreement is 1 because every ",
                       "human and judge label is in the same ",
                       "single class)\n"),
                fmt_rate(x[["agreement"]])))
  } else if (is.na(kappa_est)) {
    cat(sprintf(paste0("Agreement=%s  Kappa=NA (missing or ",
                       "malformed kappa component)\n"),
                fmt_rate(x[["agreement"]])))
  } else {
    cat(sprintf("Agreement=%s  Kappa=%s [%s, %s]\n",
                fmt_rate(x[["agreement"]]), fmt_rate(kappa_est),
                fmt_rate(component_field(x, "kappa", "lower")),
                fmt_rate(component_field(x, "kappa", "upper"))))
  }
  cat(sprintf(paste0("Sensitivity=%s [%s, %s]  ",
                     "Specificity=%s [%s, %s]\n"),
              fmt_rate(component_field(x, "sensitivity", "estimate")),
              fmt_rate(component_field(x, "sensitivity", "lower")),
              fmt_rate(component_field(x, "sensitivity", "upper")),
              fmt_rate(component_field(x, "specificity", "estimate")),
              fmt_rate(component_field(x, "specificity", "lower")),
              fmt_rate(component_field(x, "specificity", "upper"))))
  cat(sprintf("Prevalence human=%s judge=%s\n",
              fmt_rate(x[["prevalence_human"]]),
              fmt_rate(x[["prevalence_judge"]])))
  if (isTRUE(x[["kappa_paradox_warning"]])) {
    cat("WARNING:", x[["warning_message"]], "\n")
  }
  invisible(x)
}
