#' Rogan-Gladen prevalence adjusted for misclassification
#'
#' Adjusts an apparent (judge labeled) prevalence for the judge's
#' imperfect sensitivity and specificity estimated in an audit:
#' \code{adjusted = (apparent + Sp - 1) / (Se + Sp - 1)}
#' (Rogan & Gladen, 1978).
#'
#' Uncertainty is propagated by the delta method, accounting for
#' sampling uncertainty in all three inputs, assumed independent:
#' apparent prevalence from the main sample (`n_main`), sensitivity
#' from the audit positives (`n_audit_pos`) and specificity from
#' the audit negatives (`n_audit_neg`). The independence assumption
#' is violated if the audit is a subsample of the main sample; in
#' that case the covariance between the inputs is ignored, so
#' the interval need not have its stated coverage. A subsample
#' whose audit total is at most
#' `n_main` cannot be detected from the counts alone and would
#' violate independence just the same. A warning is issued when
#' both audit sizes are supplied and their sum exceeds `n_main`.
#' That warning is only a size plausibility check. It does not
#' detect overlap: a separate audit can legitimately be larger
#' than the main sample, and a subsample audit at or below
#' `n_main` triggers no warning. Independence must hold by
#' design whether or not the warning fires, because overlap,
#' not size, is what would violate it, and the counts alone
#' cannot prove or rule out overlap. Each
#' audit size controls only its own rate: omitting
#' `n_audit_pos` treats sensitivity as fixed (its variance term
#' is zero) while a supplied `n_audit_neg` still contributes the
#' specificity variance, and omitting `n_audit_neg` treats
#' specificity as fixed (its variance term is zero) while a
#' supplied `n_audit_pos` still contributes the sensitivity
#' variance. Omitting both treats both rates as fixed. Any
#' omission is noted in the output. The reported interval is
#' clamped as a whole to \[0, 1\]: both bounds are clamped into
#' the range, so the lower bound never exceeds the upper bound
#' even when the unclamped interval lies entirely outside
#' \[0, 1\]. Like all delta method intervals it can
#' undercover when the true prevalence is near a boundary or when
#' `Se + Sp` is close to 1.
#'
#' All three rates must lie strictly inside (0, 1): boundary
#' values 0 and 1 and missing values (`NA`) are errors, not
#' adjusted. In particular, chaining the output of
#' `judge_audit()` needs a check first: if its sensitivity or
#' specificity estimate is `NA` (the corresponding human class
#' was absent) or exactly 0 or 1, passing it here errors. Supply
#' a defensible interior estimate from a larger audit, or do not
#' adjust; this function does not impute or smooth boundary
#' estimates for you.
#'
#' When \code{Se + Sp = 1} the judge carries no information
#' about the true label and the correction is not identified
#' (the denominator is 0). When \code{Se + Sp < 1} the judge is
#' worse than chance: it can still carry information and the
#' formula is mathematically defined, but the sign of the
#' correction flips, so an inverted judge must be relabeled or
#' fixed before adjustment. As a policy this function refuses
#' both cases: it warns and returns `valid = FALSE` with an
#' `NA` estimate whenever \code{Se + Sp <= 1}. The interval
#' targets the population prevalence that generated the main
#' sample, not the realized prevalence in that sample: the
#' variance includes main sample sampling variation, so for
#' the realized sample prevalence the interval is generally
#' conservative.
#'
#' @param apparent Apparent (judge) prevalence in the main sample,
#'   in (0, 1).
#' @param sensitivity Audit estimated sensitivity, in (0, 1).
#' @param specificity Audit estimated specificity, in (0, 1).
#' @param n_main Main sample size used for `apparent`; a positive
#'   whole number.
#' @param n_audit_pos Number of human positive cases in the audit
#'   (for the sensitivity variance), a positive whole number, or
#'   `NULL` to treat sensitivity as fixed, with no sensitivity
#'   variance term. This does not affect the specificity
#'   variance, which depends only on `n_audit_neg`.
#' @param n_audit_neg Number of human negative cases in the audit
#'   (for the specificity variance), a positive whole number, or
#'   `NULL` to treat specificity as fixed, with no specificity
#'   variance term. This does not affect the sensitivity
#'   variance, which depends only on `n_audit_pos`.
#' @param conf_level Confidence level, default 0.95.
#' @return An object of class `"judge_adjust"`: a list with
#'   components `adjusted` (point estimate truncated to \[0, 1\]),
#'   `adjusted_raw` (untruncated), `se`, `lower`, `upper`
#'   (interval bounds clamped to \[0, 1\]), `valid` (logical),
#'   and `note`. When `valid` is `FALSE`, `adjusted`,
#'   `adjusted_raw`, `se`, `lower`, and `upper` are all `NA`.
#' @family judge audit functions
#' @references
#' Rogan, W. J. and Gladen, B. (1978). Estimating prevalence from
#' the results of a screening test. *American Journal of
#' Epidemiology*, 107(1), 71 to 76.
#' @examples
#' # The audit counts 197 / 457 are the expected positives /
#' # negatives from judge_design(0.85, 0.90, prevalence = 0.30,
#' # halfwidth_se = 0.05, halfwidth_sp = 0.05), used only to
#' # show the call shape. In real use, pass the realized audit
#' # counts, not the design's required or expected counts.
#' judge_adjust(apparent = 0.35, sensitivity = 0.85,
#'              specificity = 0.90, n_main = 2000,
#'              n_audit_pos = 197, n_audit_neg = 457)
#' @export
judge_adjust <- function(apparent, sensitivity, specificity,
                         n_main, n_audit_pos = NULL,
                         n_audit_neg = NULL, conf_level = 0.95) {
  check_probability(apparent, "apparent")
  check_probability(sensitivity, "sensitivity")
  check_probability(specificity, "specificity")
  check_positive_count(n_main, "n_main")
  if (!is.null(n_audit_pos)) {
    check_positive_count(n_audit_pos, "n_audit_pos")
  }
  if (!is.null(n_audit_neg)) {
    check_positive_count(n_audit_neg, "n_audit_neg")
  }
  check_conf_level(conf_level)
  if (!is.null(n_audit_pos) && !is.null(n_audit_neg) &&
      as.numeric(n_audit_pos) + as.numeric(n_audit_neg) >
        as.numeric(n_main)) {
    warning("n_audit_pos + n_audit_neg (",
            fmt_count(as.numeric(n_audit_pos) +
                        as.numeric(n_audit_neg)),
            ") exceeds n_main (",
            fmt_count(n_main),
            "). This is a size plausibility check only: ",
            "it does not detect ",
            "overlap. A separate audit can legitimately be ",
            "larger than the main sample, and then this warning ",
            "can be ignored. Independence must hold by design ",
            "whether or not this warning fires, because overlap ",
            "would violate the independence assumption behind ",
            "the delta method CI: the covariance between the ",
            "inputs would be ignored, so the interval need not ",
            "have its stated coverage.",
            call. = FALSE)
  }
  z <- stats::qnorm(1 - (1 - conf_level) / 2)
  j_index <- sensitivity + specificity - 1
  if (j_index <= 0) {
    warning(if (j_index == 0) {
              paste0("Se + Sp = 1: the judge is uninformative ",
                     "and Rogan-Gladen adjustment is not ",
                     "identified. Refusing to adjust.")
            } else {
              paste0("Se + Sp < 1: the judge is worse than ",
                     "chance and must be relabeled or fixed ",
                     "first. Refusing to adjust.")
            }, call. = FALSE)
    out <- list(adjusted = NA_real_, adjusted_raw = NA_real_,
                se = NA_real_, lower = NA_real_, upper = NA_real_,
                valid = FALSE,
                note = "Se+Sp<=1: adjustment refused (see warning).")
    class(out) <- "judge_adjust"
    return(out)
  }
  adj_raw <- (apparent + specificity - 1) / j_index
  # Delta method. theta = (p + Sp - 1)/J, J = Se + Sp - 1.
  # d/dp = 1/J; d/dSe = -(p+Sp-1)/J^2; d/dSp = (Se - p)/J^2.
  d_p <- 1 / j_index
  d_se <- -adj_raw / j_index
  d_sp <- (sensitivity - apparent) / j_index^2
  var_p <- apparent * (1 - apparent) / n_main
  var_se <- if (!is.null(n_audit_pos)) {
    sensitivity * (1 - sensitivity) / n_audit_pos
  } else {
    0
  }
  var_sp <- if (!is.null(n_audit_neg)) {
    specificity * (1 - specificity) / n_audit_neg
  } else {
    0
  }
  var_adj <- d_p^2 * var_p + d_se^2 * var_se + d_sp^2 * var_sp
  se <- sqrt(var_adj)
  note <- if (is.null(n_audit_pos) || is.null(n_audit_neg)) {
    paste0("One or both audit sizes missing: corresponding Se/Sp ",
           "treated as fixed, so the CI is too narrow. ",
           "Delta method CI; audit and main samples assumed ",
           "independent. Adjusted estimate truncated to [0,1] in ",
           "$adjusted; $adjusted_raw is untruncated; CI bounds ",
           "clamped to [0,1].")
  } else {
    paste0("Delta method CI; audit and main samples assumed ",
           "independent. Adjusted estimate truncated to [0,1] in ",
           "$adjusted; $adjusted_raw is untruncated; CI bounds ",
           "clamped to [0,1].")
  }
  # Clamp the interval as a whole: clamping each bound on one
  # side only (lower at 0, upper at 1) inverts the interval when
  # it lies entirely outside [0, 1] (raw upper < 0 gives
  # lower = 0 > upper; raw lower > 1 gives upper = 1 < lower).
  # Clamping both bounds into [0, 1] is monotone, so
  # lower <= upper always.
  clamp01 <- function(v) min(1, max(0, v))
  out <- list(adjusted = clamp01(adj_raw),
              adjusted_raw = adj_raw, se = se,
              lower = clamp01(adj_raw - z * se),
              upper = clamp01(adj_raw + z * se),
              valid = TRUE, note = note)
  class(out) <- "judge_adjust"
  return(out)
}

#' @export
print.judge_adjust <- function(x, ...) {
  cat("judgeaudit Rogan-Gladen adjustment\n")
  if (isTRUE(x[["valid"]]) && !is.null(x[["adjusted"]]) &&
      length(x[["adjusted"]]) == 1L && !is.na(x[["adjusted"]])) {
    cat(sprintf("Adjusted prevalence=%s [%s, %s]\n",
                fmt_rate(x[["adjusted"]]), fmt_rate(x[["lower"]]),
                fmt_rate(x[["upper"]])))
  } else {
    cat("Adjusted prevalence=NA (adjustment refused: Se + Sp <= 1 or malformed object)\n")
  }
  note <- if (is.null(x[["note"]]) || !length(x[["note"]])) {
    "NA"
  } else {
    paste(x[["note"]], collapse = " ")
  }
  cat("Note:", note, "\n")
  invisible(x)
}
