# Rogan-Gladen prevalence adjusted for misclassification

Adjusts an apparent (judge labeled) prevalence for the judge's imperfect
sensitivity and specificity estimated in an audit:
`adjusted = (apparent + Sp - 1) / (Se + Sp - 1)` (Rogan & Gladen, 1978).

## Usage

``` r
judge_adjust(
  apparent,
  sensitivity,
  specificity,
  n_main,
  n_audit_pos = NULL,
  n_audit_neg = NULL,
  conf_level = 0.95
)
```

## Arguments

- apparent:

  Apparent (judge) prevalence in the main sample, in (0, 1).

- sensitivity:

  Audit estimated sensitivity, in (0, 1).

- specificity:

  Audit estimated specificity, in (0, 1).

- n_main:

  Main sample size used for `apparent`; a positive whole number.

- n_audit_pos:

  Number of human positive cases in the audit (for the sensitivity
  variance), a positive whole number, or `NULL` to treat sensitivity as
  fixed, with no sensitivity variance term. This does not affect the
  specificity variance, which depends only on `n_audit_neg`.

- n_audit_neg:

  Number of human negative cases in the audit (for the specificity
  variance), a positive whole number, or `NULL` to treat specificity as
  fixed, with no specificity variance term. This does not affect the
  sensitivity variance, which depends only on `n_audit_pos`.

- conf_level:

  Confidence level, default 0.95.

## Value

An object of class `"judge_adjust"`: a list with components `adjusted`
(point estimate truncated to \[0, 1\]), `adjusted_raw` (untruncated),
`se`, `lower`, `upper` (interval bounds clamped to \[0, 1\]), `valid`
(logical), and `note`. When `valid` is `FALSE`, `adjusted`,
`adjusted_raw`, `se`, `lower`, and `upper` are all `NA`.

## Details

Uncertainty is propagated by the delta method, accounting for sampling
uncertainty in all three inputs, assumed independent: apparent
prevalence from the main sample (`n_main`), sensitivity from the audit
positives (`n_audit_pos`) and specificity from the audit negatives
(`n_audit_neg`). The independence assumption is violated if the audit is
a subsample of the main sample; in that case the covariance between the
inputs is ignored, so the interval need not have its stated coverage. A
subsample whose audit total is at most `n_main` cannot be detected from
the counts alone and would violate independence just the same. A warning
is issued when both audit sizes are supplied and their sum exceeds
`n_main`. That warning is only a size plausibility check. It does not
detect overlap: a separate audit can legitimately be larger than the
main sample, and a subsample audit at or below `n_main` triggers no
warning. Independence must hold by design whether or not the warning
fires, because overlap, not size, is what would violate it, and the
counts alone cannot prove or rule out overlap. Each audit size controls
only its own rate: omitting `n_audit_pos` treats sensitivity as fixed
(its variance term is zero) while a supplied `n_audit_neg` still
contributes the specificity variance, and omitting `n_audit_neg` treats
specificity as fixed (its variance term is zero) while a supplied
`n_audit_pos` still contributes the sensitivity variance. Omitting both
treats both rates as fixed. Any omission is noted in the output. The
reported interval is clamped as a whole to \[0, 1\]: both bounds are
clamped into the range, so the lower bound never exceeds the upper bound
even when the unclamped interval lies entirely outside \[0, 1\]. Like
all delta method intervals it can undercover when the true prevalence is
near a boundary or when `Se + Sp` is close to 1.

All three rates must lie strictly inside (0, 1): boundary values 0 and 1
and missing values (`NA`) are errors, not adjusted. In particular,
chaining the output of
[`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md)
needs a check first: if its sensitivity or specificity estimate is `NA`
(the corresponding human class was absent) or exactly 0 or 1, passing it
here errors. Supply a defensible interior estimate from a larger audit,
or do not adjust; this function does not impute or smooth boundary
estimates for you.

When `Se + Sp = 1` the judge carries no information about the true label
and the correction is not identified (the denominator is 0). When
`Se + Sp < 1` the judge is worse than chance: it can still carry
information and the formula is mathematically defined, but the sign of
the correction flips, so an inverted judge must be relabeled or fixed
before adjustment. As a policy this function refuses both cases: it
warns and returns `valid = FALSE` with an `NA` estimate whenever
`Se + Sp <= 1`. The interval targets the population prevalence that
generated the main sample, not the realized prevalence in that sample:
the variance includes main sample sampling variation, so for the
realized sample prevalence the interval is generally conservative.

## References

Rogan, W. J. and Gladen, B. (1978). Estimating prevalence from the
results of a screening test. *American Journal of Epidemiology*, 107(1),
71 to 76.

## See also

Other judge audit functions:
[`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md),
[`judge_design()`](https://pchi1606.github.io/judgeaudit/reference/judge_design.md)

## Examples

``` r
# The audit counts 197 / 457 are the expected positives /
# negatives from judge_design(0.85, 0.90, prevalence = 0.30,
# halfwidth_se = 0.05, halfwidth_sp = 0.05), used only to
# show the call shape. In real use, pass the realized audit
# counts, not the design's required or expected counts.
judge_adjust(apparent = 0.35, sensitivity = 0.85,
             specificity = 0.90, n_main = 2000,
             n_audit_pos = 197, n_audit_neg = 457)
#> judgeaudit Rogan-Gladen adjustment
#> Adjusted prevalence=0.333 [0.290, 0.377]
#> Note: Delta method CI; audit and main samples assumed independent. Adjusted estimate truncated to [0,1] in $adjusted; $adjusted_raw is untruncated; CI bounds clamped to [0,1]. 
```
