# Rogan-Gladen misclassification-adjusted prevalence

Adjusts an apparent (judge-labelled) prevalence for the judge's
imperfect sensitivity and specificity estimated in an audit:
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

  Audit-estimated sensitivity, in (0, 1).

- specificity:

  Audit-estimated specificity, in (0, 1).

- n_main:

  Main sample size used for `apparent`; a positive whole number.

- n_audit_pos:

  Number of human-positive cases in the audit (for the sensitivity
  variance), a positive whole number, or `NULL`.

- n_audit_neg:

  Number of human-negative cases in the audit (for the specificity
  variance), a positive whole number, or `NULL`.

- conf_level:

  Confidence level, default 0.95.

## Value

An object of class `"judge_adjust"`: a list with components `adjusted`
(point estimate truncated to \[0, 1\]), `adjusted_raw` (untruncated),
`se`, `lower`, `upper` (interval bounds clamped to \[0, 1\]), `valid`
(logical), and `note`.

## Details

Uncertainty is propagated by the delta method, accounting for sampling
uncertainty in all three inputs, assumed independent: apparent
prevalence from the main sample (`n_main`), sensitivity from the audit
positives (`n_audit_pos`) and specificity from the audit negatives
(`n_audit_neg`). The independence assumption is violated if the audit is
a subsample of the main sample; in that case the interval will be wrong
(typically too narrow in the audit terms). A subsample whose audit total
is at most `n_main` cannot be detected from the counts alone and would
violate independence just the same. A warning is issued when both audit
sizes are supplied and their sum exceeds `n_main`: an audit larger than
the main sample can be neither a subsample of it nor a separate sample
consistent with the stated sizes, so the counts themselves are
inconsistent with the setup the independence assumption requires. If
audit sizes are not supplied, sensitivity and specificity are treated as
fixed (their variance terms are zero) and this is noted in the output.
The reported interval is clamped as a whole to \[0, 1\]: both bounds are
clamped into the range, so the lower bound never exceeds the upper bound
even when the unclamped interval lies entirely outside \[0, 1\]. Like
all delta-method intervals it can undercover when the true prevalence is
near a boundary or when `Se + Sp` is close to 1.

When `Se + Sp <= 1` the judge carries no information (or worse than
chance) and adjustment is impossible: the function warns and returns
`valid = FALSE` with an `NA` estimate.

## References

Rogan, W. J. and Gladen, B. (1978). Estimating prevalence from the
results of a screening test. *American Journal of Epidemiology*, 107(1),
71-76.

## See also

Other judge audit functions:
[`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md),
[`judge_design()`](https://pchi1606.github.io/judgeaudit/reference/judge_design.md)

## Examples

``` r
judge_adjust(apparent = 0.35, sensitivity = 0.85,
             specificity = 0.90, n_main = 2000,
             n_audit_pos = 196, n_audit_neg = 139)
#> judgeaudit Rogan-Gladen adjustment
#> Adjusted prevalence=0.333 [0.276, 0.390]
#> Note: Delta-method CI; audit and main samples assumed independent. Adjusted estimate truncated to [0,1] in $adjusted; $adjusted_raw is untruncated; CI bounds clamped to [0,1]. 
```
