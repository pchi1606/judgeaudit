# Analyze a human gold standard audit of an AI judge

Given paired human gold labels and judge labels on the same items,
returns the confusion matrix, observed agreement, Cohen's kappa with an
asymptotic confidence interval, sensitivity and specificity with Wilson
score intervals, and human versus judge (apparent) prevalence.

## Usage

``` r
judge_audit(human, judge, conf_level = 0.95)
```

## Arguments

- human:

  Human gold labels: numeric or logical 0/1, or a two level factor
  (second level treated as positive). Missing labels (`NA`) are not
  supported and are an error; remove or impute them first. If both
  `human` and `judge` are factors, they must have identical levels in
  the same order; a mismatch is an error, not a silent recoding. If
  exactly one input is a factor whose levels are `0`/`1` (or
  `FALSE`/`TRUE`) and the other is numeric or logical, the factor's
  second level must be the positive value (`1` or `TRUE`); reversed
  levels are an error, not a silent inversion. A factor with `NA` as a
  level is likewise a missing label error.

- judge:

  Judge labels, same coding and length as `human`.

- conf_level:

  Confidence level, default 0.95.

## Value

An object of class `"judge_audit"`: a list with components `n`,
`confusion` (2x2 matrix, rows = human, columns = judge), `agreement`
(point estimate), `kappa` (data frame: `estimate`, `se`, `lower`,
`upper`), `sensitivity` and `specificity` (data frames: `estimate`,
`lower`, `upper`, Wilson score intervals), `prevalence_human`,
`prevalence_judge`, `kappa_undefined` (logical, `TRUE` only for the
genuine undefined kappa), `kappa_paradox_warning` (logical),
`warning_message` (`NA` when no kappa paradox is flagged), `conf_level`,
and `kappa_se_note`. The `kappa` estimate, standard error, and interval
are `NA` when chance agreement is 1 (both margins constant in the same
class; see Details), and the sensitivity or specificity estimate and
interval are `NA` when the corresponding human class is absent.

## Details

A kappa paradox warning is flagged when observed agreement is high (\>=
0.8), either margin's prevalence is extreme (\< 0.1 or \> 0.9) and kappa
is much lower than observed agreement (agreement - kappa \> 0.2): high
agreement with low kappa driven by skewed marginals, not necessarily by
a bad judge. The kappa standard error uses the approximation
`sqrt(po(1-po) / (n (1-pe)^2))`, which ignores the sampling variability
of the chance agreement term and can understate the true uncertainty;
the reported interval is a Wald interval on that approximate standard
error, clamped to \[-1, 1\], and should be treated as approximate. If
one class is absent from the human labels, the corresponding sensitivity
or specificity is undefined (`NA`) and a warning is issued.

Edge cases: kappa is `NA`, with `NA` standard error and interval, only
when chance agreement `pe` is 1, which needs both margins constant in
the same class (every human and judge label 0, or every label 1), so
kappa is a 0/0 form. One constant margin alone does not make kappa `NA`:
if, say, every human label is 0 but the judge varies, kappa is 0 and
sensitivity is `NA` with a warning, while specificity is still
estimated. Perfect agreement with both classes present gives kappa 1
with standard error 0 and interval \[1, 1\]. At least 4 paired labels
are required; that floor only keeps the arithmetic defined and is far
below a useful audit size (see
[`judge_design()`](https://pchi1606.github.io/judgeaudit/reference/judge_design.md)).

## References

Cohen, J. (1960). A coefficient of agreement for nominal scales.
*Educational and Psychological Measurement*, 20(1), 37 to 46.

Wilson, E. B. (1927). Probable inference, the law of succession, and
statistical inference. *Journal of the American Statistical
Association*, 22(158), 209 to 212.

## See also

Other judge audit functions:
[`judge_adjust()`](https://pchi1606.github.io/judgeaudit/reference/judge_adjust.md),
[`judge_design()`](https://pchi1606.github.io/judgeaudit/reference/judge_design.md)

## Examples

``` r
h <- c(1, 1, 0, 0, 1, 0, 1, 0, 0, 1)
j <- c(1, 0, 0, 0, 1, 0, 1, 1, 0, 1)
judge_audit(h, j)
#> judgeaudit audit, n = 10 
#> Confusion (rows=human, cols=judge):
#>       judge 0 1
#> human 0 4 1
#> human 1 1 4
#> Agreement=0.800  Kappa=0.600 [0.104, 1.000]
#> Sensitivity=0.800 [0.376, 0.964]  Specificity=0.800 [0.376, 0.964]
#> Prevalence human=0.500 judge=0.500
```
