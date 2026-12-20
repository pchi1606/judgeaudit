# Analyse a human-gold-standard audit of an AI judge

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

  Human gold labels: numeric or logical 0/1, or a two-level factor
  (second level treated as positive). If both `human` and `judge` are
  factors, they must have identical levels in the same order; a mismatch
  is an error, not a silent recoding.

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
`prevalence_judge`, `kappa_paradox_warning` (logical),
`warning_message`, `conf_level`, and `kappa_se_note`.

## Details

A kappa-paradox warning is flagged when observed agreement is high (\>=
0.8), either margin's prevalence is extreme (\< 0.1 or \> 0.9) and kappa
is much lower than observed agreement (agreement - kappa \> 0.2): high
agreement with low kappa driven by skewed marginals, not necessarily by
a bad judge. The kappa standard error uses the approximation
`sqrt(po(1-po) / (n (1-pe)^2))`, which ignores the sampling variability
of the chance-agreement term and can understate the true uncertainty;
the reported interval is a Wald interval on that approximate standard
error, clamped to \[-1, 1\], and should be treated as approximate. If
one class is absent from the human labels, the corresponding sensitivity
or specificity is undefined (`NA`) and a warning is issued.

## References

Cohen, J. (1960). A coefficient of agreement for nominal scales.
*Educational and Psychological Measurement*, 20(1), 37-46.

Wilson, E. B. (1927). Probable inference, the law of succession, and
statistical inference. *Journal of the American Statistical
Association*, 22(158), 209-212.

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
#>      judge
#> human 0 1
#>     0 4 1
#>     1 1 4
#> Agreement=0.800  Kappa=0.600 [0.104, 1.000]
#> Sensitivity=0.800 [0.376, 0.964]  Specificity=0.800 [0.376, 0.964]
#> Prevalence human=0.500 judge=0.500
```
