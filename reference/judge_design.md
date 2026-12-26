# Design a human gold standard audit of an AI judge

Computes how many human labeled cases are needed so that the sensitivity
and/or specificity of a judge (estimated against human gold labels) is
measured to a target confidence interval half width.

## Usage

``` r
judge_design(
  sensitivity,
  specificity,
  prevalence,
  halfwidth_se = NULL,
  halfwidth_sp = NULL,
  width_se = NULL,
  width_sp = NULL,
  kappa = NULL,
  target_kappa_halfwidth = NULL,
  conf_level = 0.95
)
```

## Arguments

- sensitivity:

  Expected judge sensitivity, in (0, 1).

- specificity:

  Expected judge specificity, in (0, 1).

- prevalence:

  Expected human (gold) prevalence of the positive class, in (0, 1).

- halfwidth_se:

  Target CI half width for sensitivity, a single number in (0, 0.5), or
  `NULL`.

- halfwidth_sp:

  Target CI half width for specificity, a single number in (0, 0.5), or
  `NULL`.

- width_se:

  Target CI full width for sensitivity, a single number in (0, 1)
  (alternative to `halfwidth_se`).

- width_sp:

  Target CI full width for specificity, a single number in (0, 1)
  (alternative to `halfwidth_sp`).

- kappa:

  Expected Cohen's kappa, in (0, 1); only used with
  `target_kappa_halfwidth`.

- target_kappa_halfwidth:

  Target CI half width for kappa, a single number in (0, 0.5), or `NULL`
  (approximate; see Details).

- conf_level:

  Confidence level, a single number strictly between 0 and 1
  (equivalently, alpha = 1 - conf_level must lie strictly between 0 and
  1), default 0.95. Required counts above 1e12 are an error, not a
  returned design: widen the target half width or use a less extreme
  prevalence.

## Value

An object of class `"judge_design"`: a list with components `table` (a
data frame with one row per target and columns `target`, `halfwidth`,
`n_pos_required`, `n_neg_required`, `total_n_required`; the required
count for a class a target does not constrain is `NA`), `n_pos` and
`n_neg` (`NA` when no target constrains that class), `total_n` (the
required total), `expected_pos` (expected positives, rounded up;
`expected_neg` is the remainder), `conf_level`, and `assumptions` (a
character vector documenting the method).

## Details

Method: normal approximation planning, `n_pos = z^2 Se(1-Se)/w^2`
positives are needed for sensitivity and `n_neg = z^2 Sp(1-Sp)/w^2`
negatives for specificity, where `w` is the target half width. With
human prevalence `prevalence`, the total audit size implied by each
target is `n_pos / prevalence` and `n_neg / (1 - prevalence)`; the
required total is the maximum of the requested targets.

Planning uses the normal (Wald) approximation throughout, while
[`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md)
reports Wilson score intervals for sensitivity and specificity; the
achieved Wilson width can therefore differ slightly from the planned
target.

Kappa: if `target_kappa_halfwidth` is given, a simple approximation is
used: treating kappa roughly like a proportion with variance
`kappa(1 - kappa)/n`, `n = z^2 kappa(1 - kappa)/w^2`. This is labeled
APPROXIMATE in the output; it ignores the prevalence dependence of
kappa's true variance and should be used only for rough planning.

## References

Cohen, J. (1960). A coefficient of agreement for nominal scales.
*Educational and Psychological Measurement*, 20(1), 37 to 46.

## See also

Other judge audit functions:
[`judge_adjust()`](https://pchi1606.github.io/judgeaudit/reference/judge_adjust.md),
[`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md)

## Examples

``` r
judge_design(sensitivity = 0.85, specificity = 0.90,
             prevalence = 0.30,
             halfwidth_se = 0.05, halfwidth_sp = 0.05)
#> judgeaudit design
#>       target halfwidth n_pos_required n_neg_required total_n_required
#>  sensitivity      0.05            196             NA              654
#>  specificity      0.05             NA            139              199
#> Required total audit n: 654 
#> Assumptions:
#>  - Normal approximation planning: n = z^2 p(1-p)/w^2, z = 1.9600 (conf_level=0.95). 
#>  - Total n for sensitivity = ceil(n_pos / prevalence); for specificity = ceil(n_neg / (1-prevalence)); required total is the max over targets. 
#>  - At total_n=654 and prevalence=0.3, expected positives=197 (rounded up), negatives=457. 
#>  - Planning uses the normal (Wald) approximation; judge_audit() reports Wilson score intervals, so the achieved interval width can differ slightly from the target. 
```
