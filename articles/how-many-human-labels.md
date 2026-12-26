# How many human labels do you need to audit an AI judge?

An AI judge labels thousands of items. A human checks a sample. The
practical question comes first: how large must that human sample be
before the check means anything? judgeaudit answers that question, then
analyses the audit, then corrects the headline rate for the judge error
the audit found. It never calls a language model. It works offline on
labels you already have. Labels are binary: positive (1) or negative
(0). Multiclass and ordinal rubric scores are not supported in this
version.

This article runs the full workflow on simulated data, so every number
below is produced by the code shown. The simulation assumes a true
prevalence of 0.30, judge sensitivity 0.85 (the share of truly positive
items the judge calls positive), and judge specificity 0.90 (the share
of truly negative items the judge calls negative).

``` r

library(judgeaudit)
```

## Step 1: size the audit before you label

Suppose you expect sensitivity 0.85 and specificity 0.90, about 30
percent of items are truly positive, and you want each rate estimated to
within plus or minus 0.05 at 95 percent confidence.

``` r

d <- judge_design(sensitivity = 0.85, specificity = 0.90,
                  prevalence = 0.30,
                  halfwidth_se = 0.05, halfwidth_sp = 0.05)
d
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

The sensitivity target drives the size. It needs 196 human positive
cases, and at 30 percent prevalence a random sample needs 654 items to
expect about 197 positives. The specificity target needs only 139 human
negative cases, which the same sample covers easily: it is expected to
contain 457 negatives.

Two counts are easy to confuse. Required counts (`d$n_pos` and
`d$n_neg`) are the minimum numbers of positive and negative cases each
target needs. Expected counts (`d$expected_pos` and `d$expected_neg`)
are what a random sample of size `d$total_n` contains on average at the
assumed prevalence. The realised counts will vary around the expected
counts. If the realised count of positives falls short of the required
count, the sensitivity interval will be wider than the target. Planning
uses the normal approximation, while
[`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md)
reports Wilson score intervals, so the achieved interval width can
differ slightly from the target even when the counts land as expected.

Prevalence is the input users most often guess wrong, and it drives the
total:

``` r

for (p in c(0.05, 0.10, 0.30, 0.50)) {
  dp <- judge_design(sensitivity = 0.85, specificity = 0.90,
                     prevalence = p,
                     halfwidth_se = 0.05, halfwidth_sp = 0.05)
  cat("prevalence", p, ": total n =", dp$total_n,
      ", expected positives =", dp$expected_pos,
      ", expected negatives =", dp$expected_neg, "\n")
}
#> prevalence 0.05 : total n = 3920 , expected positives = 196 , expected negatives = 3724 
#> prevalence 0.1 : total n = 1960 , expected positives = 196 , expected negatives = 1764 
#> prevalence 0.3 : total n = 654 , expected positives = 197 , expected negatives = 457 
#> prevalence 0.5 : total n = 392 , expected positives = 196 , expected negatives = 196
```

At low prevalence, positives are rare, so the audit must be much larger
to collect enough of them. If you do not know the prevalence, design at
the low end of the plausible range. A target for Cohen’s kappa is
available through `kappa` and `target_kappa_halfwidth`, but it is
explicitly approximate. Prefer the sensitivity and specificity targets.

## Step 2: analyse the audit

With human and judge labels for the sampled items,
[`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md)
reports the confusion matrix, agreement, Cohen’s kappa with a confidence
interval, and sensitivity and specificity with Wilson intervals. Missing
labels are not supported: remove or impute them first, and record how
many you removed.

Here is a simulated audit of the designed size. The judge is correct on
85 percent of positives and 90 percent of negatives, matching the design
assumptions.

``` r

set.seed(42)
n_audit <- d$total_n
human <- rbinom(n_audit, 1, 0.30)
judge <- rbinom(n_audit, 1, ifelse(human == 1, 0.85, 0.10))
a <- judge_audit(human, judge)
a
#> judgeaudit audit, n = 654 
#> Confusion (rows=human, cols=judge):
#>       judge 0 1
#> human 0 415 49
#> human 1 27 163
#> Agreement=0.884  Kappa=0.727 [0.670, 0.785]
#> Sensitivity=0.858 [0.801, 0.900]  Specificity=0.894 [0.863, 0.919]
#> Prevalence human=0.291 judge=0.324
```

The audit contains 190 human positive and 464 human negative cases,
close to the expected counts from Step 1. Agreement is 0.884.
Sensitivity is estimated at 0.858 with Wilson interval \[0.801, 0.9\],
and specificity at 0.894 \[0.863, 0.919\]. Your numbers will differ; the
interval, not the point estimate, is the result to report.

One caution on kappa. Its interval uses an approximate standard error
that ignores the sampling variability of the chance agreement term and
can understate the true uncertainty. Treat it as approximate, and always
report sensitivity, specificity, and prevalence alongside kappa. At
extreme prevalence, agreement can be high while kappa is much lower,
because chance agreement is already high. This is why the audit design
in Step 1 targets sensitivity and specificity directly.

## Step 3: correct the headline rate

Now suppose the judge labels a separate main sample of 2000 items, and
you want the true prevalence in that sample, corrected for the judge
error measured in the audit. The Rogan-Gladen correction is

adjusted = (apparent + specificity - 1) / (sensitivity + specificity -
1)

where apparent is the share of the main sample the judge calls positive.
[`judge_adjust()`](https://pchi1606.github.io/judgeaudit/reference/judge_adjust.md)
also propagates uncertainty from all three inputs by the delta method:
the apparent prevalence from the main sample size, and sensitivity and
specificity from the audit counts of positive and negative cases.

``` r

set.seed(43)
truth_main <- rbinom(2000, 1, 0.30)
judge_main <- rbinom(2000, 1, ifelse(truth_main == 1, 0.85, 0.10))
apparent <- mean(judge_main)
apparent
#> [1] 0.3275
adj <- judge_adjust(apparent = apparent,
                    sensitivity = a$sensitivity$estimate,
                    specificity = a$specificity$estimate,
                    n_main = 2000,
                    n_audit_pos = sum(human),
                    n_audit_neg = sum(1 - human))
adj
#> judgeaudit Rogan-Gladen adjustment
#> Adjusted prevalence=0.295 [0.252, 0.338]
#> Note: Delta method CI; audit and main samples assumed independent. Adjusted estimate truncated to [0,1] in $adjusted; $adjusted_raw is untruncated; CI bounds clamped to [0,1].
```

The judge called 32.8 percent of the main sample positive. After
correction, the estimated true prevalence is 0.295 with interval
\[0.252, 0.338\]. In this simulation the true main sample prevalence was
0.302, inside the interval. In real use you do not know the truth; the
interval is the statement you can defend.

Three input choices matter:

- Pass the audit estimates and the actual audit counts, as above.
  Passing the design assumptions (0.85 and 0.90) or the required counts
  from Step 1 instead of the realised audit values gives an interval for
  a hypothetical audit, not for the audit you ran.
- The audit and the main sample are assumed independent. If the audit is
  a subsample of the main sample, that assumption is violated and the
  interval will be wrong. The function warns when the audit counts sum
  to more than `n_main`, but a subsample audit smaller than the main
  sample cannot be detected from the counts alone. Keep the audit
  separate, or treat the interval as approximate and say so.
- If you omit `n_audit_pos` or `n_audit_neg`, the corresponding rate is
  treated as fixed and the interval is too narrow. Supply both counts.

When sensitivity plus specificity is at or below 1, the judge carries no
information about the true label and the correction is not identified.
The function warns and returns `valid = FALSE` with `NA` instead of a
number.

## Reporting the audit

A complete report states, at minimum: the audit size and how items were
sampled; the numbers of human positive and negative cases; sensitivity
and specificity with intervals; agreement and kappa with its interval,
labelled approximate; the apparent prevalence and main sample size; the
adjusted prevalence with its interval; and whether the audit was
independent of the main sample. For example, using the simulated numbers
above:

> We audited the judge on 654 items sampled at random (190 human
> positive, 464 human negative). Sensitivity was 0.858 \[0.801, 0.9\]
> and specificity was 0.894 \[0.863, 0.919\] (Wilson intervals).
> Agreement was 0.884 and Cohen’s kappa was 0.727 \[0.67, 0.785\]
> (approximate interval). In an independent main sample of 2000 items
> the judge positive rate was 0.328; the Rogan-Gladen adjusted
> prevalence was 0.295 \[0.252, 0.338\], with uncertainty propagated
> from the main sample and the audit.

## Honest limits

- Binary labels only. Multiclass and ordinal scores, subgroup or
  stratified audits, and clustered sampling are not supported in this
  version. If items are clustered, the intervals will be too narrow
  because they assume independent items.
- Human labels are treated as gold. If the humans disagree with each
  other, that error is outside this package.
- The error rates are assumed to carry over from the audit to the main
  sample. If the main sample has a different case mix, a different judge
  version, or a different prompt, the correction can be biased. Audit
  items should be sampled from the same population the correction is
  applied to.
- Design uses the normal approximation; analysis reports Wilson
  intervals. Achieved widths can differ slightly from targets.
- The kappa design target and the kappa interval are both approximate,
  as described above.
- The adjusted interval is a delta method interval. It can undercover
  when the true prevalence is near 0 or 1, or when sensitivity plus
  specificity is close to 1.
- Validation so far covers one well behaved scenario: prevalence 0.30,
  sensitivity 0.85, specificity 0.90, main sample 2000, audit 654, 1000
  simulation repetitions. In the maintainer’s pre-release simulations,
  coverage of the adjusted interval was 0.952 in both a stratified arm
  (audit cell sizes fixed at the design expectations) and an
  unstratified arm (audit drawn as one random sample), against a
  pre-stated bar of 0.93 to 0.97, and mean sensitivity interval width
  was 0.0989 (stratified) and 0.0992 (unstratified) against the 0.100
  target. The simulation scripts are not shipped with the installed
  package. Coverage near prevalence 0 or 1, at small audit sizes, or
  with sensitivity plus specificity close to 1 is not validated.

## References

Cohen, J. (1960). A coefficient of agreement for nominal scales.
*Educational and Psychological Measurement*, 20(1), 37 to 46.

Rogan, W. J. and Gladen, B. (1978). Estimating prevalence from the
results of a screening test. *American Journal of Epidemiology*, 107(1),
71 to 76.

Wilson, E. B. (1927). Probable inference, the law of succession, and
statistical inference. *Journal of the American Statistical
Association*, 22(158), 209 to 212.
