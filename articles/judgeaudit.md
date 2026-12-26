# Auditing an AI judge end to end

An AI judge, for example a large language model used as an annotator,
labels a large set of items. A human can check only a sample. judgeaudit
supports the three questions that follow:

1.  How many human labels are needed before the check means anything?
    ([`judge_design()`](https://pchi1606.github.io/judgeaudit/reference/judge_design.md))
2.  How well does the judge agree with the human labels, and how
    uncertain is that estimate?
    ([`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md))
3.  Given the judge error found in the audit, what is the corrected
    population prevalence?
    ([`judge_adjust()`](https://pchi1606.github.io/judgeaudit/reference/judge_adjust.md))

The package never calls a language model. It works offline on labels you
already have. Labels are binary: each item is positive (1) or negative
(0). Multiclass and ordinal rubric scores are not supported in this
version.

This vignette runs the full workflow on simulated data, so the numbers
below are produced by the code shown, except the validation figures in
the limits section, which come from the shipped simulation script named
there. The simulation assumes a true prevalence of 0.30, judge
sensitivity 0.85, and judge specificity 0.90. Sensitivity is the share
of truly positive items the judge calls positive. Specificity is the
share of truly negative items the judge calls negative.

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

Read the table row by row. The sensitivity target needs 196 human
positive cases. At 30 percent prevalence, a random sample needs 654
items to expect that many positives. The specificity target needs only
139 human negative cases, which the same sample covers easily, because
most items are negative. The required total is the larger of the two
totals implied by the targets.

Two counts are easy to confuse:

- Required counts (`d$n_pos` and `d$n_neg`) are the minimum numbers of
  positive and negative cases each target needs.
- Expected counts (`d$expected_pos` and `d$expected_neg`) are planning
  counts for a random sample of size `d$total_n` at the assumed
  prevalence, positives rounded up: 197 positives and 457 negatives here
  (the unrounded averages are 196.2 and 457.8).

The realized counts in your sample will vary around the expected counts.
If the realized count of positives falls short of the required count,
the sensitivity interval will tend to be wider than the target, though
the realized estimate also affects the Wilson interval width. Planning
uses the normal (Wald) approximation, while
[`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md)
reports Wilson score intervals, so the achieved interval width can
differ slightly from the target even when the counts land as expected.

Prevalence is the input that is hardest to pin down in advance, and it
drives the total. Holding the other inputs fixed:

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
to collect enough of them; the total also rises again at very high
prevalence, where negatives are rare. If you do not know the prevalence,
evaluate the design across the plausible range and size for the largest
total, or oversample likely positives and treat the design as stratified
(see the limits section: this version does not do stratified design or
analysis for you).

Targets can also be given as full interval widths with `width_se` and
`width_sp` instead of half widths. Give only one of the two forms per
target. A target for Cohen’s kappa is available through `kappa` and
`target_kappa_halfwidth`, but it is explicitly approximate: it treats
kappa roughly like a proportion and ignores the dependence of kappa’s
variance on prevalence and the marginal totals. Use it for rough
planning only, and prefer the sensitivity and specificity targets.

## Step 2: analyze the audit

Collect human gold labels and judge labels for the sampled items.
[`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md)
accepts numeric or logical 0/1 labels, or two level factors. For
factors, the second level is the positive class, and if both inputs are
factors they must have identical levels in the same order. Missing
labels are not supported: remove or impute them first, and record how
many you removed. At least 4 paired labels are required, and far more
are needed for useful intervals, which is what Step 1 sizes.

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
close to the expected counts from Step 1. The confusion matrix has human
labels in rows and judge labels in columns. Observed agreement is 0.884.
Sensitivity is estimated at 0.858 with Wilson interval \[0.801, 0.9\],
and specificity at 0.894 \[0.863, 0.919\]. The sensitivity interval
width is close to the 0.10 full width targeted in Step 1. Your numbers
will differ; the interval, not the point estimate, is the result to
report.

All components are available for further use:

``` r

a$confusion
#>      judge
#> human   0   1
#>     0 415  49
#>     1  27 163
a$kappa
#>    estimate         se     lower     upper
#> 1 0.7274223 0.02939399 0.6698111 0.7850335
a$sensitivity
#>    estimate     lower     upper
#> 1 0.8578947 0.8011404 0.9004639
a$specificity
#>    estimate     lower     upper
#> 1 0.8943966 0.8631219 0.9191944
c(prevalence_human = a$prevalence_human,
  prevalence_judge = a$prevalence_judge)
#> prevalence_human prevalence_judge 
#>        0.2905199        0.3241590
```

One caution on kappa. The kappa interval uses an approximate standard
error, `sqrt(po(1 - po) / (n(1 - pe)^2))`, which ignores the sampling
variability of the chance agreement term and can understate the true
uncertainty. The interval is a Wald interval on that standard error,
clamped to \[-1, 1\]. Treat it as approximate, and always report
sensitivity, specificity, and prevalence alongside kappa.

### The kappa paradox

At extreme prevalence, agreement can be high while kappa is much lower,
because chance agreement is already high. This constructed example has 5
percent prevalence:

``` r

human2 <- c(rep(1, 25), rep(0, 475))
judge2 <- c(rep(1, 20), rep(0, 5), rep(1, 28), rep(0, 447))
judge_audit(human2, judge2)
#> judgeaudit audit, n = 500 
#> Confusion (rows=human, cols=judge):
#>       judge 0 1
#> human 0 447 28
#> human 1 5 20
#> Agreement=0.934  Kappa=0.516 [0.357, 0.676]
#> Sensitivity=0.800 [0.609, 0.911]  Specificity=0.941 [0.916, 0.959]
#> Prevalence human=0.050 judge=0.096
#> WARNING: Kappa paradox likely: extreme prevalence with high observed agreement but much lower kappa. Report sensitivity/specificity and prevalence alongside kappa.
```

Agreement is 0.934 but kappa is 0.516, and the function flags the
paradox. The judge is not necessarily bad: sensitivity is 0.800 and
specificity is 0.941. The low kappa is driven by the skewed marginals.
This is why the audit design in Step 1 targets sensitivity and
specificity directly.

If one class is absent from the human labels, the corresponding rate is
undefined: the function warns and returns `NA` for that rate instead of
a number. Kappa itself is `NA` only in the narrower case where every
human and judge label is in the same single class, so chance agreement
is 1 and kappa is a 0/0 form. One constant margin alone gives kappa 0,
not `NA`.

## Step 3: correct the headline rate

Now suppose the judge labels a separate main sample of 2000 items, and
you want the true prevalence in the population that sample was drawn
from, corrected for the judge error measured in the audit. The interval
targets that population prevalence, not the realized prevalence in the
sample itself: its variance includes main sample sampling variation, so
read against the realized sample prevalence it is generally
conservative. The Rogan-Gladen correction is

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
\[0.252, 0.338\]. In this simulation the realized main sample prevalence
was 0.302, also inside the interval; the interval targets the population
prevalence 0.30 that generated the sample, not that realized value. In
real use you do not know the truth; the interval is the statement you
can defend.

Three input choices matter:

- Pass the audit estimates and the actual audit counts, as above.
  Passing the design assumptions (0.85 and 0.90) or the required counts
  from Step 1 instead of the realized audit values gives an interval for
  a hypothetical audit, not for the audit you ran.
- The audit and the main sample are assumed independent. If the audit is
  a subsample of the main sample, that assumption is violated and the
  interval need not have its stated coverage. The function warns when
  the audit counts sum to more than `n_main`, but that warning is only a
  size plausibility check and does not detect overlap: a separate audit
  can legitimately be larger than the main sample, and then the warning
  can be ignored, while a subsample audit at or below the main sample
  size, including one exactly equal to it, triggers no warning.
  Independence must hold by design whether or not the warning fires.
  Overlap, not size, is what violates independence, and it cannot be
  detected from the counts alone. With overlap the covariance between
  the inputs is ignored, so the interval need not have its stated
  coverage. Keep the audit separate.
- If you omit `n_audit_pos` or `n_audit_neg`, the corresponding rate is
  treated as fixed and the interval is too narrow. The output note says
  so. Supply both counts.

The three rates must lie strictly inside (0, 1). Boundary values 0 and 1
and `NA` are errors. That matters when chaining Step 2 into Step 3: if
the audit sensitivity or specificity estimate is `NA`, or exactly 0 or
1,
[`judge_adjust()`](https://pchi1606.github.io/judgeaudit/reference/judge_adjust.md)
errors instead of adjusting. Get a larger audit or supply a defensible
interior estimate; the function does not impute or smooth boundary
estimates for you.

When sensitivity plus specificity equals 1, the judge carries no
information about the true label and the correction is not identified.
Below 1 the judge is worse than chance: it can still carry information
and the formula is mathematically defined, but the correction’s sign
flips, so the judge must be relabeled or fixed first. As a policy the
function refuses both cases. It warns and returns `valid = FALSE` with
`NA` instead of a number:

``` r

bad <- judge_adjust(apparent = 0.30, sensitivity = 0.50,
                    specificity = 0.50, n_main = 2000)
#> Warning: Se + Sp = 1: the judge is uninformative and Rogan-Gladen adjustment is
#> not identified. Refusing to adjust.
bad$valid
#> [1] FALSE
bad$adjusted
#> [1] NA
```

The adjusted estimate is truncated to \[0, 1\] in `$adjusted`, with the
untruncated value in `$adjusted_raw`, and the interval bounds are
clamped to \[0, 1\]. A raw value outside \[0, 1\] is a signal that the
apparent prevalence and the audit error rates do not fit together, for
example because the judge behaves differently in the main sample than in
the audit.

## Reporting the audit

A complete report states, at minimum: the audit size and how items were
sampled; the numbers of human positive and negative cases; sensitivity
and specificity with intervals; agreement and kappa with its interval,
labeled approximate; the apparent prevalence and main sample size; the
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
  version. If items are clustered (for example several items per
  document), the intervals will be too narrow because they assume
  independent items.
- Human labels are treated as gold. If the humans disagree with each
  other, that error is outside this package, and the audit measures
  agreement with those humans, not with an error free truth.
- The error rates are assumed to carry over from the audit to the main
  sample. If the main sample has a different case mix, a different judge
  version, or a different prompt, sensitivity and specificity may differ
  there and the correction can be biased. Audit items should be sampled
  from the same population the correction is applied to.
- Design uses the normal approximation; analysis reports Wilson
  intervals for sensitivity and specificity. Achieved widths can differ
  slightly from targets.
- The kappa design target and the kappa interval are both approximate,
  as described above.
- The adjusted interval is a delta method interval. Like all such
  intervals it can undercover when the true prevalence is near 0 or 1,
  or when sensitivity plus specificity is close to 1.
- Validation covers one well behaved scenario: prevalence 0.30,
  sensitivity 0.85, specificity 0.90, main sample 2000, audit 654, 1000
  simulation repetitions. The adjusted interval covered the population
  prevalence (0.30, the value that generated each main sample, not the
  realized prevalence in that sample) in 952 of 1000 repetitions (95.2
  percent) in both a fixed count arm (audit positive and negative counts
  fixed at the design expectations; not a stratified design) and a
  random sample arm (audit drawn as one random sample), and mean
  sensitivity interval width was about 0.099 in both arms against the
  0.100 target. The simulation script ships with the package at
  `system.file("scripts", "validation-simulation.R", package = "judgeaudit")`.
  Coverage near prevalence 0 or 1, at small audit sizes, or with
  sensitivity plus specificity close to 1 is not validated.

## Links

- Documentation: <https://pchi1606.github.io/judgeaudit>
- CRAN: <https://CRAN.R-project.org/package=judgeaudit>
- DOI: <https://doi.org/10.32614/CRAN.package.judgeaudit>
- Source: <https://github.com/pchi1606/judgeaudit>
- Issues: <https://github.com/pchi1606/judgeaudit/issues>

## References

Cohen, J. (1960). A coefficient of agreement for nominal scales.
*Educational and Psychological Measurement*, 20(1), 37 to 46.

Rogan, W. J. and Gladen, B. (1978). Estimating prevalence from the
results of a screening test. *American Journal of Epidemiology*, 107(1),
71 to 76.

Wilson, E. B. (1927). Probable inference, the law of succession, and
statistical inference. *Journal of the American Statistical
Association*, 22(158), 209 to 212.
