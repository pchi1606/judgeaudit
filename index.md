# judgeaudit

[![CRAN
status](https://www.r-pkg.org/badges/version/judgeaudit)](https://CRAN.R-project.org/package=judgeaudit)
[![CRAN
downloads](https://cranlogs.r-pkg.org/badges/judgeaudit)](https://CRAN.R-project.org/package=judgeaudit)

Design and analysis of human gold standard audits of an AI judge.

Links: [Documentation](https://pchi1606.github.io/judgeaudit) ·
[CRAN](https://CRAN.R-project.org/package=judgeaudit) ·
[DOI](https://doi.org/10.32614/CRAN.package.judgeaudit) ·
[Source](https://github.com/pchi1606/judgeaudit) ·
[Issues](https://github.com/pchi1606/judgeaudit/issues)

## What it does

An AI judge labels at scale. A human checks a sample. judgeaudit sizes
that human check, measures agreement with intervals, and corrects the
headline prevalence for judge error. It never calls a language model,
uses no network, and needs no API keys. It works offline on labels you
already have, in base R.

## Main features

- [`judge_design()`](https://pchi1606.github.io/judgeaudit/reference/judge_design.md):
  required positives, negatives, and total audit size for target
  interval widths on sensitivity and specificity. The kappa target is
  labeled approximate.
- [`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md):
  confusion matrix, agreement, Cohen’s kappa with interval, sensitivity
  and specificity with Wilson intervals, and a kappa paradox warning at
  extreme prevalence.
- [`judge_adjust()`](https://pchi1606.github.io/judgeaudit/reference/judge_adjust.md):
  Rogan-Gladen adjusted prevalence with a delta method interval. Returns
  `valid = FALSE` with `NA` when sensitivity plus specificity is at or
  below 1.

## Installation

Install the released version from CRAN:

``` r

install.packages("judgeaudit")
```

## Usage

``` r

library(judgeaudit)
d <- judge_design(0.85, 0.90, prevalence = 0.30,
                  halfwidth_se = 0.05, halfwidth_sp = 0.05)
d$total_n  # 654
h <- c(1, 1, 0, 0, 1, 0, 1, 0, 0, 1)
j <- c(1, 0, 0, 0, 1, 0, 1, 1, 0, 1)
a <- judge_audit(h, j)  # kappa, sensitivity, specificity with CIs
adj <- judge_adjust(0.325, 0.85, 0.90, n_main = 2000,
                    n_audit_pos = 197, n_audit_neg = 457)
adj$adjusted  # 0.300
```

The audit counts 197 / 457 in the last call are the expected positives /
negatives (`d$expected_pos` / `d$expected_neg`; positives rounded up
from the 196.2 average, negatives the remainder against a 457.8 average)
in an audit of the required total 654, used here only to show the call
shape. In real use, pass the realized audit counts, not the design’s
required or expected counts.

For the full design, audit, and adjustment workflow, see
[`vignette("judgeaudit")`](https://pchi1606.github.io/judgeaudit/articles/judgeaudit.md)
or the [documentation site](https://pchi1606.github.io/judgeaudit).

## Validation and limits

Simulation validation, 1000 reps, prevalence 0.30, sensitivity 0.85,
specificity 0.90, main sample 2000, audit 654: the adjusted interval
covered the population prevalence 0.30 that generated each main sample
(not the realized prevalence in that sample) in 952 of 1000 reps (95.2
percent) in both the fixed count arm (audit positive and negative counts
fixed at the design expectations) and the random sample arm (audit drawn
as one random sample); mean sensitivity interval width was about 0.099
in both arms, against a 0.100 target. The simulation script ships with
the package at
`system.file("scripts", "validation-simulation.R", package = "judgeaudit")`.
Coverage near prevalence 0 or 1, at small audit sizes, or with
sensitivity plus specificity close to 1 is not validated.

## Citation

To cite judgeaudit in publications, run:

``` r

citation("judgeaudit")
```

The citation is generated from the installed package version, so it
always matches the version you used.

## License

MIT + file LICENSE. The full MIT text is in LICENSE.md in the source
repository.
