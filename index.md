# judgeaudit

Design and analysis of human gold standard audits of an AI judge.

Links: [CRAN](https://cran.r-project.org/web/packages/judgeaudit/) ·
[DOI](https://doi.org/10.32614/CRAN.package.judgeaudit) ·
[Source](https://github.com/pchi1606/judgeaudit) ·
[Issues](https://github.com/pchi1606/judgeaudit/issues) ·
[Documentation](https://pchi1606.github.io/judgeaudit/) · [Live
demo](https://judgeaudit-demo.streamlit.app/)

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
  labelled approximate.
- [`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md):
  confusion matrix, agreement, Cohen kappa with interval, sensitivity
  and specificity with Wilson intervals, and a kappa paradox warning at
  extreme prevalence.
- [`judge_adjust()`](https://pchi1606.github.io/judgeaudit/reference/judge_adjust.md):
  Rogan-Gladen adjusted prevalence with a delta method interval. Returns
  valid = FALSE with NA when sensitivity plus specificity is at or below
  1.

## Installation

``` r

install.packages("judgeaudit")
```

## Usage

``` r

library(judgeaudit)
d <- judge_design(0.85, 0.90, prevalence = 0.30,
                  halfwidth_se = 0.05, halfwidth_sp = 0.05)
d$total_n  # 654
adj <- judge_adjust(0.325, 0.85, 0.90, n_main = 2000,
                    n_audit_pos = 196, n_audit_neg = 139)
adj$adjusted  # 0.300
```

## Validation and limits

Simulation validation, 1000 reps, prevalence 0.30, sensitivity 0.85,
specificity 0.90, main sample 2000, audit 654: adjusted interval
coverage 0.9520 against a pre stated bar of 0.93 to 0.97; mean
sensitivity interval width 0.0989 against a 0.100 target. Coverage near
prevalence 0 or 1, at small audit sizes, or with sensitivity plus
specificity close to 1 is not validated.

## License

MIT. See LICENSE.
