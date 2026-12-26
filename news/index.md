# Changelog

## judgeaudit 0.1.1

- Ceiling snap tolerance is 1e-12 relative capped at 0.0001, applies
  only to a quotient a hair above a whole number, and counts are at
  least 1, so a real fraction below a whole number still rounds up; the
  low expected count warning uses unrounded averages and names no false
  cause; `kappa_undefined` is documented in the help page.

- Design ceilings no longer add one label when a quotient is
  mathematically whole but evaluates slightly above the integer
  (prevalence 0.9 now gives total 1390, not 1391). Print methods show a
  missing design table or assumptions as `NA`; a kappa estimate replaced
  by `NA` on a normal audit no longer prints the chance agreement reason
  (the genuine undefined case is recorded in `kappa_undefined`). Design
  assumptions print prevalence and `conf_level` in shortest round trip
  form. The `Se + Sp` warning now names only the case that occurred. The
  validation script takes its sensitivity width from the shipped
  [`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md)
  Wilson interval instead of a copied formula.

- Print methods now show a component replaced by `NA` or `NULL` (kappa,
  sensitivity, specificity, confusion) as `NA` instead of erroring, and
  a missing or malformed kappa no longer prints the chance agreement
  reason, which is stated only for a genuine undefined kappa. Confusion
  counts and the audit size warning print in full, never in scientific
  notation.
  [`judge_design()`](https://pchi1606.github.io/judgeaudit/reference/judge_design.md)
  assumptions print the exact `conf_level` (0.999 no longer prints as
  1.00). Integer audit counts no longer overflow in the size check. A
  factor with reversed `0`/`1` (or `FALSE`/`TRUE`) levels paired with
  numeric or logical labels is an error instead of a silent inversion,
  and a factor with `NA` as a level is a missing label error. The
  `Se + Sp <= 1` wording now distinguishes equality (uninformative, not
  identified) from below 1 (worse than chance; adjustment refused as
  policy until the judge is relabeled or fixed). The adjusted interval’s
  target is stated as the population prevalence that generated the main
  sample, not the realized sample prevalence, in the help page,
  vignette, README, and validation script; the 952 of 1000 figure is
  population coverage.

- No function signatures changed. This release adds a vignette, corrects
  warning and error wording and the help pages, updates package
  metadata, citation handling, and links, and aligns spelling with the
  declared en-US language, as described below.

- [`judge_adjust()`](https://pchi1606.github.io/judgeaudit/reference/judge_adjust.md):
  the overlap warning and help page no longer claim the interval is
  typically too narrow when the audit overlaps the main sample. Overlap
  ignores the covariance between the inputs, so the interval need not
  have its stated coverage. The vignette states the same. Help pages
  also state that boundary rates 0 and 1 and `NA` rates are errors in
  [`judge_adjust()`](https://pchi1606.github.io/judgeaudit/reference/judge_adjust.md),
  including a sensitivity or specificity estimate of `NA`, 0, or 1
  passed on from
  [`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md).
  Each omitted audit count fixes only its corresponding rate: omitting
  `n_audit_pos` sets the sensitivity variance term to zero, and omitting
  `n_audit_neg` sets the specificity variance term to zero.

- [`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md):
  help pages state when kappa is `NA`: only when every human and judge
  label is in the same single class, so chance agreement is 1.

- [`judge_adjust()`](https://pchi1606.github.io/judgeaudit/reference/judge_adjust.md):
  corrected the rationale for the warning issued when
  `n_audit_pos + n_audit_neg` exceeds `n_main`. A separate audit can
  legitimately be larger than the main sample. The warning is now
  described, in the message, the help page, and the vignette, as only a
  size plausibility check that does not detect overlap: independence
  must hold by design whether or not the warning fires, because overlap
  with the main sample, not audit size, is what would violate the
  independence assumption.

- [`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md):
  the missing label error message is clarified. Help pages now state
  which components are `NA` and when, for all three functions.

- DESCRIPTION now declares `Imports: stats`, the only package the code
  uses, through [`stats::qnorm()`](https://rdrr.io/r/stats/Normal.html).

- README and vignette validation numbers now label the fixed count and
  random sample arms and report coverage as a count, 952 of 1000
  repetitions in each arm, instead of a four decimal rate. The
  simulation script now ships with the package under `inst/scripts/`.
  The README and help page examples pass the expected audit counts for
  the designed total and state that real use takes the realized counts,
  not the design’s required counts. Vignette links now include the CRAN
  DOI.

- DESCRIPTION: removed the single quotes around LLM as judge in the
  Description field, per CRAN policy that single quotes in the title and
  description are reserved for package, software and API names.

- `inst/CITATION` now takes the version from the installed package
  metadata instead of a fixed version string, so
  `citation("judgeaudit")` stays correct across releases. The year comes
  from the CRAN publication date or a DESCRIPTION Date when present, and
  otherwise falls back to 2026, the year of the first CRAN release,
  instead of drifting with the current year.

- README updated for the CRAN release: CRAN status badge,
  `install.packages("judgeaudit")` installation, and a citation section.
  A pkgdown site configuration (`_pkgdown.yml`) is added to the source
  repository; it is excluded from the built package via `.Rbuildignore`.

- Added a vignette, “Auditing an AI judge end to end”
  ([`vignette("judgeaudit")`](https://pchi1606.github.io/judgeaudit/articles/judgeaudit.md)),
  covering the full design, audit, and adjustment workflow on simulated
  data.

- Added a link to the documentation site
  (<https://pchi1606.github.io/judgeaudit>) in README, the vignette, and
  the pkgdown configuration. No demo link is shipped: a demo URL could
  not be verified as a working application when checked, so no demo URL
  appears in DESCRIPTION, README, the vignette, the help pages, or the
  pkgdown configuration.

- Input guards: count arguments must be positive whole numbers of at
  most 1e12 (missing, negative, non-integer, and larger counts are
  errors);
  [`judge_design()`](https://pchi1606.github.io/judgeaudit/reference/judge_design.md)
  errors instead of returning a design whose required count exceeds
  1e12, and `conf_level` must lie strictly between 0 and 1 in all three
  functions. Print methods show a missing or `NA` component as `NA`
  (including sensitivity or specificity when the corresponding human
  class is absent, with prevalence still printed) and print large
  required counts in full, never in scientific notation, including in
  the design table. \# judgeaudit 0.1.0

- First CRAN release. Maintainer email <prabhu.evals@gmail.com> and
  ORCID recorded in <Authors@R>.

## judgeaudit 0.0.1

- Initial version (not released).
- [`judge_design()`](https://pchi1606.github.io/judgeaudit/reference/judge_design.md):
  audit sample size planning for target CI widths on sensitivity /
  specificity (kappa target labeled approximate).
- [`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md):
  agreement analysis: Cohen’s kappa, Wilson CIs for sensitivity /
  specificity, kappa paradox warning.
- [`judge_adjust()`](https://pchi1606.github.io/judgeaudit/reference/judge_adjust.md):
  Rogan-Gladen adjusted prevalence for misclassification with delta
  method CI.
- Validation and interval fixes: `target_kappa_halfwidth` is now
  validated as a single non-missing number; kappa CI clamped to \[-1,
  1\] with the SE approximation documented as potentially understating
  uncertainty; Rogan-Gladen CI bounds clamped to \[0, 1\] and both note
  branches state the truncation, clamping, and independence assumption;
  count arguments require whole numbers;
  [`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md)
  warns when a class is absent (sensitivity/specificity undefined) and
  its print method handles NA kappa explicitly; the kappa paradox check
  now considers both margins; validation gains a random sample arm
  matching the sampling model
  [`judge_design()`](https://pchi1606.github.io/judgeaudit/reference/judge_design.md)
  plans for; edge case and print method tests added.
- <Authors@R> metadata, testthat edition 3 test layout, S3 print methods
  registered for all three result classes, shared internal validation
  helpers, references on all help pages, and `inst/CITATION`. No
  statistical behavior changed for valid inputs;
  [`judge_audit()`](https://pchi1606.github.io/judgeaudit/reference/judge_audit.md)
  now validates `conf_level` like the other two functions (invalid
  values error instead of producing a meaningless interval).
