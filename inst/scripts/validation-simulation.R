# Validation simulation for judgeaudit.
#
# Scenario: prevalence 0.30, sensitivity 0.85, specificity 0.90,
# main sample 2000, audit sized by judge_design() for half
# widths 0.05 on sensitivity and specificity (total 654).
# Two arms, 1000 repetitions each: fixed count (audit positive
# and negative counts fixed at the design expectations; not a
# stratified design) and random sample (audit drawn as one
# random sample of 654).
# Reports how often the judge_adjust() 95 percent interval
# covers the population prevalence 0.30 that generated each
# main sample (not the realized prevalence in that sample;
# the interval includes main sample sampling variance, so it
# is generally conservative for the realized sample value),
# and the mean Wilson interval
# width for sensitivity.
#
# Run with: Rscript validation-simulation.R
# Expected output with the seeds below: population coverage
# 952 of 1000
# in each arm; mean sensitivity width about 0.099 in each arm.

library(judgeaudit)

run_arm <- function(seed, fixed_counts, label) {
  set.seed(seed)
  reps <- 1000L
  true_prev <- 0.30
  true_se <- 0.85
  true_sp <- 0.90
  n_main <- 2000L
  des <- judge_design(true_se, true_sp, true_prev,
                      halfwidth_se = 0.05, halfwidth_sp = 0.05)
  covered <- logical(reps)
  widths <- rep(NA_real_, reps)
  for (r in seq_len(reps)) {
    if (fixed_counts) {
      n_pos <- des$expected_pos
      n_neg <- des$expected_neg
    } else {
      truth_a <- rbinom(des$total_n, 1, true_prev)
      n_pos <- sum(truth_a == 1)
      n_neg <- des$total_n - n_pos
    }
    tp <- rbinom(1, n_pos, true_se)
    tn <- rbinom(1, n_neg, true_sp)
    se_hat <- tp / n_pos
    sp_hat <- tn / n_neg
    # Width from the shipped Wilson interval, not a copy of
    # its formula: human positives only, judge correct on tp.
    aud <- judge_audit(c(rep(1, n_pos), rep(0, 4)),
                       c(rep(1, tp), rep(0, n_pos - tp),
                         rep(0, 4)))
    widths[r] <- aud$sensitivity$upper - aud$sensitivity$lower
    truth <- rbinom(n_main, 1, true_prev)
    judge_lab <- ifelse(truth == 1, rbinom(n_main, 1, true_se),
                        rbinom(n_main, 1, 1 - true_sp))
    apparent <- mean(judge_lab)
    adj <- judge_adjust(apparent, se_hat, sp_hat, n_main = n_main,
                        n_audit_pos = n_pos, n_audit_neg = n_neg)
    covered[r] <- isTRUE(adj$valid) && adj$lower <= true_prev &&
      true_prev <= adj$upper
  }
  cat(sprintf(paste0("%s: coverage %d of %d (%.1f percent), ",
                     "mean sensitivity width %.3f\n"),
              label, sum(covered), reps, 100 * mean(covered),
              mean(widths, na.rm = TRUE)))
}

run_arm(20261123, TRUE, "fixed count")
run_arm(20261125, FALSE, "random sample")
