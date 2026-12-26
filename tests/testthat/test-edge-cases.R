# Edge cases and print methods.

test_that("design rejects NA or vector target_kappa_halfwidth cleanly", {
  expect_error(judge_design(0.85, 0.90, 0.30, kappa = 0.7,
                            target_kappa_halfwidth = NA_real_),
               "single number")
  expect_error(judge_design(0.85, 0.90, 0.30, kappa = 0.7,
                            target_kappa_halfwidth = c(0.05, 0.05)),
               "single number")
  expect_error(judge_design(0.85, 0.90, 0.30, kappa = 0.7,
                            target_kappa_halfwidth = "wide"),
               "single number")
})

test_that("design assumptions name the Wald versus Wilson width caveat", {
  d1 <- judge_design(0.85, 0.90, 0.30,
                     halfwidth_se = 0.05, halfwidth_sp = 0.05)
  expect_true(any(grepl("Wilson", d1$assumptions)))
})

test_that("design warns when an expected class count is below 1", {
  d_small <- judge_design(0.85, 0.90, 0.99, halfwidth_se = 0.40)
  expect_equal(d_small$expected_neg, 0)
  expect_true(any(grepl("expected count of one class is below 1",
                        d_small$assumptions)))
})

test_that("kappa CI is clamped to [-1, 1]", {
  h <- rep(c(1, 0), each = 50)
  j <- h
  j[1] <- 0 # one disagreement: raw Wald upper exceeds 1
  a <- judge_audit(h, j)
  expect_lte(a$kappa$upper, 1)
  expect_equal(a$kappa$upper, 1)
  expect_gte(a$kappa$lower, -1)
})

test_that("absent class warns and yields NA sensitivity", {
  expect_warning(a0 <- judge_audit(rep(0, 20), rep(0, 20)),
                 "sensitivity is undefined")
  expect_true(is.na(a0$sensitivity$estimate))
  expect_true(is.na(a0$kappa$estimate))
})

test_that("print.judge_audit handles NA kappa explicitly", {
  a0 <- suppressWarnings(judge_audit(rep(0, 20), rep(0, 20)))
  out <- capture.output(print(a0))
  expect_true(any(grepl("Kappa=NA \\(undefined", out)))
})

test_that("paradox check also fires on extreme judge prevalence", {
  # The paradox requires high agreement (po >= 0.8). This case
  # has extreme judge prevalence (0.09) with nonextreme human
  # prevalence (0.25) at agreement 0.84.
  h <- c(rep(1, 250), rep(0, 750))
  j <- rep(0, 1000)
  j[1:90] <- 1 # TP = 90, judge prevalence 0.09
  a <- judge_audit(h, j)
  expect_gte(a$agreement, 0.8)
  expect_true(a$kappa_paradox_warning)
})

test_that("audit accepts logical input", {
  h <- rep(c(TRUE, FALSE), each = 10)
  a <- judge_audit(h, h)
  expect_equal(a$agreement, 1)
})

test_that("adjust rejects non-integer counts", {
  expect_error(judge_adjust(0.325, 0.85, 0.90, n_main = 2000,
                            n_audit_pos = 196.5),
               "whole number")
  expect_error(judge_adjust(0.325, 0.85, 0.90, n_main = 2000.5),
               "whole number")
})

test_that("adjust CI bounds are clamped to [0, 1]", {
  lo <- judge_adjust(apparent = 0.02, sensitivity = 0.60,
                     specificity = 0.60, n_main = 100,
                     n_audit_pos = 20, n_audit_neg = 20)
  expect_true(lo$valid)
  expect_equal(lo$adjusted, 0)
  expect_gte(lo$lower, 0)
  hi <- judge_adjust(apparent = 0.98, sensitivity = 0.60,
                     specificity = 0.60, n_main = 100,
                     n_audit_pos = 20, n_audit_neg = 20)
  expect_equal(hi$adjusted, 1)
  expect_lte(hi$upper, 1)
})

test_that("adjust with NULL audit counts notes fixed Se/Sp and clamping", {
  adj <- judge_adjust(0.325, 0.85, 0.90, n_main = 2000)
  expect_true(adj$valid)
  expect_true(grepl("treated as fixed", adj$note))
  expect_true(grepl("clamped to \\[0,1\\]", adj$note))
})

test_that("print methods produce their headers", {
  d1 <- judge_design(0.85, 0.90, 0.30,
                     halfwidth_se = 0.05, halfwidth_sp = 0.05)
  expect_true(any(grepl("Required total audit n",
                        capture.output(print(d1)))))
  h <- rep(c(1, 0), each = 50)
  expect_true(any(grepl("judgeaudit audit",
                        capture.output(print(judge_audit(h, h))))))
  adj <- judge_adjust(0.325, 0.85, 0.90, n_main = 2000,
                      n_audit_pos = 196, n_audit_neg = 139)
  expect_true(any(grepl("Adjusted prevalence",
                        capture.output(print(adj)))))
})

test_that("count guards reject NA, negative, fractional, over cap", {
  expect_error(judge_adjust(0.35, 0.85, 0.90, n_main = NA_real_),
               "1e12")
  expect_error(judge_adjust(0.35, 0.85, 0.90, n_main = -5), "1e12")
  expect_error(judge_adjust(0.35, 0.85, 0.90, n_main = 2000,
                            n_audit_pos = 10.5), "1e12")
  expect_error(judge_adjust(0.35, 0.85, 0.90, n_main = 1e12 + 1),
               "1e12")
  expect_error(judge_adjust(0.35, 0.85, 0.90, n_main = 2000,
                            n_audit_neg = Inf), "1e12")
})

test_that("design caps required counts and validates alpha range", {
  expect_error(judge_design(0.85, 0.90, 0.30,
                            halfwidth_se = 1e-7), "1e12")
  expect_error(judge_design(0.85, 0.90, 1e-12,
                            halfwidth_se = 0.05), "1e12")
  for (bad in list(0, 1, NA_real_, Inf, -0.1, 1.1)) {
    expect_error(judge_design(0.85, 0.90, 0.30,
                              halfwidth_se = 0.05,
                              conf_level = bad), "conf_level")
    expect_error(judge_audit(c(1, 0, 1, 0), c(1, 0, 0, 0),
                             conf_level = bad), "conf_level")
    expect_error(judge_adjust(0.35, 0.85, 0.90, n_main = 2000,
                              conf_level = bad), "conf_level")
  }
})

test_that("print guards NA and NULL components, full large counts", {
  adj <- judge_adjust(0.35, 0.85, 0.90, n_main = 2000)
  adj$adjusted <- NULL
  out <- capture.output(print(adj))
  expect_true(any(grepl("Adjusted prevalence=NA", out, fixed = TRUE)))
  adj$note <- NULL
  out <- capture.output(print(adj))
  expect_true(any(grepl("Note: NA", out, fixed = TRUE)))
  h <- rep(0, 20)
  j <- rep(c(0, 1), each = 10)
  out <- capture.output(print(suppressWarnings(judge_audit(h, j))))
  expect_true(any(grepl("Sensitivity=NA", out, fixed = TRUE)))
  expect_true(any(grepl("Prevalence human=0.000 judge=0.500", out,
                        fixed = TRUE)))
  d <- judge_design(0.5, 0.5, 0.5, halfwidth_se = 0.00005)
  out <- capture.output(print(d))
  expect_false(any(grepl("e+", out, fixed = TRUE)))
  expect_true(any(grepl("Required total audit n: [0-9,]+", out)))
})

test_that("design print never uses scientific notation for counts", {
  d <- judge_design(0.5, 0.5, prevalence = 0.5,
                    halfwidth_se = 0.001, halfwidth_sp = 0.001)
  out <- paste(capture.output(print(d)), collapse = "\n")
  expect_false(grepl("[0-9]e[+-][0-9]", out))
  expect_true(grepl("Required total audit n:", out, fixed = TRUE))
})

test_that("print shows NA or NULL components as NA, no false kappa reason", {
  h <- rep(c(1, 0), each = 10)
  a <- judge_audit(h, h)
  a$kappa <- NA
  out <- capture.output(print(a))
  expect_true(any(grepl("Kappa=NA (missing or malformed", out,
                        fixed = TRUE)))
  expect_false(any(grepl("chance agreement is 1", out,
                         fixed = TRUE)))
  a$kappa <- NULL
  a$sensitivity <- NA
  a$specificity <- NA
  a$confusion <- NULL
  out <- capture.output(print(a))
  expect_true(any(grepl("^NA$", out)))
  expect_true(any(grepl("Sensitivity=NA", out, fixed = TRUE)))
  expect_true(any(grepl("Specificity=NA", out, fixed = TRUE)))
})

test_that("confusion and warning counts never use scientific notation", {
  h <- c(rep(1, 100000), rep(0, 10))
  out <- capture.output(print(judge_audit(h, h)))
  expect_false(any(grepl("1e+05", out, fixed = TRUE)))
  expect_true(any(grepl("100,000", out, fixed = TRUE)))
  expect_warning(
    judge_adjust(0.35, 0.85, 0.90, n_main = 100000,
                 n_audit_pos = 60000, n_audit_neg = 60000),
    "120,000.*exceeds n_main \\(100,000\\)")
})

test_that("design assumptions print exact conf_level", {
  d <- judge_design(0.85, 0.90, 0.30, halfwidth_se = 0.05,
                    conf_level = 0.999)
  expect_true(any(grepl("conf_level=0.999", d$assumptions,
                        fixed = TRUE)))
  expect_false(any(grepl("conf_level=1.00", d$assumptions,
                         fixed = TRUE)))
})

test_that("integer audit counts do not overflow the size check", {
  expect_warning(
    judge_adjust(0.35, 0.85, 0.90, n_main = 2147483647L,
                 n_audit_pos = 2000000000L,
                 n_audit_neg = 2000000000L),
    "exceeds n_main")
})

test_that("reversed factor levels with numeric labels error", {
  h <- rep(c(1, 0), each = 10)
  expect_error(
    judge_audit(factor(h, levels = c(1, 0)), h),
    "silently invert")
  expect_error(
    judge_audit(h, factor(h, levels = c(1, 0))),
    "silently invert")
  expect_error(
    judge_audit(factor(h == 1, levels = c(TRUE, FALSE)), h == 1),
    "silently invert")
  ok <- judge_audit(factor(h, levels = c(0, 1)), h)
  expect_equal(ok$agreement, 1)
})

test_that("factor with NA as a level is a missing label error", {
  h <- factor(c("0", NA, "0", NA), levels = c("0", NA),
              exclude = NULL)
  expect_error(judge_audit(h, c(0, 1, 1, 0)), "NA as a level")
})

test_that("Se + Sp below 1 wording distinguishes worse than chance", {
  expect_warning(
    adj <- judge_adjust(0.30, 0.40, 0.50, n_main = 2000),
    "worse than chance")
  msgs <- character()
  withCallingHandlers(
    judge_adjust(0.30, 0.40, 0.50, n_main = 2000),
    warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  expect_true(any(grepl("worse than chance", msgs, fixed = TRUE)))
  expect_false(any(grepl("uninformative", msgs, fixed = TRUE)))
  expect_false(adj$valid)
  expect_warning(
    judge_adjust(0.30, 0.50, 0.50, n_main = 2000),
    "uninformative")
})

test_that("design ceiling does not add a label on whole quotients", {
  expect_equal(judge_design(0.85, 0.90, 0.9, halfwidth_se = 0.05,
                            halfwidth_sp = 0.05)$total_n, 1390)
  expect_equal(judge_design(0.85, 0.90, 0.8, halfwidth_se = 0.05,
                            halfwidth_sp = 0.05)$total_n, 695)
  d <- judge_design(0.85, 0.90, 0.07, halfwidth_se = 0.05,
                    halfwidth_sp = 0.05)
  expect_equal(d$expected_pos, 196)
})

test_that("design print shows missing table and assumptions as NA", {
  d <- judge_design(0.85, 0.90, 0.30, halfwidth_se = 0.05)
  d$table <- NULL
  d$assumptions <- NULL
  out <- capture.output(print(d))
  expect_true(any(out == "NA"))
  expect_true(any(grepl("- NA", out, fixed = TRUE)))
  expect_false(any(grepl("NULL", out, fixed = TRUE)))
})

test_that("kappa replaced by NA prints no chance agreement reason", {
  h <- rep(c(1, 0), each = 10)
  a <- judge_audit(h, h)
  expect_false(a$kappa_undefined)
  a$kappa$estimate <- NA_real_
  out <- paste(capture.output(print(a)), collapse = "\n")
  expect_false(grepl("chance agreement is 1", out, fixed = TRUE))
  b <- judge_audit(rep(0, 10), rep(0, 10))
  expect_true(b$kappa_undefined)
  out <- paste(capture.output(print(b)), collapse = "\n")
  expect_true(grepl("chance agreement is 1", out, fixed = TRUE))
})

test_that("design assumptions print prevalence and conf_level exactly", {
  d <- judge_design(0.85, 0.90, 0.0004, halfwidth_sp = 0.05,
                    conf_level = 0.99999999999)
  out <- paste(d$assumptions, collapse = "\n")
  expect_true(grepl("prevalence=0.0004", out, fixed = TRUE))
  expect_true(grepl("conf_level=0.99999999999", out, fixed = TRUE))
})

test_that("design print groups counts of 100000 or more", {
  d <- judge_design(0.5, 0.5, prevalence = 0.5,
                    halfwidth_se = 0.0031, halfwidth_sp = 0.0031)
  expect_gte(d$total_n, 100000)
  out <- paste(capture.output(print(d)), collapse = "\n")
  expect_false(grepl("[0-9]e[+-][0-9]", out))
  expect_true(grepl("Required total audit n: [0-9]{3},[0-9]{3}",
                    out))
})

test_that("design warns for rare positives and kappa only designs", {
  d <- judge_design(0.85, 0.90, 0.0004, halfwidth_sp = 0.05)
  expect_true(any(grepl("expected count of one class is below 1",
                        d$assumptions, fixed = TRUE)))
  d2 <- judge_design(0.85, 0.90, 0.99, kappa = 0.7,
                     target_kappa_halfwidth = 0.40)
  expect_true(any(grepl("below 1", d2$assumptions, fixed = TRUE)))
  expect_false(any(grepl("driven entirely", d2$assumptions,
                         fixed = TRUE)))
})

test_that("design ceiling and warning tolerate prevalence near 1", {
  d <- judge_design(0.85, 0.90, 0.9875, halfwidth_se = 0.05,
                    halfwidth_sp = 0.05)
  expect_equal(d$total_n, 11120)
  d2 <- judge_design(0.85, 0.95, 0.9, halfwidth_sp = 0.49)
  expect_false(any(grepl("below 1", d2$assumptions,
                         fixed = TRUE)))
  d3 <- judge_design(0.5, 0.5, 0.5, halfwidth_se = 0.05,
                     conf_level = 1e-10)
  expect_gte(d3$n_pos, 1)
})

test_that("design ceiling exact at very high prevalence", {
  for (p in c(0.9975, 0.9995, 0.9999)) {
    d <- judge_design(0.85, 0.90, p, halfwidth_se = 0.05,
                      halfwidth_sp = 0.05)
    expect_equal(d$total_n, 139 / (1 - p), tolerance = 1e-9)
  }
})

test_that("ceiling snap never undercounts a real fraction", {
  # 1959144 / 0.107 = 18309757.0093, so the ceiling is
  # 18309758. A two sided snap returned 18309757.
  d <- judge_design(0.85, 0.90, 0.107, halfwidth_se = 0.0005)
  expect_gte(d$total_n, 18309758)
  # A small real fraction still rounds up.
  expect_equal(judgeaudit:::ceil_eps(139.0000001), 140)
  expect_equal(judgeaudit:::ceil_eps(139 / 0.1), 1390)
})
