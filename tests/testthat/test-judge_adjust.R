test_that("Rogan-Gladen recovers true prevalence exactly", {
  # apparent for p = 0.30: Se*p + (1-Sp)(1-p) = .255 + .07 = .325
  adj2 <- judge_adjust(apparent = 0.325, sensitivity = 0.85,
                       specificity = 0.90, n_main = 2000,
                       n_audit_pos = 196, n_audit_neg = 139)
  expect_true(adj2$valid)
  expect_equal(adj2$adjusted_raw, 0.30)
  # Interior values from the delta method formula, computed
  # independently of the package.
  expect_equal(adj2$se, 0.02937874, tolerance = 1e-7)
  expect_equal(adj2$lower, 0.2424187, tolerance = 1e-6)
  expect_equal(adj2$upper, 0.3575813, tolerance = 1e-6)
  expect_s3_class(adj2, "judge_adjust")
})

test_that("Se + Sp <= 1 returns valid = FALSE with a warning", {
  bad <- suppressWarnings(
    judge_adjust(apparent = 0.4, sensitivity = 0.5,
                 specificity = 0.5, n_main = 1000))
  expect_false(bad$valid)
  expect_true(is.na(bad$adjusted))
  expect_warning(
    judge_adjust(0.4, 0.4, 0.5, n_main = 100))
})

test_that("adjust rejects invalid inputs", {
  expect_error(judge_adjust(1.5, 0.85, 0.9, n_main = 100))
  expect_error(judge_adjust(0.4, 0.85, 0.9, n_main = 0))
})

test_that("adjust rejects non-integer audit counts", {
  expect_error(judge_adjust(0.325, 0.85, 0.9, n_main = 2000,
                            n_audit_pos = 196.5))
})

test_that("adjust CI bounds are clamped to [0, 1]", {
  adj_b <- judge_adjust(apparent = 0.02, sensitivity = 0.60,
                        specificity = 0.60, n_main = 100,
                        n_audit_pos = 20, n_audit_neg = 20)
  expect_gte(adj_b$lower, 0)
  expect_lte(adj_b$upper, 1)
})

# Whole interval clamping.
test_that("adjust interval never inverts outside [0, 1]", {
  neg <- judge_adjust(0.0625, 0.85, 0.90, n_main = 1000000,
                      n_audit_pos = 100000, n_audit_neg = 100000)
  expect_lt(neg$adjusted_raw, 0)
  expect_equal(neg$lower, 0)
  expect_equal(neg$upper, 0)
  expect_lte(neg$lower, neg$upper)
  hi <- judge_adjust(0.95, 0.85, 0.90, n_main = 1000000,
                     n_audit_pos = 100000, n_audit_neg = 100000)
  expect_gt(hi$adjusted_raw, 1)
  expect_equal(hi$lower, 1)
  expect_equal(hi$upper, 1)
  expect_lte(hi$lower, hi$upper)
})

# Finite counts.
test_that("adjust rejects non-finite counts", {
  expect_error(judge_adjust(0.325, 0.85, 0.90, n_main = Inf),
               "positive whole number")
  expect_error(judge_adjust(0.325, 0.85, 0.90, n_main = 2000,
                            n_audit_pos = Inf),
               "positive whole number")
})

test_that("adjust warns when audit counts sum above n_main", {
  expect_warning(judge_adjust(0.325, 0.85, 0.90, n_main = 300,
                              n_audit_pos = 196, n_audit_neg = 139),
                 "exceeds n_main")
  expect_no_warning(judge_adjust(0.325, 0.85, 0.90, n_main = 2000,
                                 n_audit_pos = 196, n_audit_neg = 139))
  # Boundary: an audit total exactly equal to n_main does not
  # exceed it, so it triggers no warning either.
  expect_no_warning(judge_adjust(0.325, 0.85, 0.90, n_main = 335,
                                 n_audit_pos = 196, n_audit_neg = 139))
})

test_that("audit-size warning is only a size plausibility check", {
  # A separate audit can legitimately be larger than the main
  # sample; the warning must say so, must not claim the counts
  # are inconsistent with independence, and must not claim to
  # detect overlap, which counts alone cannot show.
  expect_warning(
    judge_adjust(0.325, 0.85, 0.90, n_main = 300,
                 n_audit_pos = 196, n_audit_neg = 139),
    "size plausibility check")
  msg <- tryCatch(
    judge_adjust(0.325, 0.85, 0.90, n_main = 300,
                 n_audit_pos = 196, n_audit_neg = 139),
    warning = function(w) conditionMessage(w))
  expect_match(msg, "separate audit can legitimately be larger",
               fixed = TRUE)
  expect_match(msg, "does not detect overlap", fixed = TRUE)
  expect_no_match(msg, "plausibility and", fixed = TRUE)
  expect_no_match(msg, "inconsistent", fixed = TRUE)
  expect_no_match(msg, "neither a subsample", fixed = TRUE)
})

test_that("audit-size warning claims no direction for the interval", {
  # Overlap ignores the covariance between inputs; simulation
  # shows the interval is not typically too narrow, so the
  # warning must stay direction neutral.
  msg <- tryCatch(
    judge_adjust(0.325, 0.85, 0.90, n_main = 300,
                 n_audit_pos = 196, n_audit_neg = 139),
    warning = function(w) conditionMessage(w))
  expect_match(msg, "need not have its stated coverage", fixed = TRUE)
  expect_no_match(msg, "too narrow", fixed = TRUE)
  expect_no_match(msg, "too wide", fixed = TRUE)
  expect_no_match(msg, "typically", fixed = TRUE)
})

test_that("adjust rejects boundary and NA rates, incl. chained NA", {
  expect_error(judge_adjust(0, 0.85, 0.90, n_main = 100),
               "strictly between 0 and 1")
  expect_error(judge_adjust(0.325, 1, 0.90, n_main = 100),
               "strictly between 0 and 1")
  expect_error(judge_adjust(0.325, NA_real_, 0.90, n_main = 100),
               "strictly between 0 and 1")
  a <- suppressWarnings(judge_audit(rep(0, 20),
                                    c(rep(0, 18), 1, 1)))
  expect_true(is.na(a$sensitivity$estimate))
  expect_error(judge_adjust(0.1, a$sensitivity$estimate,
                            a$specificity$estimate, n_main = 100),
               "strictly between 0 and 1")
})

test_that("each omitted audit count fixes only its own rate", {
  both <- judge_adjust(0.325, 0.85, 0.90, n_main = 2000,
                       n_audit_pos = 196, n_audit_neg = 139)
  # Names say which count is supplied, not which is omitted:
  # pos_supplied omits n_audit_neg (specificity fixed), and
  # neg_supplied omits n_audit_pos (sensitivity fixed).
  pos_supplied <- judge_adjust(0.325, 0.85, 0.90, n_main = 2000,
                               n_audit_pos = 196)
  neg_supplied <- judge_adjust(0.325, 0.85, 0.90, n_main = 2000,
                               n_audit_neg = 139)
  neither <- judge_adjust(0.325, 0.85, 0.90, n_main = 2000)
  # Omitting one count drops only that rate's variance term, so
  # each partial SE lies between the both and neither SEs. In
  # this scenario the specificity term is the larger of the two,
  # so supplying only n_audit_neg gives the larger partial SE.
  expect_lt(neither$se, pos_supplied$se)
  expect_lt(pos_supplied$se, neg_supplied$se)
  expect_lt(neg_supplied$se, both$se)
  expect_match(pos_supplied$note, "treated as fixed", fixed = TRUE)
  expect_match(neg_supplied$note, "treated as fixed", fixed = TRUE)
  expect_no_match(both$note, "treated as fixed", fixed = TRUE)
})
