test_that("fit_factor_model recovers a known alpha and betas exactly when there is no noise", {
  set.seed(1)
  X <- cbind(mktrf = rnorm(120, 0.006, 0.04), smb = rnorm(120, 0, 0.03))
  y <- 0.002 + 1.1 * X[, "mktrf"] - 0.3 * X[, "smb"]
  fit <- fit_factor_model(y, X, nw_lags = 3)
  expect_equal(unname(fit$coef), c(0.002, 1.1, -0.3), tolerance = 1e-10)
  expect_equal(fit$r2, 1, tolerance = 1e-10)
})

test_that("fit_factor_model estimates alpha within its confidence interval on noisy data", {
  set.seed(2)
  hits <- vapply(1:200, function(i) {
    X <- cbind(mktrf = rnorm(60, 0.006, 0.045))
    y <- 0.001 + X[, "mktrf"] + rnorm(60, 0, 0.01)
    f <- fit_factor_model(y, X, nw_lags = 0)
    a <- annualise_alpha(f$coef[["alpha"]], f$se[["alpha"]], f$n, f$k)
    a$lo <= 0.012 && 0.012 <= a$hi
  }, logical(1))
  # A 95% interval should cover the true value roughly 95% of the time.
  expect_gt(mean(hits), 0.88)
  expect_lt(mean(hits), 0.99)
})

test_that("fit_factor_model returns NULL when there are too few months", {
  X <- cbind(mktrf = c(0.01, 0.02, -0.01))
  expect_null(fit_factor_model(c(0.01, 0.02, 0.00), X))
})

test_that("annualised alpha is 12 times monthly and the interval is symmetric", {
  a <- annualise_alpha(0.001, 0.0005, n = 60, k = 2)
  expect_equal(a$alpha, 0.012)
  expect_equal(a$se, 0.006)
  expect_equal(a$alpha - a$lo, a$hi - a$alpha)
})

test_that("ym_index and ym_to_date round-trip month ends", {
  d <- as.Date(c("2020-01-31", "2020-02-29", "2020-12-31", "2021-01-31"))
  expect_equal(ym_to_date(ym_index(d)), d)
  expect_equal(diff(ym_index(d)), c(1L, 10L, 1L))
})
