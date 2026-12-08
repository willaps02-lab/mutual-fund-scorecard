test_that("index funds come out with alpha close to minus their fee (validation benchmark)", {
  s <- score_funds(sim, sim$ym_max, 10, "FF5")
  idx <- s[s$index_fund, ]
  expect_gt(nrow(idx), 5)
  # True net alpha for an index fund is minus its fee (under 0.1% a year).
  expect_lt(abs(stats::median(idx$alpha)), 0.003)
  # Each index fund's 95% range should usually contain its true alpha (minus its fee).
  covers <- idx$alpha_lo <= -idx$exp_ratio & idx$alpha_hi >= -idx$exp_ratio
  expect_gte(mean(covers), 0.8)
  expect_true(all(abs(idx$beta_mktrf - 1) < 0.02))
})

test_that("estimated alphas line up with the true alphas in simulated data", {
  s <- score_funds(sim, sim$ym_max, 10, "FF5")
  m <- merge(s, sim_raw$truth, by = "fund_id")
  expect_gt(stats::cor(m$alpha, m$alpha_net), 0.5)
  # Before-fee alpha is after-fee alpha plus the expense ratio.
  expect_equal(m$alpha_gross, m$alpha + m$exp_ratio)
})

test_that("funds with too little history in the window are left out", {
  win_start <- sim$ym_max - 5L * 12L + 1L
  months_in <- table(sim$panel$fund_id[sim$panel$ym >= win_start])
  s <- score_funds(sim, sim$ym_max, 5, "FF3")
  expect_true(all(s$n_months >= default_min_months(60)))
  short_funds <- names(months_in)[months_in < default_min_months(60)]
  expect_false(any(short_funds %in% s$fund_id))
})

test_that("a window that starts before the data returns no rows instead of an error", {
  s <- score_funds(sim, sim$ym_min + 6L, 5, "FF5")
  expect_equal(nrow(s), 0)
  expect_equal(nrow(make_shortlist(s)), 0)
})

test_that("the shortlist respects every filter and is ranked by after-fee alpha", {
  s <- score_funds(sim, sim$ym_max, 5, "FF5")
  sl <- make_shortlist(s, styles = c("Growth", "Value"), sizes = c("Large", "Mid"),
                       min_t = 1, min_tna = 100, max_fee = 0.01)
  expect_true(all(sl$style %in% c("Growth", "Value")))
  expect_true(all(sl$size %in% c("Large", "Mid")))
  expect_true(all(sl$t_alpha >= 1))
  expect_true(all(sl$tna >= 100))
  expect_true(all(sl$exp_ratio <= 0.01))
  expect_false(any(sl$index_fund))
  expect_equal(sl$alpha, sort(sl$alpha, decreasing = TRUE))
  expect_equal(sl$rank, seq_len(nrow(sl)))
})

test_that("raising the t-stat bar can only shrink the shortlist", {
  s <- score_funds(sim, sim$ym_max, 5, "FF5")
  n <- vapply(c(0, 1, 1.5, 2, 3), function(t) nrow(make_shortlist(s, min_t = t)), integer(1))
  expect_true(all(diff(n) <= 0))
})

test_that("style drift flags funds whose value loading moved", {
  s <- score_funds(sim, sim$ym_max, 10, "FF5")
  m <- merge(s, sim_raw$truth, by = "fund_id")
  expect_gt(mean(m$drift[m$drifter] > 0.3, na.rm = TRUE), mean(m$drift[!m$drifter] > 0.3, na.rm = TRUE) + 0.3)
})

test_that("prepare_scorecard_data rejects data with missing columns", {
  bad <- sim_raw
  bad$returns$ret <- NULL
  expect_error(prepare_scorecard_data(bad), "missing columns")
})

test_that("return vs. S&P 500 is computed over the same months and the flag matches", {
  s <- score_funds(sim, sim$ym_max, 5, "FF5")
  expect_equal(s$vs_bench, s$ann_return - s$bench_return)
  expect_equal(s$beat_bench, s$ann_return > s$bench_return)
  # A fund with exactly the benchmark's returns has an annual return equal to the benchmark's.
  expect_equal(annual_return(rep(0.01, 12)), 1.01^12 - 1)
  yr <- yearly_vs_bench(sim, sim$funds$fund_id[1])
  expect_true(all(yr$diff == yr$fund - yr$bench))
  expect_equal(as.character(confidence_label(c(0.5, 1.2, 1.7, 2.5))), c("Weak", "Some", "Good", "Strong"))
})

test_that("funds with missing or duplicate names get a usable, unique name", {
  raw <- sim_raw
  raw$funds$fund_name[1:2] <- NA
  raw$funds$fund_name[3:4] <- "Same Name Fund"
  raw$funds$family[5] <- NA
  d2 <- prepare_scorecard_data(raw)
  expect_false(anyNA(d2$funds$fund_name))
  expect_false(anyDuplicated(d2$funds$fund_name) > 0)
  expect_equal(d2$funds$family[5], "Unknown")
})
