test_that("standard periods all end at the latest month and skip periods longer than the data", {
  all <- score_all_periods(sim, "FF5")
  expect_equal(names(all), c("3", "5", "10", "15"))
  expect_true(all(sapply(all, nrow) > 0))
  short <- sim
  short$ym_min <- sim$ym_max - 6L * 12L + 1L
  all_short <- score_all_periods(short, "FF5", periods = c(5L, 10L))
  expect_equal(nrow(all_short[["10"]]), 0)
})

test_that("consistency counts periods with positive skill and flags fading funds", {
  all <- score_all_periods(sim, "FF5")
  ct <- consistency_table(all)
  expect_true(all(ct$n_positive <= ct$n_periods))
  id <- ct$fund_id[1]
  manual <- sum(sapply(all, function(s) { a <- s$alpha[s$fund_id == id]; length(a) == 1 && a > 0 }))
  expect_equal(ct$n_positive[1], manual)
  f <- ct[ct$fading, ]
  if (nrow(f)) {
    expect_true(all(all[["10"]]$alpha[match(f$fund_id, all[["10"]]$fund_id)] > 0))
    expect_true(all(all[["3"]]$alpha[match(f$fund_id, all[["3"]]$fund_id)] < 0))
  }
})

test_that("the multi-period verdict downgrades a fund whose edge has faded", {
  fp <- data.frame(years = c(3L, 5L, 10L, 15L), available = TRUE, ann_return = 0.1, bench_return = 0.09,
                   beat = TRUE, alpha = c(-0.01, -0.005, 0.03, 0.02), lo = 0, hi = 0, t = c(-1, -0.5, 2.5, 2), n_months = 36)
  v <- fund_verdict_multi(fp, NULL, NULL)
  expect_equal(v$badge, "Maybe worth the fee")
  expect_match(paste(v$lines, collapse = " "), "faded")
  fp$alpha[1:2] <- c(0.02, 0.02); fp$t[1:2] <- c(1.5, 2)
  expect_equal(fund_verdict_multi(fp, NULL, NULL)$badge, "Likely worth the fee")
})

test_that("rolling alpha and the averaged persistence summary have sensible shapes", {
  id <- sim$funds$fund_id[sim$funds$alive & !sim$funds$index_fund][1]
  ra <- rolling_alpha(sim, id, "FF3", 36L)
  expect_equal(nrow(ra), sum(sim$panel$fund_id == id) - 35L)
  expect_true(all(ra$lo <= ra$alpha & ra$alpha <= ra$hi))
  ps <- persistence_summary(sim, "FF3")
  expect_gt(ps$n_splits, 5)
  expect_equal(ps$top, mean(ps$by_year$top))
  expect_true(ps$top_kept >= 0 && ps$top_kept <= 1 && ps$all_kept >= 0 && ps$all_kept <= 1)
  expect_true(all(ps$by_year$split_year + ps$eval_years <= sim$ym_max %/% 12L))
})

test_that("the backtest picks funds using only data up to 3 years ago", {
  b <- scorecard_backtest(sim, 5L, "FF5", min_t = 1.5)
  expect_equal(b$as_of_ym, sim$ym_max - 36L)
  past <- score_funds(sim, sim$ym_max - 36L, 5, "FF5")
  expect_setequal(b$picks$fund_id, make_shortlist(past, min_t = 1.5)$fund_id)
  expect_true(b$n_kept <= b$n_pass && b$n_beat <= b$n_pass)
  expect_null(scorecard_backtest(sim, 15L, back_years = 15L))
})
