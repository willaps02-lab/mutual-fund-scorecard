test_that("persistence test never uses evaluation-period returns to rank funds (no look-ahead)", {
  split <- sim$ym_max - 36L
  p <- persistence_test(sim, split, form_years = 5, eval_years = 3, model = "FF5")
  expect_false(is.null(p))
  expect_equal(p$eval_start, split + 1L)
  expect_equal(p$eval_end, sim$ym_max)
  expect_equal(p$n_eval_months, 36L)
  expect_true(all(p$groups$n_months <= 36L))
})

test_that("groups are ordered by past alpha and have similar sizes", {
  p <- persistence_test(sim, sim$ym_max - 36L, 5, 3, "FF5")
  g <- p$groups
  expect_equal(g$group, 1:5)
  expect_equal(g$past_alpha, sort(g$past_alpha))
  expect_lte(max(g$n_funds) - min(g$n_funds), 1)
})

test_that("in simulated data where skill is real, past winners beat past losers afterward", {
  p <- persistence_test(sim, sim$ym_max - 60L, 5, 5, "FF5")
  expect_gt(p$spread$alpha, 0)
})

test_that("persistence test returns NULL when the evaluation period is too short", {
  expect_null(persistence_test(sim, sim$ym_max - 3L, 5, 3, "FF5"))
})

test_that("rolling betas and growth of $10,000 behave at the edges", {
  young <- names(which.min(table(sim$panel$fund_id)))
  rb <- rolling_betas(sim, young, window = 10000L)
  expect_equal(nrow(rb), 0)
  alive_id <- sim$funds$fund_id[sim$funds$alive & !sim$funds$index_fund][1]
  g <- growth_of_10k(sim, alive_id, sim$ym_max, 5, "FF3")
  expect_true(g$value[1] > 0)
  # A fund that closed before the window has nothing to draw.
  dead_id <- sim$funds$fund_id[!sim$funds$alive][1]
  last_ym <- max(sim$panel$ym[sim$panel$fund_id == dead_id])
  expect_null(growth_of_10k(sim, dead_id, last_ym + 120L, 5, "FF3"))
  expect_setequal(unique(g$series), c("This fund (after fees)", "Factor twin (same exposures, zero alpha)"))
})

test_that("the return breakdown adds up exactly to the fund's average return", {
  s <- score_funds(sim, sim$ym_max, 5, "FF5")
  for (i in c(1, 25, 100)) {
    b <- return_breakdown(sim, s[i, ], sim$ym_max, 5, "FF5")
    expect_equal(sum(b$value[b$kind != "total"]), b$value[b$kind == "total"], tolerance = 1e-10)
  }
})

test_that("the verdict follows the evidence", {
  s <- score_funds(sim, sim$ym_max, 5, "FF5")
  strong <- s[!s$index_fund & s$alpha > 0 & s$t_alpha >= 2, ][1, ]
  weak <- s[!s$index_fund & s$alpha < 0, ][1, ]
  vs <- fund_verdict(strong, return_breakdown(sim, strong, sim$ym_max, 5, "FF5"), NULL)
  vw <- fund_verdict(weak, return_breakdown(sim, weak, sim$ym_max, 5, "FF5"), NULL)
  expect_equal(vs$badge, "Likely worth the fee")
  expect_equal(vw$badge, "Probably not worth the fee")
})

test_that("winners are picked only on data before the split and followed afterward", {
  split <- sim$ym_max - 36L
  w <- winners_followup(sim, split, 5, 3, "FF5", n = 10)
  form <- score_funds(sim, split, 5, "FF5")
  form <- form[!form$index_fund, ]
  expect_equal(sort(w$top$fund_id), sort(utils::head(form[order(-form$alpha), "fund_id"], 10)))
  expect_equal(w$eval_start, split + 1L)
  expect_true(all(w$top$later_months <= 36L, na.rm = TRUE))
  expect_true(w$share_all_beat >= 0 && w$share_all_beat <= 1)
})
