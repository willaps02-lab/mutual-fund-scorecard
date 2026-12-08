# Standard look-back periods, all ending at the latest month of data.
#
# Letting users pick any start and end year produced odd results (a fund passes
# 2004-2020 but fails 2006-2020). Like Morningstar, the app instead reports the last
# 3, 5, 10 and 15 years, so every fund is judged on the same windows.

standard_periods <- c(3L, 5L, 10L, 15L)

#' Score every fund over each standard period ending at the latest month.
#' @return named list of score_funds() outputs, names "3", "5", "10", "15".
score_all_periods <- function(d, model = "FF5", periods = standard_periods) {
  out <- lapply(periods, function(y) {
    if (d$ym_max - y * 12L + 1L >= d$ym_min) score_funds(d, d$ym_max, y, model) else empty_scores()
  })
  stats::setNames(out, as.character(periods))
}

#' How consistent is each fund's skill across the standard periods?
#' @return data frame: fund_id, n_periods (periods it has enough history for),
#'   n_positive (periods with positive after-fee alpha), consistency label, and a
#'   fading flag (positive over 10 years but negative over both the last 3 and 5).
consistency_table <- function(all) {
  ids <- unique(unlist(lapply(all, function(s) s$fund_id)))
  if (!length(ids)) return(data.frame(fund_id = character(), n_periods = integer(), n_positive = integer(),
                                      consistency = character(), fading = logical()))
  a <- vapply(names(all), function(p) all[[p]]$alpha[match(ids, all[[p]]$fund_id)], numeric(length(ids)))
  if (is.null(dim(a))) a <- matrix(a, nrow = length(ids), dimnames = list(NULL, names(all)))
  col <- function(p) if (p %in% colnames(a)) a[, p] else rep(NA_real_, length(ids))
  n_av <- rowSums(!is.na(a))
  n_pos <- rowSums(a > 0, na.rm = TRUE)
  data.frame(
    fund_id = ids,
    n_periods = n_av,
    n_positive = n_pos,
    consistency = paste(n_pos, "of", n_av),
    fading = !is.na(col("10")) & col("10") > 0 & !is.na(col("3")) & col("3") < 0 & !is.na(col("5")) & col("5") < 0,
    stringsAsFactors = FALSE
  )
}

#' One fund across the standard periods.
#' @return data frame with one row per period (NA values when history is too short).
fund_periods <- function(all, fund_id) {
  do.call(rbind, lapply(names(all), function(p) {
    s <- all[[p]]
    r <- s[s$fund_id == fund_id, ]
    if (nrow(r) == 1) {
      data.frame(years = as.integer(p), available = TRUE, ann_return = r$ann_return, bench_return = r$bench_return,
                 beat = r$beat_bench, alpha = r$alpha, lo = r$alpha_lo, hi = r$alpha_hi, t = r$t_alpha,
                 n_months = r$n_months)
    } else {
      data.frame(years = as.integer(p), available = FALSE, ann_return = NA_real_, bench_return = NA_real_,
                 beat = NA, alpha = NA_real_, lo = NA_real_, hi = NA_real_, t = NA_real_, n_months = NA_integer_)
    }
  }))
}

#' Rolling after-fee alpha for one fund over its whole history.
#' @return data frame: date (end of each window), alpha (annual), lo, hi.
rolling_alpha <- function(d, fund_id, model = "FF5", window = 36L) {
  facs <- factor_sets()[[model]]
  fr <- d$panel[d$panel$fund_id == fund_id, ]
  fr <- fr[order(fr$ym), ]
  n <- nrow(fr)
  if (n < window) return(data.frame(date = as.Date(character()), alpha = numeric(), lo = numeric(), hi = numeric()))
  X <- as.matrix(fr[, facs, drop = FALSE])
  out <- lapply(window:n, function(i) {
    w <- (i - window + 1L):i
    fit <- fit_factor_model(fr$exret[w], X[w, , drop = FALSE], nw_lags = 3L)
    if (is.null(fit)) return(NULL)
    a <- annualise_alpha(fit$coef[["alpha"]], fit$se[["alpha"]], fit$n, fit$k)
    data.frame(date = fr$date[i], alpha = a$alpha, lo = a$lo, hi = a$hi)
  })
  do.call(rbind, out)
}

#' Do past winners keep winning? One stable answer averaged over every year.
#'
#' For each year-end with enough data before and after it, funds are ranked into five
#' groups on the previous form_years of alpha and followed for eval_years (see
#' persistence_test()). The results are averaged across all those years, so the
#' answer does not depend on which year someone happens to pick.
#'
#' This is slow on the full CRSP universe, so the data build scripts run it once and
#' save the result in the data file's meta$persistence.
persistence_summary <- function(d, model = "FF5", form_years = 5L, eval_years = 3L) {
  first <- d$ym_min + form_years * 12L - 1L
  first <- first + (11L - first %% 12L)                  # round up to a December
  last <- d$ym_max - eval_years * 12L
  if (last < first) return(NULL)
  splits <- seq(first, last, by = 12L)
  res <- lapply(splits, function(s) {
    p <- persistence_test(d, s, form_years, eval_years, model)
    if (is.null(p) || is.null(p$spread)) return(NULL)
    g <- p$groups
    # Fund by fund: did the past winners still show skill afterward?
    form <- score_funds(d, s, form_years, model)
    form <- form[!form$index_fund, ]
    later <- score_funds(d, s + eval_years * 12L, eval_years, model, min_months = 12L)
    later_alpha <- later$alpha[match(form$fund_id, later$fund_id)]
    still <- !is.na(later_alpha) & later_alpha > 0          # closed funds count as not winning
    is_top <- rank(-form$alpha, ties.method = "first") <= ceiling(nrow(form) / 5)
    data.frame(split_year = s %/% 12L, top = g$alpha[nrow(g)], bottom = g$alpha[1], spread = p$spread$alpha,
               top_kept = mean(still[is_top]), all_kept = mean(still))
  })
  res <- do.call(rbind, res)
  if (is.null(res) || !nrow(res)) return(NULL)
  list(
    by_year = res,
    top = mean(res$top),
    bottom = mean(res$bottom),
    spread = mean(res$spread),
    share_top_beat_bottom = mean(res$top > res$bottom),
    share_top_positive = mean(res$top > 0),
    top_kept = mean(res$top_kept),
    all_kept = mean(res$all_kept),
    n_splits = nrow(res),
    first_year = min(res$split_year),
    last_year = max(res$split_year),
    form_years = form_years,
    eval_years = eval_years,
    model = model
  )
}

#' Backtest the scorecard: run it as of a few years ago with the same settings,
#' then check whether the funds it passed kept winning afterward.
#'
#' Only data up to the "as of" date is used to pick the funds. "Kept winning" means
#' positive skill after fees over the years since then. Funds that closed count as
#' not winning.
#'
#' @param years period length used to pick the funds (3, 5, 10 or 15).
#' @param back_years how many years ago the scorecard is run (and how long we follow).
#' @return list(as_of_ym, n_pass, n_kept, n_beat, n_closed, all_kept, picks) or NULL.
scorecard_backtest <- function(d, years, model = "FF5", styles = c("Growth", "Blend", "Value"),
                               sizes = c("Large", "Mid", "Small"), min_t = 2, min_tna = 0,
                               max_fee = Inf, back_years = 3L) {
  as_of <- d$ym_max - back_years * 12L
  if (as_of - years * 12L + 1L < d$ym_min) return(NULL)
  past <- score_funds(d, as_of, years, model)
  picks <- make_shortlist(past, styles, sizes, min_t, min_tna, max_fee)
  later <- score_funds(d, d$ym_max, back_years, model, min_months = 12L)
  m <- match(picks$fund_id, later$fund_id)
  picks$later_alpha <- later$alpha[m]
  picks$later_beat <- later$beat_bench[m]
  picks$kept <- !is.na(picks$later_alpha) & picks$later_alpha > 0
  # Baseline: every active fund in the same universe at the time.
  univ <- past[!past$index_fund & past$style %in% styles & past$size %in% sizes &
                 (is.na(past$tna) | past$tna >= min_tna) & (is.na(past$exp_ratio) | past$exp_ratio <= max_fee), ]
  ua <- later$alpha[match(univ$fund_id, later$fund_id)]
  list(
    as_of_ym = as_of,
    back_years = back_years,
    n_pass = nrow(picks),
    n_kept = sum(picks$kept),
    n_beat = sum(!is.na(picks$later_beat) & picks$later_beat),
    n_closed = sum(is.na(m)),
    all_kept = if (nrow(univ)) mean(!is.na(ua) & ua > 0) else NA_real_,
    picks = picks
  )
}
