# Out-of-sample check: does past alpha predict future alpha?
#
# Method (Carhart 1997 style):
#   1. Formation period: score every active fund over the years before the split.
#   2. Sort funds into groups (quintiles by default) on formation alpha.
#   3. Evaluation period: the months after the split, which the ranking never saw.
#      Each group is held as an equal-weight portfolio of its funds. A fund that
#      closes simply drops out of the portfolio, so dead funds are not removed.
#   4. Regress each group's portfolio return on the same factors to get its
#      future alpha, plus the alpha of a "top minus bottom" spread.

#' @param d prepared data.
#' @param split_ym last month of the formation period (ym_index).
#' @param form_years formation window length in years.
#' @param eval_years evaluation window length in years (capped at data end).
#' @param model factor model name.
#' @param n_groups number of groups (5 = quintiles).
#' @param styles,sizes fund universe filters.
#' @return list(groups, spread, eval_start, eval_end, n_eval_months, n_funds) or NULL.
persistence_test <- function(d, split_ym, form_years = 5, eval_years = 3, model = "FF5",
                             n_groups = 5L, styles = c("Growth", "Blend", "Value"),
                             sizes = c("Large", "Mid", "Small"), nw_lags = 3L) {
  facs <- factor_sets()[[model]]
  form <- score_funds(d, split_ym, form_years, model, nw_lags = nw_lags)
  form <- form[!form$index_fund & form$style %in% styles & form$size %in% sizes, ]
  if (nrow(form) < n_groups * 5L) return(NULL)

  # Group 1 = lowest past alpha, group n = highest.
  form$group <- as.integer(ceiling(rank(form$alpha, ties.method = "first") * n_groups / nrow(form)))

  eval_start <- split_ym + 1L
  eval_end <- min(split_ym + as.integer(eval_years) * 12L, d$ym_max)
  if (eval_end - eval_start + 1L < 12L) return(NULL)

  ev <- d$panel[d$panel$ym >= eval_start & d$panel$ym <= eval_end & d$panel$fund_id %in% form$fund_id,
                c("fund_id", "ym", "exret")]
  ev$group <- form$group[match(ev$fund_id, form$fund_id)]
  port <- stats::aggregate(exret ~ group + ym, data = ev, FUN = mean)
  port <- merge(port, d$factors[, c("ym", facs)], by = "ym")

  fit_group <- function(df) {
    df <- df[order(df$ym), ]
    fit <- fit_factor_model(df$exret, df[, facs, drop = FALSE], nw_lags = nw_lags)
    if (is.null(fit)) return(NULL)
    a <- annualise_alpha(fit$coef[["alpha"]], fit$se[["alpha"]], fit$n, fit$k)
    data.frame(alpha = a$alpha, lo = a$lo, hi = a$hi, t = fit$t[["alpha"]], n_months = fit$n)
  }

  groups <- do.call(rbind, lapply(seq_len(n_groups), function(g) {
    r <- fit_group(port[port$group == g, ])
    if (is.null(r)) return(NULL)
    cbind(group = g, n_funds = sum(form$group == g),
          past_alpha = stats::median(form$alpha[form$group == g]), r)
  }))
  if (is.null(groups)) return(NULL)

  top <- port[port$group == n_groups, c("ym", "exret")]
  bot <- port[port$group == 1L, c("ym", "exret")]
  sp <- merge(top, bot, by = "ym", suffixes = c("_top", "_bot"))
  sp$exret <- sp$exret_top - sp$exret_bot
  sp <- merge(sp[, c("ym", "exret")], d$factors[, c("ym", facs)], by = "ym")
  spread <- fit_group(sp)

  list(
    groups = groups,
    spread = spread,
    eval_start = eval_start,
    eval_end = eval_end,
    n_eval_months = eval_end - eval_start + 1L,
    n_funds = nrow(form)
  )
}

#' Compound annual return of each fund and of the benchmark over the same months.
period_returns <- function(d, fund_ids, start_ym, end_ym) {
  p <- d$panel[d$panel$fund_id %in% fund_ids & d$panel$ym >= start_ym & d$panel$ym <= end_ym, ]
  if (!nrow(p)) return(data.frame(fund_id = character(), later_return = numeric(), later_bench = numeric(), later_months = integer()))
  do.call(rbind, lapply(split(p, p$fund_id), function(x) {
    data.frame(fund_id = x$fund_id[1], later_return = annual_return(x$ret),
               later_bench = annual_return(x$sp500), later_months = nrow(x))
  }))
}

#' Do winners keep winning? Take the top funds by skill as of a date and follow them.
#'
#' Funds are ranked only on data up to split_ym. Their later results use months after
#' split_ym. A fund that closes is kept, with its return over the months it existed.
#'
#' @return list(top, share_top_beat, share_all_beat, n_all, eval_start, eval_end) or NULL.
winners_followup <- function(d, split_ym, form_years = 5, eval_years = 3, model = "FF5", n = 10L,
                             styles = c("Growth", "Blend", "Value"), sizes = c("Large", "Mid", "Small"),
                             min_tna = 0) {
  form <- score_funds(d, split_ym, form_years, model)
  form <- form[!form$index_fund & form$style %in% styles & form$size %in% sizes &
                 (is.na(form$tna) | form$tna >= min_tna), ]
  if (nrow(form) < n) return(NULL)
  eval_start <- split_ym + 1L
  eval_end <- min(split_ym + as.integer(eval_years) * 12L, d$ym_max)
  if (eval_end < eval_start + 11L) return(NULL)
  full_months <- eval_end - eval_start + 1L

  later_all <- period_returns(d, form$fund_id, eval_start, eval_end)
  later_all <- later_all[later_all$later_months >= 12, ]
  share_all <- mean(later_all$later_return > later_all$later_bench)

  top <- utils::head(form[order(-form$alpha), ], n)
  top$rank <- seq_len(nrow(top))
  top <- merge(top, period_returns(d, top$fund_id, eval_start, eval_end), by = "fund_id", all.x = TRUE)
  top <- top[order(top$rank), ]
  top$closed_later <- is.na(top$later_months) | top$later_months < full_months
  top$beat_later <- !is.na(top$later_return) & top$later_return > top$later_bench
  list(
    top = top,
    share_top_beat = mean(top$beat_later),
    n_top_beat = sum(top$beat_later),
    share_all_beat = share_all,
    n_all = nrow(later_all),
    eval_start = eval_start,
    eval_end = eval_end
  )
}
