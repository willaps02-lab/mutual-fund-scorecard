# Calculations for the single-fund detail view.

#' Rolling factor loadings for one fund.
#'
#' @return long data frame: date, factor, beta. Empty if history is too short.
rolling_betas <- function(d, fund_id, model = "FF5", window = 36L) {
  facs <- factor_sets()[[model]]
  fr <- d$panel[d$panel$fund_id == fund_id, ]
  fr <- fr[order(fr$ym), ]
  n <- nrow(fr)
  if (n < window) return(data.frame(date = as.Date(character()), factor = character(), beta = numeric()))
  ends <- window:n
  out <- lapply(ends, function(i) {
    w <- (i - window + 1L):i
    fit <- fit_factor_model(fr$exret[w], fr[w, facs, drop = FALSE], nw_lags = 0)
    if (is.null(fit)) return(NULL)
    data.frame(date = fr$date[i], factor = facs, beta = unname(fit$coef[facs]))
  })
  out <- do.call(rbind, out)
  out$factor_label <- unname(factor_labels[out$factor])
  out
}

#' Growth of $10,000: the fund versus a "factor twin" that has the same factor
#' exposures but zero alpha. The gap between the two lines is the alpha.
growth_of_10k <- function(d, fund_id, end_ym, years, model = "FF5") {
  facs <- factor_sets()[[model]]
  start_ym <- end_ym - as.integer(years) * 12L + 1L
  fr <- d$panel[d$panel$fund_id == fund_id & d$panel$ym >= start_ym & d$panel$ym <= end_ym, ]
  fr <- fr[order(fr$ym), ]
  fit <- fit_factor_model(fr$exret, fr[, facs, drop = FALSE], nw_lags = 0)
  if (is.null(fit)) return(NULL)
  twin <- fr$rf + as.numeric(as.matrix(fr[, facs, drop = FALSE]) %*% fit$coef[facs])
  data.frame(
    date = rep(fr$date, 2),
    series = rep(c("This fund (after fees)", "Factor twin (same exposures, zero alpha)"), each = nrow(fr)),
    value = c(10000 * cumprod(1 + fr$ret), 10000 * cumprod(1 + twin))
  )
}

#' Calendar-year returns for one fund and the benchmark, for every year the
#' fund has a full 12 months of returns.
yearly_vs_bench <- function(d, fund_id) {
  fr <- d$panel[d$panel$fund_id == fund_id, ]
  if (!nrow(fr)) return(NULL)
  fr$year <- as.integer(format(fr$date, "%Y"))
  full <- names(which(table(fr$year) == 12))
  fr <- fr[fr$year %in% as.integer(full), ]
  if (!nrow(fr)) return(NULL)
  yr <- do.call(rbind, lapply(split(fr, fr$year), function(x) {
    data.frame(year = x$year[1], fund = prod(1 + x$ret) - 1, bench = prod(1 + x$sp500) - 1)
  }))
  yr$diff <- yr$fund - yr$bench
  yr$beat <- yr$diff > 0
  yr
}

#' Plain-English name for a factor tilt, using the direction of the exposure.
tilt_name <- function(factor, beta) {
  switch(factor,
    mktrf = "Stock market",
    smb = if (beta >= 0) "Small-company tilt" else "Large-company tilt",
    hml = if (beta >= 0) "Value-stock tilt" else "Growth-stock tilt",
    rmw = "Profitability tilt",
    cma = "Investment-style tilt",
    umd = "Momentum tilt",
    factor)
}

#' Why was the fund up or down? Split its average yearly return into pieces.
#'
#' Because the regression has an intercept, the fund's average monthly return equals
#' the T-bill rate + sum(beta_k x average factor return) + alpha exactly. Multiplying by
#' 12 gives a simple (not compounded) average per year. Alpha is split into skill before
#' fees and the fee itself when the expense ratio is known.
#'
#' @param row one row of score_funds() output.
#' @return data frame: component, value (annual decimal), kind (cash, market, tilt, skill, fee, total).
return_breakdown <- function(d, row, end_ym, years, model) {
  facs <- factor_sets()[[model]]
  start_ym <- end_ym - as.integer(years) * 12L + 1L
  fr <- d$panel[d$panel$fund_id == row$fund_id & d$panel$ym >= start_ym & d$panel$ym <= end_ym, ]
  if (!nrow(fr)) return(NULL)
  betas <- unlist(row[paste0("beta_", facs)])
  names(betas) <- facs
  contrib <- vapply(facs, function(k) 12 * betas[[k]] * mean(fr[[k]]), numeric(1))
  out <- data.frame(
    component = c("Cash rate (T-bills)", vapply(facs, function(k) tilt_name(k, betas[[k]]), character(1))),
    value = c(12 * mean(fr$rf), contrib),
    kind = c("cash", ifelse(facs == "mktrf", "market", "tilt")),
    factor = c("rf", facs),
    stringsAsFactors = FALSE
  )
  # alpha from score_funds() is 12 x monthly intercept, so the pieces add up exactly.
  if (!is.na(row$exp_ratio)) {
    out <- rbind(out,
      data.frame(component = "Manager skill (before fees)", value = row$alpha + row$exp_ratio, kind = "skill", factor = "alpha"),
      data.frame(component = "Fees", value = -row$exp_ratio, kind = "fee", factor = "fee"))
  } else {
    out <- rbind(out, data.frame(component = "Manager skill (after fees)", value = row$alpha, kind = "skill", factor = "alpha"))
  }
  rbind(out, data.frame(component = "Average return per year", value = 12 * mean(fr$ret), kind = "total", factor = "total"))
}

#' A plain-English verdict on whether a fund has been worth its fee.
#'
#' @param row one row of score_funds() output.
#' @param breakdown output of return_breakdown().
#' @param yr output of yearly_vs_bench() restricted to the period (may be NULL).
#' @param bench benchmark name.
#' @return list(badge, badge_class, headline, vs_bench, why).
fund_verdict <- function(row, breakdown, yr, bench = "S&P 500") {
  a <- fmt_pct(abs(row$alpha))
  t <- row$t_alpha
  if (row$alpha > 0 && t >= 2) {
    badge <- "Likely worth the fee"; cls <- "success"
    headline <- paste0("Strong evidence of real skill: after fees, it earned ", a,
                       " a year more than its market and style exposures explain.")
  } else if (row$alpha > 0 && t >= 1) {
    badge <- "Maybe worth the fee"; cls <- "warning"
    headline <- paste0("Some evidence of skill (", a, " a year after fees), but the result could still be luck.")
  } else if (row$alpha > 0) {
    badge <- "Probably not worth the fee"; cls <- "danger"
    headline <- paste0("Its skill after fees is ", a, " a year, but the evidence is weak. ",
                       "That is well within what luck alone could produce.")
  } else {
    badge <- "Probably not worth the fee"; cls <- "danger"
    headline <- paste0("No sign of skill: after fees, it earned ", a,
                       " a year less than its market and style exposures explain. The fee cost more than the manager added.")
  }

  vs <- paste0("It returned ", fmt_pct(row$ann_return, digits = 1), " a year vs. ", fmt_pct(row$bench_return, digits = 1),
               " for the ", bench, " over this period")
  vs <- if (!is.null(yr) && nrow(yr)) paste0(vs, ", and beat it in ", sum(yr$beat), " of ", nrow(yr), " full calendar years.") else paste0(vs, ".")

  why <- NULL
  tilts <- breakdown[breakdown$kind == "tilt", ]
  if (nrow(tilts)) {
    big <- tilts[which.max(abs(tilts$value)), ]
    lbl <- tolower(big$component)
    amt <- fmt_pct(big$value, plus = TRUE, digits = 1)
    why <- if (row$beat_bench && (row$alpha <= 0 || t < 1) && big$value > 0) {
      paste0("Most of its edge came from its ", lbl, " (", amt, " a year), not from stock picking. ",
             "You could get that tilt cheaply from an index fund.")
    } else if (!row$beat_bench && row$alpha > 0 && big$value < 0) {
      paste0("It trailed the index mainly because its ", lbl, " hurt (", amt, " a year), even though the manager added value.")
    } else {
      paste0("Its biggest style effect was its ", lbl, " (", amt, " a year).")
    }
  }
  list(badge = badge, badge_class = cls, headline = headline, vs_bench = vs, why = why)
}

#' Verdict that looks at the fund over the last 3, 5, 10 and 15 years together.
#'
#' The main judgment uses the last 10 years (or the longest period the fund has).
#' It is then adjusted if the recent record disagrees: a fund whose skill has
#' disappeared over both the last 3 and 5 years is downgraded as "fading".
#'
#' @param fp output of fund_periods() for this fund.
#' @param breakdown return_breakdown() for the main period.
#' @param yr yearly_vs_bench() for this fund (all years).
#' @return list(badge, badge_class, main_years, headline, lines).
fund_verdict_multi <- function(fp, breakdown, yr, bench = "S&P 500", end_year = NULL) {
  av <- fp[fp$available, ]
  if (!nrow(av)) return(NULL)
  main_y <- if (10L %in% av$years) 10L else max(av$years)
  m <- av[av$years == main_y, ]
  a <- fmt_pct(abs(m$alpha))
  level <- if (m$alpha > 0 && m$t >= 2) 3L else if (m$alpha > 0 && m$t >= 1) 2L else 1L

  headline <- switch(level,
    if (m$alpha > 0) {
      paste0("Over the last ", main_y, " years its skill after fees is ", a,
             " a year, but the evidence is weak. That is well within what luck alone could produce.")
    } else {
      paste0("No sign of skill over the last ", main_y, " years: after fees it earned ", a,
             " a year less than its market and style exposures explain.")
    },
    paste0("Some evidence of skill over the last ", main_y, " years (", a, " a year after fees), but it could still be luck."),
    paste0("Strong evidence of real skill over the last ", main_y, " years: after fees it earned ", a,
           " a year more than its market and style exposures explain.")
  )

  lines <- character()
  recent <- av[av$years %in% c(3L, 5L), ]
  if (level >= 2L && nrow(recent) == 2 && all(recent$alpha < 0)) {
    level <- level - 1L
    lines <- c(lines, "But the edge has faded: it showed no skill over the last 3 or 5 years.")
  } else if (level == 1L && any(recent$alpha > 0 & recent$t >= 2)) {
    yrs <- recent$years[recent$alpha > 0 & recent$t >= 2][1]
    lines <- c(lines, paste0("Its last ", yrs, " years look strong, but the longer record does not. ",
                             "Treat the recent run with caution."))
  }

  vs <- paste0("Over the last ", main_y, " years it returned ", fmt_pct(m$ann_return, digits = 1), " a year vs. ",
               fmt_pct(m$bench_return, digits = 1), " for the ", bench)
  if (!is.null(yr) && nrow(yr) && !is.null(end_year)) {
    yw <- yr[yr$year > end_year - main_y & yr$year <= end_year, ]
    if (nrow(yw)) vs <- paste0(vs, ", beating it in ", sum(yw$beat), " of ", nrow(yw), " calendar years")
  }
  lines <- c(lines, paste0(vs, "."))
  lines <- c(lines, paste0("Positive skill in ", sum(av$alpha > 0), " of the ", nrow(av),
                           " periods checked (last ", paste(av$years, collapse = ", "), " years)."))

  tilts <- if (!is.null(breakdown)) breakdown[breakdown$kind == "tilt", ] else NULL
  if (!is.null(tilts) && nrow(tilts)) {
    big <- tilts[which.max(abs(tilts$value)), ]
    if (abs(big$value) >= 0.005) {
      lines <- c(lines, if (big$value > 0) {
        paste0("Its ", tolower(big$component), " added ", fmt_pct(big$value, digits = 1),
               " a year. That is not stock picking: you could get the same tilt from a cheap index fund.")
      } else {
        paste0("Its ", tolower(big$component), " cost it ", fmt_pct(-big$value, digits = 1), " a year.")
      })
    }
  }

  badge <- c("Probably not worth the fee", "Maybe worth the fee", "Likely worth the fee")[level]
  cls <- c("danger", "warning", "success")[level]
  list(badge = badge, badge_class = cls, main_years = main_y, headline = headline, lines = lines)
}
