# Core scorecard logic: prepare the data, score every fund, build the shortlist.

#' Check and prepare the raw data used by the app.
#'
#' @param raw list with data frames `funds`, `returns`, `factors` and a `meta` list.
#'   funds:   fund_id, fund_name, family, style, size, exp_ratio (annual decimal),
#'            tna (latest, $ millions), index_fund (logical), alive (logical)
#'   returns: fund_id, date (month end), ret (monthly net-of-fee total return, decimal)
#'   factors: date, mktrf, smb, hml, rmw, cma, umd, rf (monthly decimals)
#' @return list(funds, panel, factors, meta, ym_min, ym_max)
prepare_scorecard_data <- function(raw) {
  need_cols <- list(
    funds = c("fund_id", "fund_name", "family", "style", "size", "exp_ratio", "tna", "index_fund", "alive"),
    returns = c("fund_id", "date", "ret"),
    factors = c("date", "mktrf", "smb", "hml", "rmw", "cma", "umd", "rf")
  )
  # Benchmark: S&P 500 total return. If the data has none, use the market return.
  if (!"sp500" %in% names(raw$factors)) raw$factors$sp500 <- raw$factors$mktrf + raw$factors$rf
  for (tbl in names(need_cols)) {
    missing <- setdiff(need_cols[[tbl]], names(raw[[tbl]]))
    if (length(missing)) stop("`", tbl, "` is missing columns: ", paste(missing, collapse = ", "))
  }

  funds <- raw$funds
  funds$fund_id <- as.character(funds$fund_id)
  # Real CRSP data has some funds with no name or family; never leave them blank.
  no_name <- is.na(funds$fund_name) | !nzchar(trimws(funds$fund_name))
  funds$fund_name[no_name] <- paste("Unnamed fund", funds$fund_id[no_name])
  funds$family[is.na(funds$family) | !nzchar(trimws(funds$family))] <- "Unknown"
  if (!"ticker" %in% names(funds)) funds$ticker <- NA_character_
  funds$ticker <- toupper(trimws(as.character(funds$ticker)))
  funds$ticker[!is.na(funds$ticker) & !nzchar(funds$ticker)] <- NA_character_
  # Two funds can share a name; add the id so every name in the fund picker is unique.
  dup <- duplicated(funds$fund_name) | duplicated(funds$fund_name, fromLast = TRUE)
  funds$fund_name[dup] <- paste0(funds$fund_name[dup], " (", funds$fund_id[dup], ")")
  # What the fund search box shows and matches on: name plus ticker.
  funds$search_label <- ifelse(is.na(funds$ticker), funds$fund_name, paste0(funds$fund_name, " [", funds$ticker, "]"))
  funds$style_label <- ifelse(funds$index_fund, "Index", funds$style)

  factors <- raw$factors
  factors$ym <- ym_index(factors$date)
  factors <- factors[order(factors$ym), ]

  ret <- raw$returns
  ret$fund_id <- as.character(ret$fund_id)
  ret$ym <- ym_index(ret$date)
  ret <- ret[is.finite(ret$ret), c("fund_id", "ym", "ret")]

  panel <- merge(ret, factors[, c("ym", "date", "mktrf", "smb", "hml", "rmw", "cma", "umd", "rf", "sp500")], by = "ym")
  panel$exret <- panel$ret - panel$rf
  panel <- panel[order(panel$fund_id, panel$ym), ]
  rownames(panel) <- NULL

  meta <- raw$meta
  if (is.null(meta$bench_name)) meta$bench_name <- "S&P 500"

  list(
    funds = funds,
    panel = panel,
    factors = factors,
    meta = meta,
    ym_min = min(panel$ym),
    ym_max = max(panel$ym)
  )
}

#' Default minimum months of history a fund needs inside a window.
#' Three-quarters of the window, and never fewer than 24 months.
default_min_months <- function(window_months) {
  max(24L, as.integer(ceiling(0.75 * window_months)))
}

#' Measure style drift by fitting FF3 on the first and second half of a
#' fund's window and taking the largest change in its size or value loading.
#'
#' @param y monthly excess returns (in time order).
#' @param X3 matrix with columns mktrf, smb, hml for the same months.
style_drift <- function(y, X3) {
  n <- length(y)
  if (n < 48) return(NA_real_)
  h <- n %/% 2
  half_beta <- function(rows) {
    Z <- cbind(1, X3[rows, , drop = FALSE])
    b <- tryCatch(qr.coef(qr(Z), y[rows]), error = function(e) rep(NA_real_, 4))
    b[3:4]
  }
  max(abs(half_beta((h + 1):n) - half_beta(1:h)))
}

#' Score every fund over one window.
#'
#' @param d prepared data from prepare_scorecard_data().
#' @param end_ym last month of the window (ym_index).
#' @param years window length in years.
#' @param model one of names(factor_sets()).
#' @param min_months minimum months of returns a fund needs in the window.
#' @param nw_lags Newey-West lags.
#' @return data frame with one row per fund that has enough history:
#'   after-fee alpha (alpha), its 95% CI, t-stat, gross alpha, betas, R2,
#'   tracking error and a style-drift score, joined to fund information.
score_funds <- function(d, end_ym, years, model = "FF5", min_months = NULL, nw_lags = 3L) {
  stopifnot(model %in% names(factor_sets()))
  win <- as.integer(years) * 12L
  start_ym <- end_ym - win + 1L
  if (is.null(min_months)) min_months <- default_min_months(win)
  facs <- factor_sets()[[model]]
  all_facs <- names(factor_labels)

  in_win <- d$panel$ym >= start_ym & d$panel$ym <= end_ym
  if (!any(in_win)) return(empty_scores())
  # Work on plain vectors and matrices: much faster than subsetting data frames.
  y_all <- d$panel$exret[in_win]
  r_all <- d$panel$ret[in_win]
  b_all <- d$panel$sp500[in_win]
  X_all <- as.matrix(d$panel[in_win, all_facs])
  ids <- d$panel$fund_id[in_win]
  groups <- split(seq_along(ids), ids)
  groups <- groups[lengths(groups) >= min_months]
  if (!length(groups)) return(empty_scores())

  stat_names <- c("n_months", "alpha", "alpha_se", "alpha_lo", "alpha_hi", "t_alpha", "r2",
                  "tracking_error", "avg_excess", "drift", "ann_return", "bench_return", paste0("beta_", all_facs))
  rows <- vapply(groups, function(idx) {
    y <- y_all[idx]
    fit <- fit_factor_model(y, X_all[idx, facs, drop = FALSE], nw_lags = nw_lags)
    if (is.null(fit)) return(rep(NA_real_, length(stat_names)))
    a <- annualise_alpha(fit$coef[["alpha"]], fit$se[["alpha"]], fit$n, fit$k)
    betas <- stats::setNames(rep(NA_real_, length(all_facs)), all_facs)
    betas[facs] <- fit$coef[facs]
    c(fit$n, a$alpha, a$se, a$lo, a$hi, fit$t[["alpha"]], fit$r2,
      fit$resid_sd * sqrt(12), 12 * mean(y),
      style_drift(y, X_all[idx, c("mktrf", "smb", "hml"), drop = FALSE]),
      annual_return(r_all[idx]), annual_return(b_all[idx]), betas)
  }, numeric(length(stat_names)))
  out <- as.data.frame(t(rows))
  names(out) <- stat_names
  out <- cbind(fund_id = names(groups), out, stringsAsFactors = FALSE)
  out <- out[!is.na(out$alpha), ]
  if (!nrow(out)) return(empty_scores())

  out <- merge(out, d$funds, by = "fund_id", all.x = TRUE)
  # Returns are net of fees, so alpha is after fees. Adding the expense ratio
  # back gives the manager's alpha before the fee (gross alpha).
  out$alpha_gross <- out$alpha + out$exp_ratio
  # Plain comparison with the benchmark over the same months the fund existed.
  out$vs_bench <- out$ann_return - out$bench_return
  out$beat_bench <- out$vs_bench > 0
  out[order(-out$alpha), ]
}

#' Compound annual growth rate from monthly returns.
annual_return <- function(r) {
  r <- r[is.finite(r)]
  if (!length(r)) return(NA_real_)
  prod(1 + r)^(12 / length(r)) - 1
}

#' Plain-language label for how strong the evidence of skill is.
confidence_label <- function(t) {
  cut(t, breaks = c(-Inf, 1, 1.5, 2, Inf), right = FALSE,
      labels = c("Weak", "Some", "Good", "Strong"))
}

empty_scores <- function() {
  data.frame(
    fund_id = character(), n_months = integer(), alpha = numeric(), alpha_se = numeric(),
    alpha_lo = numeric(), alpha_hi = numeric(), t_alpha = numeric(), r2 = numeric(),
    tracking_error = numeric(), avg_excess = numeric(), drift = numeric(),
    fund_name = character(), family = character(), style = character(), size = character(),
    exp_ratio = numeric(), tna = numeric(), index_fund = logical(), alive = logical(),
    style_label = character(), ticker = character(), search_label = character(),
    alpha_gross = numeric(), ann_return = numeric(),
    bench_return = numeric(), vs_bench = numeric(), beat_bench = logical(), stringsAsFactors = FALSE
  )
}

#' Filter scored funds down to the shortlist.
#'
#' @param scores output of score_funds().
#' @param styles character vector of styles to keep (Growth, Blend, Value).
#' @param sizes character vector of sizes to keep (Large, Mid, Small).
#' @param min_t minimum t-statistic on after-fee alpha.
#' @param min_tna minimum fund size in $ millions.
#' @param max_fee maximum expense ratio (annual decimal).
#' @param drift_limit funds with a drift score above this are flagged (not dropped).
#' @return ranked data frame (best after-fee alpha first) with a `rank` column.
make_shortlist <- function(scores, styles = c("Growth", "Blend", "Value"),
                           sizes = c("Large", "Mid", "Small"), min_t = 1.5,
                           min_tna = 0, max_fee = Inf, drift_limit = 0.3) {
  keep <- !scores$index_fund &
    scores$style %in% styles &
    scores$size %in% sizes &
    !is.na(scores$t_alpha) & scores$t_alpha >= min_t &
    (is.na(scores$tna) | scores$tna >= min_tna) &
    (is.na(scores$exp_ratio) | scores$exp_ratio <= max_fee)
  out <- scores[keep, , drop = FALSE]
  out <- out[order(-out$alpha), , drop = FALSE]
  out$rank <- seq_len(nrow(out))
  out$drift_flag <- !is.na(out$drift) & out$drift > drift_limit
  rownames(out) <- NULL
  out
}

#' Summary numbers for the headline and value boxes.
scorecard_summary <- function(scores, shortlist, styles, sizes, min_tna = 0, max_fee = Inf) {
  universe <- scores[!scores$index_fund & scores$style %in% styles & scores$size %in% sizes &
    (is.na(scores$tna) | scores$tna >= min_tna) &
    (is.na(scores$exp_ratio) | scores$exp_ratio <= max_fee), ]
  idx <- scores[scores$index_fund, ]
  list(
    n_universe = nrow(universe),
    share_beat = if (nrow(universe)) mean(universe$beat_bench) else NA_real_,
    n_beat = sum(universe$beat_bench),
    median_vs_bench = if (nrow(universe)) stats::median(universe$vs_bench) else NA_real_,
    bench_return = if (nrow(universe)) stats::median(universe$bench_return[universe$n_months == max(universe$n_months)]) else NA_real_,
    n_pass = nrow(shortlist),
    median_alpha_all = if (nrow(universe)) stats::median(universe$alpha) else NA_real_,
    share_positive = if (nrow(universe)) mean(universe$alpha > 0) else NA_real_,
    median_alpha_pass = if (nrow(shortlist)) stats::median(shortlist$alpha) else NA_real_,
    n_index = nrow(idx),
    median_alpha_index = if (nrow(idx)) stats::median(idx$alpha) else NA_real_,
    median_fee_index = if (nrow(idx)) stats::median(idx$exp_ratio) else NA_real_
  )
}
