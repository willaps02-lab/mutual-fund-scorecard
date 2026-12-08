# Factor models and alpha estimation.

#' Factor columns used by each model.
#'
#' CAPM: market only. FF3: Fama-French (1993). Carhart: FF3 + momentum (1997).
#' FF5: Fama-French (2015). FF5 + Mom: FF5 plus momentum.
factor_sets <- function() {
  list(
    "CAPM"     = c("mktrf"),
    "FF3"      = c("mktrf", "smb", "hml"),
    "Carhart"  = c("mktrf", "smb", "hml", "umd"),
    "FF5"      = c("mktrf", "smb", "hml", "rmw", "cma"),
    "FF5 + Mom" = c("mktrf", "smb", "hml", "rmw", "cma", "umd")
  )
}

#' Plain-English description of what each model strips out before measuring skill.
model_descriptions <- c(
  "CAPM" = "Removes the market only. A fund that just rides the stock market gets no credit.",
  "FF3" = "Also removes size and value tilts, so a small-cap or value fund is not credited for its style.",
  "Carhart" = "FF3 plus momentum, so buying recent winners is not counted as skill. The classic mutual fund test.",
  "FF5" = "FF3 plus profitability and investment tilts. A strict, modern test. Recommended.",
  "FF5 + Mom" = "All six factors. The strictest test: only what nothing else explains counts as skill."
)

#' Plain-English names for factor columns.
factor_labels <- c(
  mktrf = "Market", smb = "Size (small minus big)", hml = "Value (high minus low B/M)",
  rmw = "Profitability (robust minus weak)", cma = "Investment (conservative minus aggressive)",
  umd = "Momentum (winners minus losers)"
)

#' Fit y = alpha + X b + e by OLS with Newey-West (HAC) standard errors.
#'
#' @param y numeric vector of monthly excess returns.
#' @param X numeric matrix of factor returns, one column per factor.
#' @param nw_lags number of Newey-West lags (0 gives White robust errors).
#' @return list with coef, se, t (named, first element "alpha"), n, r2,
#'   resid_sd and fitted values; or NULL if there is too little data.
fit_factor_model <- function(y, X, nw_lags = 3L) {
  y <- as.numeric(y)
  X <- as.matrix(X)
  ok <- stats::complete.cases(y, X)
  y <- y[ok]
  X <- X[ok, , drop = FALSE]
  n <- length(y)
  k <- ncol(X) + 1L
  if (n < k + 2L) return(NULL)

  Z <- cbind(alpha = 1, X)
  fit <- stats::lm.fit(Z, y)
  b <- fit$coefficients
  if (anyNA(b)) return(NULL)
  e <- fit$residuals

  ZtZ_inv <- tryCatch(solve(crossprod(Z)), error = function(err) NULL)
  if (is.null(ZtZ_inv)) return(NULL)

  # Meat of the sandwich: sum e_t^2 z_t z_t' plus Bartlett-weighted autocovariances.
  Ze <- Z * e
  S <- crossprod(Ze)
  L <- min(as.integer(nw_lags), n - 1L)
  if (L > 0) {
    for (l in seq_len(L)) {
      w <- 1 - l / (L + 1)
      G <- crossprod(Ze[(l + 1):n, , drop = FALSE], Ze[1:(n - l), , drop = FALSE])
      S <- S + w * (G + t(G))
    }
  }
  V <- ZtZ_inv %*% S %*% ZtZ_inv * n / (n - k)
  se <- sqrt(pmax(diag(V), 0))
  names(b) <- names(se) <- colnames(Z)

  tss <- sum((y - mean(y))^2)
  list(
    coef = b,
    se = se,
    t = b / se,
    n = n,
    k = k,
    r2 = if (tss > 0) 1 - sum(e^2) / tss else NA_real_,
    resid_sd = stats::sd(e),
    fitted = as.numeric(Z %*% b)
  )
}

#' Annualise a monthly alpha estimate and build a confidence interval.
#'
#' Alpha is reported as a simple annual rate (12 x monthly), which is the
#' standard convention in the fund-performance literature.
annualise_alpha <- function(alpha_m, se_m, n, k, level = 0.95) {
  crit <- stats::qt(1 - (1 - level) / 2, df = pmax(n - k, 1))
  list(
    alpha = 12 * alpha_m,
    se = 12 * se_m,
    lo = 12 * (alpha_m - crit * se_m),
    hi = 12 * (alpha_m + crit * se_m)
  )
}
