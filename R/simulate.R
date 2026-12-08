# Simulated demo data.
#
# The app ships with this so it runs before the WRDS pipeline is built, and the
# tests use it because every fund's true alpha and betas are known. All fund
# names are fictional ("Demo ... Fund 001") so nobody mistakes them for real funds.

#' @param n_active number of actively managed funds.
#' @param n_index number of index funds (used as a validation benchmark).
#' @return list(funds, returns, factors, meta, truth) in the format expected by
#'   prepare_scorecard_data(). `truth` holds the true parameters for testing.
simulate_scorecard_data <- function(n_active = 400L, n_index = 12L,
                                    start = "2000-01-31", end = "2025-12-31", seed = 2121L) {
  set.seed(seed)
  dates <- month_ends(start, end)
  n_t <- length(dates)

  # Factor returns with realistic monthly means and volatilities.
  factors <- data.frame(
    date = dates,
    mktrf = stats::rnorm(n_t, 0.0065, 0.045),
    # Like the real data, small and value stocks lag in the final decade.
    smb = stats::rnorm(n_t, ifelse(seq_len(n_t) > n_t - 120, -0.0035, 0.0020), 0.030),
    hml = stats::rnorm(n_t, ifelse(seq_len(n_t) > n_t - 120, -0.0025, 0.0030), 0.030),
    rmw = stats::rnorm(n_t, 0.0010, 0.022),
    cma = stats::rnorm(n_t, 0.0005, 0.020),
    umd = stats::rnorm(n_t, 0.0030, 0.045),
    rf = pmax(0, 0.0015 + 0.0012 * sin(seq_len(n_t) / 40))
  )
  # Simulated S&P 500: large-cap stocks, so slightly negative size exposure.
  factors$sp500 <- factors$rf + factors$mktrf - 0.15 * factors$smb + stats::rnorm(n_t, 0, 0.002)
  X <- as.matrix(factors[, c("mktrf", "smb", "hml", "rmw", "cma", "umd")])

  n <- n_active + n_index
  is_index <- c(rep(FALSE, n_active), rep(TRUE, n_index))
  style <- c(sample(c("Growth", "Blend", "Value"), n_active, TRUE), rep("Blend", n_index))
  size <- c(sample(c("Large", "Mid", "Small"), n_active, TRUE, prob = c(0.5, 0.25, 0.25)), rep("Large", n_index))
  exp_ratio <- ifelse(is_index, round(stats::runif(n, 0.0003, 0.0010), 4), round(stats::runif(n, 0.0040, 0.0120), 4))
  skill <- ifelse(is_index, 0, stats::rnorm(n, 0, 0.012))       # true annual gross alpha
  alpha_net <- skill - exp_ratio                                 # what investors actually get

  betas <- cbind(
    mktrf = ifelse(is_index, 1, stats::rnorm(n, 1, 0.08)),
    smb = ifelse(is_index, -0.15, c(Large = -0.15, Mid = 0.25, Small = 0.70)[size] + stats::rnorm(n, 0, 0.10)),
    hml = ifelse(is_index, 0, c(Growth = -0.35, Blend = 0, Value = 0.40)[style] + stats::rnorm(n, 0, 0.10)),
    rmw = ifelse(is_index, 0, stats::rnorm(n, 0.10, 0.10)),
    cma = ifelse(is_index, 0, stats::rnorm(n, 0, 0.10)),
    umd = ifelse(is_index, 0, stats::rnorm(n, 0.02, 0.05))
  )
  idio_sd <- ifelse(is_index, 0.0015, stats::runif(n, 0.006, 0.016))

  # Fund lifetimes: most funds exist from the start, some launch later.
  # Funds with low skill are more likely to close, which creates the
  # survivorship problem the real data has.
  birth <- ifelse(is_index | stats::runif(n) < 0.55, 1L, sample.int(n_t - 36L, n, TRUE))
  dies <- !is_index & stats::runif(n) < stats::plogis(-1.6 - 90 * skill)
  death <- ifelse(dies, pmin(n_t, birth + 36L + sample.int(150L, n, TRUE)), n_t)
  death[death <= birth + 24L] <- n_t

  # A few funds drift: over the last 10 years their value loading moves
  # steadily away from their stated style.
  drifter <- !is_index & stats::runif(n) < 0.08
  drift_size <- ifelse(drifter, sample(c(-0.8, 0.8), n, TRUE), 0)
  drift_path <- pmax(0, (seq_len(n_t) - (n_t - 120)) / 120)

  families <- paste("Demo Family", LETTERS[1:12])
  fund_id <- sprintf("D%04d", seq_len(n))
  fund_name <- ifelse(
    is_index,
    sprintf("Demo Large-Cap Index Fund %02d", seq_len(n) - n_active),
    sprintf("Demo %s-Cap %s Fund %03d", size, style, seq_len(n))
  )

  ret_list <- lapply(seq_len(n), function(i) {
    t_idx <- birth[i]:death[i]
    b <- matrix(betas[i, ], nrow = length(t_idx), ncol = 6, byrow = TRUE)
    b[, 3] <- b[, 3] + drift_size[i] * drift_path[t_idx]
    r <- factors$rf[t_idx] + alpha_net[i] / 12 + rowSums(X[t_idx, ] * b) + stats::rnorm(length(t_idx), 0, idio_sd[i])
    data.frame(fund_id = fund_id[i], date = dates[t_idx], ret = r)
  })
  returns <- do.call(rbind, ret_list)

  funds <- data.frame(
    fund_id = fund_id,
    fund_name = fund_name,
    family = ifelse(is_index, "Demo Index Co.", sample(families, n, TRUE)),
    style = style,
    size = size,
    exp_ratio = exp_ratio,
    tna = round(exp(stats::rnorm(n, log(ifelse(is_index, 20000, 600)), 1.2)), 1),
    index_fund = is_index,
    alive = death == n_t,
    ticker = sprintf("DEMO%03d", seq_len(n)),
    stringsAsFactors = FALSE
  )

  list(
    funds = funds,
    returns = returns,
    factors = factors,
    meta = list(
      source = "demo",
      bench_name = "S&P 500 (simulated)",
      description = "Simulated demo data. Fund names, returns and factors are fictional.",
      built = as.character(Sys.Date()),
      start = as.character(min(dates)),
      end = as.character(max(dates))
    ),
    truth = data.frame(fund_id = fund_id, skill = skill, alpha_net = alpha_net, betas, drifter = drifter)
  )
}
