# Step 2: clean the CRSP extracts, add Fama-French factors, and save the file the app uses.
#
# Run from the project root after 01_pull_wrds.R:
#   Rscript data-raw/02_build_scorecard_data.R
#
# Output: data/scorecard_data.rds (in .gitignore; keep the deployed app unlisted or
# password-protected because it contains fund-level returns derived from CRSP).
#
# Cleaning choices (each is explained in the app's Methodology tab):
#   1. Share classes are combined into one portfolio (crsp_portno). The portfolio's
#      monthly return is the average of its classes' returns, weighted by each class's
#      assets at the end of the previous month.
#   2. Style and size come from the portfolio's most common Lipper class.
#      Multi-cap funds are grouped with large-cap funds.
#   3. ETFs and variable-annuity/insurance funds are dropped. Funds flagged as index funds are kept but marked, and are
#      only used as the validation benchmark.
#   4. Incubation bias (Evans 2010): each portfolio's months before its assets first
#      reach $15 million are dropped, and so are its first 12 months of returns.
#   5. Dead funds are kept. CRSP is survivor-bias free, and the app marks closed funds.

library(dplyr)

for (f in list.files("R", full.names = TRUE)) source(f)

fund_summary <- readRDS("data-raw/cache/crsp_fund_summary.rds")
monthly <- readRDS("data-raw/cache/crsp_monthly.rds")

# ---- Factors (Kenneth R. French Data Library, free) --------------------------
factor_cache <- "data-raw/cache/ff_factors.rds"
if (file.exists(factor_cache)) {
  factors <- readRDS(factor_cache)
} else {
  # install.packages("frenchdata") if needed
  ff5 <- frenchdata::download_french_data("Fama/French 5 Factors (2x3)")$subsets$data[[1]]
  mom <- frenchdata::download_french_data("Momentum Factor (Mom)")$subsets$data[[1]]
  names(ff5) <- tolower(gsub("-", "", names(ff5)))   # date, mktrf, smb, hml, rmw, cma, rf
  names(mom) <- c("date", "umd")
  factors <- inner_join(ff5, mom, by = "date") |>
    mutate(across(-date, ~ as.numeric(.x) / 100),     # library reports percent
           date = ym_to_date(ym_index(as.Date(paste0(date, "01"), "%Y%m%d")))) |>
    select(date, mktrf, smb, hml, rmw, cma, umd, rf)
  saveRDS(factors, factor_cache)
}

# ---- Share-class characteristics --------------------------------------------
if (!"ticker" %in% names(fund_summary)) fund_summary$ticker <- NA_character_  # older pulls had no ticker
fund_summary <- fund_summary |>
  mutate(
    caldt = ym_to_date(ym_index(as.Date(caldt))),   # align to month end so it matches the monthly file
    # Funds without a portfolio id are treated as their own portfolio.
    port_id = ifelse(is.na(crsp_portno), paste0("F", crsp_fundno), paste0("P", crsp_portno)),
    is_etf = !is.na(et_flag) & et_flag %in% c("F", "N"),
    is_index = (!is.na(index_fund_flag) & index_fund_flag %in% c("B", "D", "E")) | lipper_class == "SPSP"
  )

# Drop ETFs, and funds sold only inside variable annuity or insurance contracts
# (individuals cannot buy them directly, and their fees are not comparable).
insurance_pattern <- "variable insurance|variable annuity|insurance products|variable series|insurance trust|annuity"
fund_summary <- fund_summary |>
  mutate(is_insurance = grepl(insurance_pattern, fund_name, ignore.case = TRUE))
message("Insurance/annuity share classes dropped: ", n_distinct(fund_summary$crsp_fundno[fund_summary$is_insurance]))
etf_classes <- unique(fund_summary$crsp_fundno[fund_summary$is_etf | fund_summary$is_insurance])
# Each share class gets its most recent non-missing portfolio id. Only classes that
# never have one are treated as their own portfolio.
class_port <- fund_summary |>
  arrange(crsp_fundno, caldt) |>
  group_by(crsp_fundno) |>
  summarise(
    port_id = if (any(!is.na(crsp_portno))) paste0("P", last(crsp_portno[!is.na(crsp_portno)])) else paste0("F", first(crsp_fundno)),
    .groups = "drop"
  )
# Classes with no portfolio id are often an old share class of a fund whose other
# classes do have one. Attach them to that fund when the fund name matches exactly one
# portfolio, so the fund is not counted twice.
base_names <- fund_summary |>
  arrange(crsp_fundno, caldt) |>
  group_by(crsp_fundno) |>
  summarise(base_name = trimws(sub(";.*$", "", last(fund_name))), .groups = "drop") |>
  inner_join(class_port, by = "crsp_fundno")
name_to_port <- base_names |>
  filter(startsWith(port_id, "P")) |>
  distinct(base_name, port_id) |>
  group_by(base_name) |>
  filter(n() == 1) |>
  ungroup()
class_port <- base_names |>
  left_join(name_to_port |> rename(matched_port = port_id), by = "base_name") |>
  mutate(port_id = ifelse(startsWith(port_id, "F") & !is.na(matched_port), matched_port, port_id)) |>
  select(crsp_fundno, port_id)
fund_summary <- fund_summary |> select(-port_id) |> inner_join(class_port, by = "crsp_fundno")
message("Share classes without any portfolio id: ", sum(startsWith(class_port$port_id, "F")), " of ", nrow(class_port))

# ---- Portfolio-level monthly returns ----------------------------------------
monthly <- monthly |>
  mutate(caldt = ym_to_date(ym_index(as.Date(caldt)))) |>   # align to month end
  filter(!crsp_fundno %in% etf_classes) |>
  inner_join(class_port, by = "crsp_fundno") |>
  arrange(crsp_fundno, caldt) |>
  group_by(crsp_fundno) |>
  mutate(tna_lag = lag(mtna)) |>
  ungroup()

# Data errors: a diversified U.S. stock fund cannot gain or lose more than about 60% in a
# month. CRSP has a few share-class months far outside that (e.g. +2,000%), and one of
# them can swamp an equal-weighted average, so they are dropped.
bad <- !is.na(monthly$mret) & (monthly$mret > 0.6 | monthly$mret < -0.6)
message("Share-class months dropped as data errors (monthly return beyond +/-60%): ", sum(bad))
monthly <- monthly[!bad, ]

port_ret <- monthly |>
  filter(!is.na(mret)) |>
  group_by(port_id, caldt) |>
  summarise(
    # Asset-weighted return across classes; equal weight if no class has lagged TNA.
    ret = if (any(!is.na(tna_lag) & tna_lag > 0)) {
      w <- ifelse(!is.na(tna_lag) & tna_lag > 0, tna_lag, 0)
      sum(mret * w) / sum(w)
    } else mean(mret),
    tna = sum(mtna, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(port_id, caldt)

# Incubation filter.
port_ret <- port_ret |>
  group_by(port_id) |>
  mutate(
    reached_15m = cumsum(tna >= 15) > 0,
    month_no = row_number()
  ) |>
  filter(reached_15m, month_no > 12) |>
  ungroup() |>
  select(port_id, date = caldt, ret, tna)

# ---- Portfolio characteristics ----------------------------------------------
mode_of <- function(x) { x <- x[!is.na(x)]; if (!length(x)) NA_character_ else names(sort(table(x), decreasing = TRUE))[1] }

size_map <- c(LC = "Large", ML = "Large", MC = "Mid", SC = "Small", SP = "Large")
style_map <- c(G = "Growth", C = "Blend", V = "Value", S = "Blend")

ports <- fund_summary |>
  filter(!is_etf, !is_insurance) |>
  left_join(monthly |> distinct(crsp_fundno, caldt, mtna), by = c("crsp_fundno", "caldt")) |>
  # If a summary date has no matching monthly TNA, fall back to the summary file's own TNA.
  mutate(mtna = coalesce(mtna, as.numeric(tna_latest))) |>
  group_by(port_id) |>
  summarise(
    lipper = mode_of(lipper_class),
    fund_name = sub(";.*$", "", last(fund_name[order(caldt)])),   # drop the share-class suffix
    family = last(mgmt_name[order(caldt)]),
    exp_ratio = {
      w <- ifelse(is.na(mtna), 0, mtna)
      ok <- !is.na(exp_ratio) & exp_ratio > 0
      if (any(ok & w > 0)) sum(exp_ratio[ok] * w[ok]) / sum(w[ok]) else if (any(ok)) mean(exp_ratio[ok]) else NA_real_
    },
    index_fund = any(is_index),
    # Ticker of the fund's largest share class on its latest date (blank if CRSP has none).
    ticker = {
      ok <- caldt == max(caldt) & !is.na(ticker) & nzchar(ticker)
      if (any(ok)) ticker[ok][which.max(coalesce(mtna[ok], 0))] else NA_character_
    },
    .groups = "drop"
  ) |>
  mutate(
    size = unname(size_map[substr(lipper, 1, 2)]),
    style = unname(style_map[substr(lipper, 3, 3)])
  )

# ---- Benchmark: the Vanguard 500 Index Fund ------------------------------------
# An S&P 500 index fund with dividends reinvested, after its small fee: what an investor
# would actually have earned from "a cheap S&P 500 index fund". If the optional S&P 500
# index file was downloaded, the app uses that instead.
v500 <- ports |>
  filter(index_fund, grepl("vanguard", fund_name, ignore.case = TRUE),
         grepl("500 index", fund_name, ignore.case = TRUE),
         !grepl("value|growth|equal|esg|social|ex-|mid|small", fund_name, ignore.case = TRUE)) |>
  inner_join(port_ret |> count(port_id, name = "n_months"), by = "port_id") |>
  arrange(desc(n_months))
index_file <- "data-raw/cache/crsp_sp500_index.rds"
if (file.exists(index_file)) {
  sp500 <- readRDS(index_file) |>
    transmute(date = ym_to_date(ym_index(as.Date(caldt))), sp500 = as.numeric(sp500_total))
  bench_name <- "S&P 500"
  bench_source <- "S&P 500 total return (CRSP S&P 500 universe index, with dividends)"
} else {
  if (!nrow(v500)) stop("Could not find the Vanguard 500 Index Fund in the CRSP data to use as the benchmark.")
  message("Benchmark: ", v500$fund_name[1], " (", v500$port_id[1], ", ", v500$n_months[1], " months)")
  sp500 <- port_ret |> filter(port_id == v500$port_id[1]) |> transmute(date, sp500 = ret)
  bench_name <- "S&P 500 (Vanguard 500 Index Fund)"
  bench_source <- paste0("Vanguard 500 Index Fund (", v500$fund_name[1], "), net of its fee, from the CRSP mutual fund data")
}
factors <- factors |> select(-any_of("sp500")) |> inner_join(sp500, by = "date")

last_month <- max(port_ret$date)
latest <- port_ret |>
  group_by(port_id) |>
  summarise(tna = last(tna), alive = last(date) == last_month, .groups = "drop")

funds <- ports |>
  inner_join(latest, by = "port_id") |>
  filter(!is.na(style), !is.na(size)) |>
  transmute(fund_id = port_id, fund_name, family, style, size, exp_ratio, tna, index_fund, alive, ticker,
            sp500_index = index_fund & lipper == "SPSP")

returns <- port_ret |>
  filter(port_id %in% funds$fund_id) |>
  transmute(fund_id = port_id, date, ret)

out <- list(
  funds = as.data.frame(funds),
  returns = as.data.frame(returns),
  factors = as.data.frame(factors |> filter(date >= min(returns$date), date <= max(returns$date))),
  meta = list(
    source = "crsp",
    bench_name = bench_name,
    bench_source = bench_source,
    description = "CRSP Survivor-Bias-Free US Mutual Fund Database (WRDS); factors from the Kenneth R. French Data Library.",
    built = as.character(Sys.Date()),
    start = as.character(min(returns$date)),
    end = as.character(max(returns$date))
  )
)

# Fail loudly here rather than in the app.
prepared <- prepare_scorecard_data(out)

# Precompute the slow "do past winners keep winning?" summary, averaged over every
# year-end in the data (takes a minute or two on the full CRSP universe).
message("Computing the past-winners summary across all years...")
out$meta$persistence <- persistence_summary(prepared, model = "FF5")
message("Median expense ratio (asset-weighted within each fund): ",
        round(100 * stats::median(out$funds$exp_ratio, na.rm = TRUE), 2), "%; funds missing a fee: ",
        sum(is.na(out$funds$exp_ratio)))
dir.create("data", showWarnings = FALSE)
saveRDS(out, "data/scorecard_data.rds")
message("Saved data/scorecard_data.rds: ", nrow(out$funds), " funds (", sum(out$funds$index_fund),
        " index), ", nrow(out$returns), " fund-months, ", out$meta$start, " to ", out$meta$end)
