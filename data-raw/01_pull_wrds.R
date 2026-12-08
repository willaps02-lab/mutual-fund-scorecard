# Step 1: pull CRSP mutual fund data from WRDS.
#
# Run from the project root:  Rscript data-raw/01_pull_wrds.R
#
# Before running:
#   * Put your WRDS username in .Renviron as WRDS_USER=yourname (see .Renviron.example).
#   * Put your password in ~/.pgpass (see the WRDS R guide). Never put it in code.
#   * Output goes to data-raw/cache/, which is in .gitignore. CRSP data is licensed
#     to Villanova for academic use and must not be committed or published.
#
# Tables used (CRSP Survivor-Bias-Free US Mutual Fund Database):
#   crsp.fund_summary2         share-class characteristics by date: portfolio id, name, ticker,
#                              management company, TNA, expense ratio, objective codes,
#                              Lipper class, index and ETF flags
#   crsp.monthly_tna_ret_nav   monthly return (net of fees), TNA and NAV per share class
#   crsp.msp500 (optional)     S&P 500 index total return, if your subscription includes CRSP index tables
# If a column name differs in your WRDS version, check with:
#   DBI::dbListFields(wrds, DBI::Id(schema = "crsp", table = "fund_summary2"))

library(DBI)
library(RPostgres)
library(dplyr)
library(dbplyr)

start_date <- as.Date("1999-01-01")  # a year before the app's window so incubation months can be dropped
end_date <- as.Date("2025-12-31")

# U.S. diversified equity Lipper classes kept in the app, plus S&P 500 index funds for validation.
lipper_keep <- c(
  "LCGE", "LCCE", "LCVE",  # large-cap growth / core / value
  "MLGE", "MLCE", "MLVE",  # multi-cap growth / core / value
  "MCGE", "MCCE", "MCVE",  # mid-cap growth / core / value
  "SCGE", "SCCE", "SCVE",  # small-cap growth / core / value
  "SPSP"                   # S&P 500 index funds
)

wrds <- dbConnect(
  Postgres(),
  host = "wrds-pgdata.wharton.upenn.edu",
  port = 9737,
  dbname = "wrds",
  sslmode = "require",
  user = Sys.getenv("WRDS_USER")
)

# Filter in SQL so only the funds we need leave the server.
summary_remote <- tbl(wrds, in_schema("crsp", "fund_summary2")) |>
  filter(caldt >= start_date, caldt <= end_date, lipper_class %in% lipper_keep) |>
  select(crsp_fundno, caldt, crsp_portno, fund_name, mgmt_name, tna_latest, exp_ratio,
         crsp_obj_cd, lipper_class, index_fund_flag, et_flag, any_of("ticker"))

fund_summary <- collect(summary_remote)
message("fund_summary2 rows: ", nrow(fund_summary), "; share classes: ", n_distinct(fund_summary$crsp_fundno))

monthly <- tbl(wrds, in_schema("crsp", "monthly_tna_ret_nav")) |>
  filter(caldt >= start_date, caldt <= end_date) |>
  semi_join(summary_remote |> distinct(crsp_fundno), by = "crsp_fundno") |>
  select(crsp_fundno, caldt, mret, mtna) |>
  collect()
message("monthly rows: ", nrow(monthly))

# Save the big downloads now, so nothing is lost if an optional step below fails.
dir.create("data-raw/cache", showWarnings = FALSE, recursive = TRUE)
saveRDS(fund_summary, "data-raw/cache/crsp_fund_summary.rds")
saveRDS(monthly, "data-raw/cache/crsp_monthly.rds")

# Benchmark. The app compares every fund with the Vanguard 500 Index Fund, an S&P 500
# index fund whose returns are already in the mutual fund data above (dividends
# reinvested, after its small fee). That is exactly "a cheap S&P 500 index fund".
# Optional: if your WRDS subscription includes CRSP's index tables, also save the S&P 500
# total return itself (crsp.msp500 vwretd). Many schools do not have access; that is fine.
old_sp <- "data-raw/cache/crsp_sp500.rds"
if (file.exists(old_sp)) file.remove(old_sp)   # never reuse an old price-only file
tryCatch({
  sp_fields <- DBI::dbListFields(wrds, DBI::Id(schema = "crsp", table = "msp500"))
  sp_date <- intersect(c("caldt", "date"), sp_fields)[1]
  sp500 <- tbl(wrds, in_schema("crsp", "msp500")) |>
    select(caldt = all_of(sp_date), sp500_total = vwretd) |>
    filter(caldt >= start_date, caldt <= end_date) |>
    collect()
  saveRDS(sp500, "data-raw/cache/crsp_sp500_index.rds")
  message("Also saved the S&P 500 index total return (", nrow(sp500), " months).")
}, error = function(e) {
  message("No access to CRSP's S&P 500 index table (", conditionMessage(e), "). ",
          "That is fine: the app uses the Vanguard 500 Index Fund as its benchmark.")
})

dbDisconnect(wrds)

message("Saved CRSP extracts to data-raw/cache/.")
message("Done. Next: Rscript data-raw/02_build_scorecard_data.R")
