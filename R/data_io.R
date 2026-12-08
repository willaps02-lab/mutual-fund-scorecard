# Load the data the app runs on.
#
# The app prefers the real dataset built by data-raw/02_build_scorecard_data.R
# (data/scorecard_data.rds). If that file is not there, it falls back to the
# simulated demo data so the app always opens with a result.

load_scorecard_data <- function(dir = "data") {
  real <- file.path(dir, "scorecard_data.rds")
  demo <- file.path(dir, "demo_data.rds")
  path <- if (file.exists(real)) real else demo
  if (!file.exists(path)) stop("No data found. Run data-raw/00_make_demo_data.R first.")
  prepare_scorecard_data(readRDS(path))
}
