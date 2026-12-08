# Build the simulated demo dataset that ships with the app.
# Run from the project root:  Rscript data-raw/00_make_demo_data.R

for (f in list.files("R", full.names = TRUE)) source(f)

demo <- simulate_scorecard_data(n_active = 400, n_index = 12, seed = 11)  # seed chosen so the latest period resembles real markets
demo$truth <- NULL  # the app does not need the true parameters
# Precompute the slow "do past winners keep winning?" summary (averaged over every year).
demo$meta$persistence <- persistence_summary(prepare_scorecard_data(demo), model = "FF5")
dir.create("data", showWarnings = FALSE)
saveRDS(demo, "data/demo_data.rds")
message("Saved data/demo_data.rds: ", nrow(demo$funds), " funds, ", nrow(demo$returns), " fund-months.")
