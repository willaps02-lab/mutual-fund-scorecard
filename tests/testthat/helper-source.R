# Load the app's functions from R/ so the tests run without installing a package.
root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
for (f in list.files(file.path(root, "R"), pattern = "\\.R$", full.names = TRUE)) source(f)

# One shared simulated dataset; every fund's true alpha and betas are known.
sim_raw <- simulate_scorecard_data(n_active = 300, n_index = 10, seed = 42)
sim <- prepare_scorecard_data(sim_raw)
