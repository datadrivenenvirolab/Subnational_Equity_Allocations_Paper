# Run the city (UESI) fair share allocation (src/R/fairshare_results_UESI.R) for each
# historical base year and scenario. Needs the outputs of src/R/run_fairshare.R.
# Outputs go to results/<base_year>/ with the scenario suffix, e.g.
#   results/1990/UESI_fairshare_capacity_city_emissions_1970_2100_Low.parquet

setwd("~/GitHub/Subnational_Equity_Allocations_Paper/")

run_fairshare_uesi <- function(base_year, scenario) {
  run_env <- new.env()
  run_env$base_year   <- base_year
  run_env$scen_suffix <- paste0("_", scenario)
  run_env$out_dir     <- paste0("results/", base_year, "/")

  regional_input <- paste0(run_env$out_dir, "ADM1_fairshare_capacity_region_emissions_1970_2100_wide",
                           run_env$scen_suffix, ".parquet")
  if (!file.exists(regional_input)) stop("Missing ", regional_input, ": run src/R/run_fairshare.R first")

  message("Running UESI base year ", base_year, ", scenario ", scenario, " -> ", run_env$out_dir)
  source("src/R/fairshare_results_UESI.R", local = run_env)
  invisible(run_env)
}

for (base_year in c(1970, 1990)) {
  for (scenario in c("VLow", "Low", "Med")) {
    run_fairshare_uesi(base_year, scenario)
  }
}
