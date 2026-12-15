# Run the country and region fair share allocation (src/R/fairshare_results.R) for each
# historical base year and ScenarioMIP marker scenario.
#
# Scenarios (data/scenariomip/<code>_net_wo_lulucf.csv):
#   VLow -> Very Low marker (VL, REMIND-MAgPIE)
#   Low  -> Low marker      (L,  MESSAGEix)
#   Med  -> Medium marker   (M,  IMAGE)
#
# Outputs go to results/<base_year>/ with the scenario suffix, e.g.
#   results/1990/GBL_emissions_2020_2100_Low.parquet

setwd("~/GitHub/Subnational_Equity_Allocations_Paper/")

scenarios <- c(VLow = "VL", Low = "L", Med = "M")

run_fairshare <- function(base_year, scenario) {
  run_env <- new.env()
  run_env$base_year   <- base_year
  run_env$scen_code   <- scenarios[[scenario]]
  run_env$scen_suffix <- paste0("_", scenario)
  run_env$out_dir     <- paste0("results/", base_year, "/")

  message("Running base year ", base_year, ", scenario ", scenario, " (", run_env$scen_code, ") -> ", run_env$out_dir)
  source("src/R/fairshare_results.R", local = run_env)
  invisible(run_env)
}

for (base_year in c(1970, 1990)) {
  for (scenario in names(scenarios)) {
    run_fairshare(base_year, scenario)
  }
}
