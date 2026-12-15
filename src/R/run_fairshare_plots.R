# Make the plots (src/R/fairshare_LD_plots.R) for each historical base year.
# Needs the outputs of src/R/run_fairshare.R and src/R/run_fairshare_UESI.R, and the GADM map files
# GADM_SOV.gpkg and gadm_410-levels_ADM_0_1.gpkg in data/. The map files are too large for the
# repository: download them from the assets of the latest release,
# https://github.com/datadrivenenvirolab/Subnational_Equity_Allocations_Paper/releases
# Plots go to plots/<base_year>/; target tables (ndc_targets_country.csv, regions_targets.csv,
# city_targets.csv) go to results/<base_year>/.

setwd("~/GitHub/Subnational_Equity_Allocations_Paper/")

maps <- c("data/GADM_SOV.gpkg", "data/gadm_410-levels_ADM_0_1.gpkg")
if (!all(file.exists(maps))) stop("The plots need ", paste(maps[!file.exists(maps)], collapse = ", "),
                                     ": download from https://github.com/datadrivenenvirolab/Subnational_Equity_Allocations_Paper/releases")

for (base_year in c(1970, 1990)) {
  run_env <- new.env()
  run_env$out_dir  <- paste0("results/", base_year, "/")
  run_env$plot_dir <- paste0("plots/", base_year, "/")
  dir.create(run_env$plot_dir, showWarnings = FALSE, recursive = TRUE)
  message("Plotting base year ", base_year, " -> ", run_env$plot_dir)
  # print.eval = TRUE auto-prints top-level ggplot() calls (as when running line by line),
  # otherwise the Cairo() ... dev.off() plots without print() are saved empty
  source("src/R/fairshare_LD_plots.R", local = run_env, print.eval = TRUE)
}
