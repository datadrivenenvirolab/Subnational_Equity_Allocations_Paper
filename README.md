# From countries to cities: assessing climate ambition with a multi-level fair-share allocation framework

Authors: Yann Robiou du Pont, Diego Manya, Kaihui Song,Håvard Haarstad, Angel Hsu

## Instructions
The scripts expect the repository in `~/GitHub/Subnational_Equity_Allocations_Paper/` (change `setwd()` otherwise).

1) Run the following scripts, in this order, to replicate the fair-share allocation:
- "src\R\run_fairshare.R": country and Administrative 1 Level allocation (runs "src\R\fairshare_results.R")
- "src\R\run_fairshare_UESI.R": City level allocation (runs "src\R\fairshare_results_UESI.R")

2) Run Script "src\R\run_fairshare_plots.R" for plot replication (runs "src\R\fairshare_LD_plots.R"). It needs the GADM 4.1 map files "GADM_SOV.gpkg" and "gadm_410-levels_ADM_0_1.gpkg", which are too large for the repository: download them from the assets of the latest [release](https://github.com/datadrivenenvirolab/Subnational_Equity_Allocations_Paper/releases) into "data".

Each script runs the base years 1970 and 1990 for three ScenarioMIP (CMIP7) marker scenarios:

| Suffix | Marker | Model |
|---|---|---|
| `_VLow` | Very Low (VL) | REMIND-MAgPIE |
| `_Low` | Low (L) | MESSAGEix |
| `_Med` | Medium (M) | IMAGE |

Results are saved in "results\<base year>" and plots in "plots\<base year>".

## Data
### Input data
1) POP_YYYY_YYYY_GADM_1.parquet and POP_YYYY_YYYY_UESI.parquet : Files with that structure include Population data derived from raster sources for Regions (GDAM_1) and cities (UESI)<sup>45,46,47</sup>.
2) GDP_1970_2100_GADM_1.parquet and GDP_1970_2100_UESI.parquet: GDP data from raster sources for Regions (GDAM_1) and cities (UESI)<sup>48</sup>.
3) ScenarioMIP_v0.1_global.xlsx: Global ScenarioMIP v0.1 (CMIP7) scenarios, from the ScenarioMIP Explorer (https://scenariomip.apps.ece.iiasa.ac.at/), which sets the terms of use of these data. "src\R\build_scenariomip_inputs.R" derives from it, for the marker scenarios VL, L and M:
   - scenariomip\<marker>_terms.csv: emission terms as reported by the models
   - scenariomip\<marker>_net_wo_lulucf.csv: net, positive and negative emissions without LULUCF, bunkers and aviation (input of the allocation)
4) edgar_emissions_TOTAL_ADM1.parquet and edgar_emissions_TOTAL_UESI.parquet: Correspond to the territorial emissions timeseries extracted from EDGAR for Regions (GDAM_1) and cities (UESI)<sup>42,43</sup>.
5) ndc_final_exclude_hotair.csv: Country mitigation targets based on the NDC<sup>49</sup>
6) target_city_focus.csv and target_region_focus.csv: Target mitigation data for subnational entities<sup>1</sup>.
7) WB_class.csv: World Bank classification for income and geographical regions
8) uesi_city_gdam.csv and area_D_cities.csv: Region (GDAM_1) of each city (UESI), and city locations for the maps
9) gadm_sov_state.csv: Sovereign state of each GADM territory
