# Extract the ScenarioMIP v0.1 (CMIP7) terms for net emissions without LULUCF, bunkers and
# aviation, and its split into positive and negative emissions, for the marker scenarios
# Very Low (VL), Low (L) and Medium (M).
#
# Output: data/scenariomip/<CODE>_terms.csv, one per marker, in the layout of
# the IAMC format:
#   Model | Scenario | Region | Variable | Unit | 2005 ... 2100 (5-yr steps)
# Variables are written as reported by the model (not combined). A variable the model does not
# report is written as an empty row; treat it as 0 when combining.
#
# Balance (AR4 GWP: CH4 x 25, N2O x 298, N2O reported in kt):
#   net      = Emissions|CO2 - Emissions|CO2|AFOLU
#              - CO2 bunkers - Emissions|CO2|Energy|Demand|Transportation|Domestic Aviation
#              + 25 * (Emissions|CH4 - Emissions|CH4|AFOLU|Land - Emissions|CH4|Energy|Demand|Bunkers)
#              + 298/1000 * (Emissions|N2O - Emissions|N2O|AFOLU|Land - Emissions|N2O|Energy|Demand|Bunkers)
#   positive = Gross Emissions|CO2|Energy and Industrial Processes
#              + Emissions|CO2|Waste + Emissions|CO2|Product Use + Emissions|CO2|Other
#              - CO2 bunkers - Emissions|CO2|Energy|Demand|Transportation|Domestic Aviation
#              + the same CH4 and N2O terms as net
#   negative = (Gross Emissions|CO2|Energy and Industrial Processes
#               - Emissions|CO2|Energy and Industrial Processes)
#              - Emissions|CO2|Other Capture and Removal                  (reported <= 0)
#   net      = positive - negative
#   CO2 bunkers = Emissions|CO2|Energy|Demand|Bunkers
#                 (International Aviation + International Shipping where the total is missing)
#   MESSAGE (L) does not report Domestic Aviation.
#
# Raw file: data/ScenarioMIP_v0.1_global.xlsx, from the ScenarioMIP Explorer
# (https://scenariomip.apps.ece.iiasa.ac.at/); see its terms of use before reusing the data.
# Run from the repository root.

library(readxl)
library(dplyr)
library(tidyr)
library(readr)

raw_file  <- "data/ScenarioMIP_v0.1_global.xlsx"
out_dir   <- "data/scenariomip"
out_years <- as.character(seq(2005, 2100, 5))
codes     <- c("VL", "L", "M")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

terms <- tribble(
  ~Variable,                                                       ~Unit,
  "Emissions|CO2",                                                 "Mt CO2/yr",
  "Emissions|CO2|AFOLU",                                           "Mt CO2/yr",
  "Gross Emissions|CO2|Energy and Industrial Processes",           "Mt CO2/yr",
  "Emissions|CO2|Energy and Industrial Processes",                 "Mt CO2/yr",
  "Emissions|CO2|Waste",                                           "Mt CO2/yr",
  "Emissions|CO2|Product Use",                                     "Mt CO2/yr",
  "Emissions|CO2|Other",                                           "Mt CO2/yr",
  "Emissions|CO2|Other Capture and Removal",                       "Mt CO2/yr",
  "Emissions|CO2|Energy|Demand|Bunkers",                           "Mt CO2/yr",
  "Emissions|CO2|Energy|Demand|Bunkers|International Aviation",    "Mt CO2/yr",
  "Emissions|CO2|Energy|Demand|Bunkers|International Shipping",    "Mt CO2/yr",
  "Emissions|CO2|Energy|Demand|Transportation|Domestic Aviation",  "Mt CO2/yr",
  "Emissions|CH4",                                                 "Mt CH4/yr",
  "Emissions|CH4|AFOLU|Land",                                      "Mt CH4/yr",
  "Emissions|CH4|Energy|Demand|Bunkers",                           "Mt CH4/yr",
  "Emissions|N2O",                                                 "kt N2O/yr",
  "Emissions|N2O|AFOLU|Land",                                      "kt N2O/yr",
  "Emissions|N2O|Energy|Demand|Bunkers",                           "kt N2O/yr"
)

# Marker scenarios VL, L, M
markers <- read_excel(raw_file, sheet = "meta") %>%
  filter(!is.na(`ScenarioMIP Marker`)) %>%
  transmute(Model, Scenario, code = sub(".*\\((.*)\\)", "\\1", `ScenarioMIP Marker`)) %>%
  filter(code %in% codes)

data <- read_excel(raw_file, sheet = "data") %>%
  inner_join(markers, by = c("Model", "Scenario")) %>%
  filter(Region == "World", Variable %in% terms$Variable)

# one row per marker and term, missing terms kept as empty rows
out <- markers %>%
  mutate(Region = "World") %>%
  cross_join(terms) %>%
  left_join(data %>% select(code, Variable, any_of(out_years)), by = c("code", "Variable"))
out[setdiff(out_years, names(out))] <- NA_real_

out %>%
  mutate(Variable = factor(Variable, levels = terms$Variable)) %>%
  arrange(code, Variable) %>%
  select(code, Model, Scenario, Region, Variable, Unit, all_of(out_years)) %>%
  group_by(code) %>%
  group_walk(~ write_csv(.x, file.path(out_dir, paste0(.y$code, "_terms.csv")), na = ""))

# Net emissions without LULUCF, bunkers and aviation, and its decomposition -----------
# Output: data/scenariomip/<CODE>_net_wo_lulucf.csv (same layout, Mt CO2e/yr, AR4 GWP)
#   Emissions|Net w/o LULUCF, Bunkers and Aviation = positive - negative
#   Emissions|Positive                             = gross emissions
#   Emissions|Negative                             = carbon removals (positive number)
# Terms a model does not report count as 0 (e.g. Domestic Aviation in L).
gwp_ch4 <- 25
gwp_n2o <- 298 / 1000   # kt N2O -> Mt CO2e

balance <- out %>%
  select(code, Model, Scenario, Region, Variable, all_of(out_years)) %>%
  pivot_longer(all_of(out_years), names_to = "year", values_to = "value") %>%
  pivot_wider(names_from = Variable, values_from = value) %>%
  filter(!is.na(`Emissions|CO2`)) %>%                       # years the model reports
  mutate(
    across(c(`Emissions|CO2|Waste`, `Emissions|CO2|Product Use`, `Emissions|CO2|Other`,
             `Emissions|CO2|Other Capture and Removal`,
             `Emissions|CO2|Energy|Demand|Bunkers|International Aviation`,
             `Emissions|CO2|Energy|Demand|Bunkers|International Shipping`,
             `Emissions|CO2|Energy|Demand|Transportation|Domestic Aviation`,
             `Emissions|CH4|Energy|Demand|Bunkers`, `Emissions|N2O|Energy|Demand|Bunkers`),
           ~ coalesce(.x, 0)),
    co2_bunkers = coalesce(`Emissions|CO2|Energy|Demand|Bunkers`,
                           `Emissions|CO2|Energy|Demand|Bunkers|International Aviation` +
                             `Emissions|CO2|Energy|Demand|Bunkers|International Shipping`),
    co2_aviation = `Emissions|CO2|Energy|Demand|Transportation|Domestic Aviation`,
    ch4_co2e = gwp_ch4 * (`Emissions|CH4` - `Emissions|CH4|AFOLU|Land` - `Emissions|CH4|Energy|Demand|Bunkers`),
    n2o_co2e = gwp_n2o * (`Emissions|N2O` - `Emissions|N2O|AFOLU|Land` - `Emissions|N2O|Energy|Demand|Bunkers`),
    net = `Emissions|CO2` - `Emissions|CO2|AFOLU` - co2_bunkers - co2_aviation + ch4_co2e + n2o_co2e,
    positive = `Gross Emissions|CO2|Energy and Industrial Processes` +
      `Emissions|CO2|Waste` + `Emissions|CO2|Product Use` + `Emissions|CO2|Other` -
      co2_bunkers - co2_aviation + ch4_co2e + n2o_co2e,
    negative = `Gross Emissions|CO2|Energy and Industrial Processes` -
      `Emissions|CO2|Energy and Industrial Processes` - `Emissions|CO2|Other Capture and Removal`,
    check = net - (positive - negative)
  ) %>%
  # Clamp: MESSAGE (L) reports gross energy supply CO2 below net in 2025 and 2030, giving
  # negative < 0 (-80 and -54 Mt); IMAGE (M) has rounding noise below 0.2 Mt. Set negative to 0
  # there and move the same amount into positive, so net = positive - negative still holds.
  mutate(
    clamp    = pmin(negative, 0),   # amount below 0 (0 when negative >= 0)
    negative = negative - clamp,
    positive = positive - clamp
  )

# years clamped
balance %>% filter(clamp != 0) %>% select(code, year, clamp) %>% print()

# check: net = positive - negative (to rounding)
balance %>%
  group_by(code) %>%
  summarise(max_abs_check_Mt = max(abs(check))) %>%
  print()
stopifnot(all(abs(balance$check) < 0.1))

balance %>%
  select(code, Model, Scenario, Region, year, net, positive, negative) %>%
  pivot_longer(c(net, positive, negative), names_to = "col", values_to = "value") %>%
  mutate(Variable = recode(col,
                           net      = "Emissions|Net w/o LULUCF, Bunkers and Aviation",
                           positive = "Emissions|Positive",
                           negative = "Emissions|Negative"),
         Variable = factor(Variable, levels = c("Emissions|Net w/o LULUCF, Bunkers and Aviation",
                                                "Emissions|Positive", "Emissions|Negative")),
         Unit = "Mt CO2e/yr",
         year = factor(year, levels = out_years)) %>%
  arrange(code, Variable) %>%
  pivot_wider(id_cols = c(code, Model, Scenario, Region, Variable, Unit),
              names_from = year, values_from = value, names_expand = TRUE) %>%
  group_by(code) %>%
  group_walk(~ write_csv(.x, file.path(out_dir, paste0(.y$code, "_net_wo_lulucf.csv")), na = ""))
