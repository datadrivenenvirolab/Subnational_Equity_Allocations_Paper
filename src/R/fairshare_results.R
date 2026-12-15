# Results for Climate fair share of subnational governments: country and region allocation
# Responsibility: countries with a negative budget get removals up to their deficit (Case 1:
# deficits < global removals) or all removals plus the rest of their deficit spread evenly over
# the years (Case 2); the others share the remaining net budget.
# Run it through src/R/run_fairshare.R, or source it on its own (defaults below).
# Settings (set before sourcing to override the defaults):
#   base_year   : first historical year (1970 or 1990)
#   scen_code   : ScenarioMIP marker code of the input file data/scenariomip/<scen_code>_net_wo_lulucf.csv (VL, L, M)
#   scen_suffix : output file suffix (_VLow, _Low, _Med)
#   out_dir     : output folder (default results/<base_year>/)

if (!exists("base_year"))   base_year   <- 1990
if (!exists("scen_code"))   scen_code   <- "L"
if (!exists("scen_suffix")) scen_suffix <- "_Low"
if (!exists("out_dir"))     out_dir     <- paste0("results/", base_year, "/")

setwd("~/GitHub/Subnational_Equity_Allocations_Paper/")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

{
  library(readxl)
  library(tidyverse)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(hrbrthemes)
  library(arrow)
  library(Cairo)
  library(sf)
}

# 1. population data ----
# final population data: POP_1970_2100

POP_1970_2000_raw <- arrow::read_parquet("data/POP_1970_2000_GADM_1.parquet") %>%
  dplyr::rename(GID_0 = "iso",
         GID_1 = "GDAM_id")%>%
  filter(population_year != 2000)
  #filter(population_year != 2000)

POP_2000_2020_raw <- read_parquet("data/POP_2000_2020_GADM_1.parquet")%>%
  dplyr::rename(GID_0 = "iso",
                GID_1 = "GDAM_id") 

POP_2020_2100_raw<- read_parquet("data/POP_2020_2100_GADM_1.parquet") %>%
  dplyr::rename(GID_0 = "iso",
         GID_1 = "GDAM_id")%>%
  filter(population_year != 2020)
  
  #filter(population_year != 2020)

POP_1970_2100_raw  <- rbind(POP_1970_2000_raw,POP_2000_2020_raw,POP_2020_2100_raw)

## GDP
GDP_1970_2100_raw <- read_parquet("data/GDP_1970_2100_GADM_1.parquet") %>%
  dplyr::rename(GID_0 = "iso",
                GID_1 = "GDAM_id")

## Emissions
emissions <- read_parquet("data/edgar_emissions_TOTAL_ADM1.parquet")

pop_zero <- POP_1970_2100_raw %>% mutate(population = round(population,0)) %>% filter(population ==0)%>% group_by(GID_0)%>%add_count()%>% select(GID_0, n)%>% distinct()

POP_1970_2100 <- POP_1970_2100_raw %>% mutate(population = round(population,0))

write_parquet(POP_1970_2100, paste0(out_dir, 'ADM1_POP_1970_2100.parquet'))

# str(POP_1970_2100)

# plot global pop from 1970 to 2100
# POP_1970_2100 %>% group_by(population_year) %>%
#   summarise(total_pop = sum(population)/1000000000)%>%
#   ggplot(aes(x = population_year, y = total_pop))+
#   geom_line() +
#   scale_x_continuous(breaks = c(seq(1970, 2100, by = 20)), limits = c(1960, 2100), expand = c(0,0))+
#   scale_y_continuous(breaks = c(seq(2,10, by = 1)), limits = c(3.5, 10), expand = c(0,0))+
#   ylab("Billion people")+
#   xlab("Year")+
#   theme_ipsum()

# 2. subnational historical emission dataset -----
# final historical emission dataset : edgar_emissions_1970_2022
# Input units: Tons
edgar_emissions_1970_2022 <- emissions %>% filter(year > 1969)%>%
  pivot_wider(names_from = GHG, values_from = total_emissions)%>%
  mutate(total_GHG = CH4*25 + N2O*298 + CO2, .keep = 'unused')%>% 
  # mutate(total_GHG = total_GHG/(10^6))%>%
  # mutate(total_GHG = CH4*25 + N2O*298 + CO2, .keep = 'unused')%>% 
  dplyr::select(-sector)%>%
  mutate(total_GHG = total_GHG/10^6)
## Output units: MTC02e

str(edgar_emissions_1970_2022)

write_parquet(edgar_emissions_1970_2022, paste0(out_dir, 'ADM1_emissions_1970_2022.parquet'))
# Output units: Mt CO2e

# plot total historical GHG emissions (incl.CO2, CH4, N2O)
# edgar_emissions_1970_2022 %>%
#   group_by(year) %>%
#   summarise(emiss_total = sum(total_GHG)/1000000000) %>%
#   ggplot(aes(x = year, y = emiss_total)) +
#   geom_line() +
#   ylab(bquote('GHG missions (Gt' ~CO[2]~ 'e)'))+
#   xlab("Year")+
#   theme_ipsum()

## Checks for Population, GDP and emissions

full_emiss_pop_gdp <- edgar_emissions_1970_2022 %>%
  left_join(POP_1970_2100, by = c('GID_0', 'GID_1', 'year'='population_year'))%>%
  left_join(GDP_1970_2100_raw, by = c('GID_0', 'GID_1', 'year'='gdp_year'))

full_emiss_pop_gdp_iso <- edgar_emissions_1970_2022 %>% 
  left_join(POP_1970_2100, by = c('GID_0', 'GID_1', 'year'='population_year'))%>%
  left_join(GDP_1970_2100_raw, by = c('GID_0', 'GID_1', 'year'='gdp_year'))%>%
  dplyr::group_by(GID_1, GID_0, NAME_1) %>%
  # gdp: sum over the years with GDP data; NA if the region has none
  summarise(total_GHG = sum(total_GHG), population = sum(population),
            gdp = if (all(is.na(gdp))) NA_real_ else sum(gdp, na.rm = TRUE))%>%
  mutate(GHG_pc= total_GHG*(10^6)/population, GHG_usd = total_GHG*(10^6)/gdp, GHG_year = total_GHG*(10^6)/53)%>%
  ungroup()%>%
  mutate(GHG_total_share = total_GHG*100/sum(total_GHG))

full_emiss_pop_gdp_iso_minpop <-  POP_1970_2100 %>% rename(year = population_year)%>%
  left_join(GDP_1970_2100_raw, by = c('GID_0', 'GID_1', 'year'='gdp_year'))%>%
  dplyr::group_by(GID_1, GID_0)%>%
  mutate(min_pop = min(population))%>%
  filter(min_pop < 100)

GID_1_removal_responsability <- full_emiss_pop_gdp_iso %>%
  filter(population == 0)

GID_1_removal_capacity <- full_emiss_pop_gdp_iso %>%
  filter(gdp == 0)

GID_1_removal_iso3 <- full_emiss_pop_gdp_iso %>%
  filter(GID_0 %in% c('XCA','XKO', 'XPI', 'XSP'))

full_emiss_pop_gdp_iso_clean <- full_emiss_pop_gdp_iso %>%
  filter(!GID_1 %in% full_emiss_pop_gdp_iso_minpop$GID_1)%>%
  filter(!GID_1 %in% GID_1_removal_capacity$GID_1)%>%
  filter(!GID_0 %in% GID_1_removal_iso3$GID_1)

full_emiss_pop_gdp_iso_clean$GHG_total_share %>% sum()

ggplot(full_emiss_pop_gdp_iso_clean)+
  geom_point(aes(x=GHG_pc, y = GHG_usd))+
  scale_x_continuous(transform = "log10") + scale_y_continuous(transform = "log10")

ggplot(full_emiss_pop_gdp_iso_clean, aes(x=GHG_pc, y = GHG_usd))+
  geom_point()+
  geom_text(label=paste0(full_emiss_pop_gdp_iso_clean$NAME_1, ", ", full_emiss_pop_gdp_iso_clean$GID_0))

ggplot(full_emiss_pop_gdp_iso_clean, aes(x=GHG_pc, y = GHG_total_share))+
  geom_point()+
  geom_text(label=paste0(full_emiss_pop_gdp_iso_clean$NAME_1, ", ", full_emiss_pop_gdp_iso_clean$GID_0))

ggplot(full_emiss_pop_gdp_iso_clean, aes(x=GHG_usd, y = GHG_total_share))+
  geom_point()+
  geom_text(label=paste0(full_emiss_pop_gdp_iso_clean$NAME_1, ", ", full_emiss_pop_gdp_iso_clean$GID_0))


edgar_emissions_1970_2022 <- edgar_emissions_1970_2022 %>% filter(year >= base_year) %>%
  filter(!GID_1 %in% full_emiss_pop_gdp_iso_minpop$GID_1)%>%
  filter(!GID_1 %in% GID_1_removal_capacity$GID_1)%>%
  filter(!GID_0 %in% GID_1_removal_iso3$GID_1)

POP_1970_2100 <- POP_1970_2100 %>% filter(population_year >= base_year) %>%
  filter(!GID_1 %in% full_emiss_pop_gdp_iso_minpop$GID_1)%>%
  filter(!GID_1 %in% GID_1_removal_capacity$GID_1)%>%
  filter(!GID_0 %in% GID_1_removal_iso3$GID_1)

GDP_1970_2100_raw <- GDP_1970_2100_raw %>% filter(gdp_year >= base_year) %>% 
  filter(!GID_1 %in% full_emiss_pop_gdp_iso_minpop$GID_1)%>%
  filter(!GID_1 %in% GID_1_removal_capacity$GID_1)%>%
  filter(!GID_0 %in% GID_1_removal_iso3$GID_1)

write_parquet(edgar_emissions_1970_2022, paste0(out_dir, 'ADM1_emissions_1970_2022.parquet'))

# 3. national emission projection dataset ----
# Positive Emissions
# Input units: Mt CO2/yr, Mt CH4/yr, kt N2O/yr

IMP_C1_Emissions_og <- read_csv(paste0("data/scenariomip/", scen_code, "_net_wo_lulucf.csv")) %>%
  pivot_longer(matches("^\\d{4}$"), names_to = "year", values_to = "emissions",
               names_transform = as.integer) %>%
  filter(year >= 2020, !is.na(emissions)) %>%
  mutate(Variable = recode(Variable,
                           "Emissions|Net w/o LULUCF, Bunkers and Aviation" = "net",
                           "Emissions|Positive"                             = "positive",
                           "Emissions|Negative"                             = "negative")) %>%
  pivot_wider(id_cols = c(Model, Scenario, Region, Unit, year),
              names_from = Variable, values_from = emissions)%>%
  select(Model, Scenario, Region, year, net, positive, negative)
# Output units: Mt CO2e/yr; one row per year, columns net, positive, negative

str(IMP_C1_Emissions_og)


interpolate_func2 <- function(data, variables = c("net", "positive", "negative")) {
  data %>%
    group_by(Model, Scenario, Region) %>%
    # can't interpolate if only one year
    filter(n() >= 2) %>%
    group_modify(~ {
      years <- min(.x$year):max(.x$year)
      tibble(year = years,
             !!!setNames(lapply(variables, function(v) approx(.x$year, .x[[v]], xout = years)$y),
                         paste0(variables, "_interpolated")))
    }) %>%
    ungroup()
}

emiss_2020_2100 <- interpolate_func2(IMP_C1_Emissions_og)


emiss_2020_2100 <- interpolate_func2(IMP_C1_Emissions_og) %>%
  mutate(Model_name = 'IMP GS') %>%
  transmute(Model_name, Model, Scenario, Region, year,
            emiss_net_2020_2100_with_lulucf = NA_real_,                # not in the new inputs
            emiss_neg_2020_2100             = -negative_interpolated,  # removals as negative values (old convention)
            emiss_lulucf                    = NA_real_,                # not in the new inputs
            emiss_net_2020_2100_wo_lulucf   = net_interpolated,
            emiss_pos_2020_2100             = positive_interpolated)
# Output units: Mt CO2e/yr
# emiss_pos_2020_2100 = emiss_net_2020_2100_wo_lulucf - emiss_neg_2020_2100 (as before)

write_parquet(emiss_2020_2100, paste0(out_dir, 'GBL_emissions_2020_2100', scen_suffix, '.parquet'))

# plot global emission projection 
# emiss_2020_2100 %>% 
#   ggplot(aes(x = year, y = total_emissions_co2e_interpolated/1000000000, group = 1)) + 
#   geom_line() + 
#   scale_y_continuous(breaks = c(seq(0,50, by = 10)), limits = c(-5,55), expand = c(0,0))+
#   xlab("Year") +
#   ylab(bquote('GHG Budget (Gt' ~CO[2]~ 'e)'))+
#   theme_ipsum()
# str(emiss_2020_2100)

# plot total emission trend (historical + projection)
# # Input: Mt CO2e
proj_emissions <- emiss_2020_2100 %>%
  rename(`Net Emissions with LULUCF` = emiss_net_2020_2100_with_lulucf,
         `Net Emissions without LULUCF` = emiss_net_2020_2100_wo_lulucf,
         `Negative Emissions` = emiss_neg_2020_2100,
         `Positive Emissions` = emiss_pos_2020_2100,
         `LULUCF Emissions` = emiss_lulucf)%>%
  pivot_longer(cols = contains('Emissions'), values_to = 'emission', names_to = 'emission_type')%>%
  select(-Model, -Model_name, -Scenario, -Region)
# Output: MtCO2e

# Input: Mt CO2e
hist_emissions <- edgar_emissions_1970_2022 %>%
  group_by(year) %>%
  summarise(emission = sum(total_GHG))%>%
  mutate(emission_type = 'Historic Emissions')
# Output: MtCO2e


hist_proj_emission <- rbind(hist_emissions, proj_emissions)

ggplot(hist_proj_emission, aes(x = year, y = emission/(10^3), color = emission_type)) +
  geom_line(size = 0.9)+
  ylab(bquote('GHG missions (Gt' ~CO[2]~ 'e)'))+
  xlab("Year")+
  theme_ipsum()+
  theme(legend.position = 'bottom')

# Input: Mt CO2e
hist_emissions <- edgar_emissions_1970_2022 %>%
  group_by(year) %>%
  summarise(emission = sum(total_GHG))%>%
  mutate(emission_type = 'Historic')
# Output: MtCO2e

# Input: Mt CO2e
proj_pos_emissions <- emiss_2020_2100 %>% filter(year > 2020)%>%
  mutate(emiss_poss = emiss_pos_2020_2100) %>%
  select(year, emiss_poss)
# Output: MtCO2e

# Input: Mt CO2e
proj_neg_emissions <- emiss_2020_2100 %>% filter(year > 2020)%>%
  mutate(emiss_neg = emiss_neg_2020_2100) %>%
  select(year, emiss_neg)
# Output: MtCO2e

# Input: Mt CO2e
proj_net_emissions <- emiss_2020_2100 %>% filter(year > 2020)%>%
  mutate(emiss_net = emiss_net_2020_2100_wo_lulucf) %>%
  select(year, emiss_net)
# Output: MtCO2e

ggplot() +
  geom_line(data = hist_emissions, aes(x = year, y = emission/(10^3)), color = "blue") +
  geom_line(data = proj_pos_emissions, aes(x = year, y = emiss_poss/(10^3)), color = "coral") +
  geom_line(data = proj_neg_emissions, aes(x = year, y = emiss_neg/(10^3)), color = "green") +
  geom_line(data = proj_net_emissions, aes(x = year, y = emiss_net/(10^3)), color = "black") +
  ylab(bquote('GHG missions (Gt' ~CO[2]~ 'e)'))+
  xlab("Year")+
  theme_bw()+
  theme(legend.position = 'bottom')





# 4. fair share calculation ----

# 4.1 Reponsibility approach
#E_gvt(t) = (B_gvt / B_global)*E_global(t) # for each time t in the future
#where:
# B_global = sum(E_global(t)) for each t in the future
# Hist_global = sum(E_global(t)) for each t in the past
# Hist_gvt = sum(E_gvt(t)) for each t in the past
# Pop_gvt = sum(Pop_gvt(t)) for all t
# Pop_global = sum(Pop_global(t)) for all t
# B_gvt = ((B_global + Hist_global)*(sum(Pop_gvt(t))/sum(Pop_global(t))))-Hist_gvt

### Positive part
# calculation of budget (B_global) for net emissions
t <- 2022

B_global <- emiss_2020_2100 %>% filter(year > t) %>%
  mutate(B_global = sum(emiss_net_2020_2100_wo_lulucf))%>%
  pull(B_global)%>% unique() # in MtCO2e

Hist_global <- edgar_emissions_1970_2022 %>% ungroup() %>% 
  summarise(Hist_gvt = sum(total_GHG)) %>% pull(Hist_gvt)%>% unique()

Pop_global <- POP_1970_2100 %>% ungroup()%>%
  summarise(Pop_global = sum(population))%>% 
  pull(Pop_global)%>% unique()

## Step 1
## Country for Responsibility
Hist_iso_df <- edgar_emissions_1970_2022 %>% ungroup() %>% 
  group_by(GID_0) %>% summarise(Hist_gvt = sum(total_GHG))

Pop_iso_df <-  POP_1970_2100 %>% group_by(GID_0) %>% summarise(Pop_gvt = sum(population))

E_global_df <- emiss_2020_2100 %>% select(year, emiss_net_2020_2100_wo_lulucf)%>%
  filter(year > t) %>% rename(E_global = emiss_net_2020_2100_wo_lulucf)

responsability_iso_net_first_df <- Hist_iso_df %>% left_join(Pop_iso_df, by ='GID_0')%>%
  mutate(B_global = B_global)%>%
  mutate(Hist_global = Hist_global)%>%
  mutate(E_19702100 = (B_global + Hist_global))%>% # Step 1
  mutate(Pop_global = Pop_global)%>%
  mutate(Pop_prop = Pop_gvt/Pop_global) %>% 
  mutate(B_gvt_t1 = (E_19702100*(Pop_gvt/Pop_global)))%>%
  mutate(B_gvt = B_gvt_t1 - Hist_gvt) # Step 2

responsability_iso_net_first_check <-responsability_iso_net_first_df %>%
  group_by(GID_0) %>%
  summarise(
    positive_count = sum(B_gvt > 0, na.rm = TRUE),
    negative_count = sum(B_gvt < 0, na.rm = TRUE),
    .groups = "drop"
  )


B_global_negative <- emiss_2020_2100 %>% filter(year > t) %>%
  mutate(B_global = sum(emiss_neg_2020_2100))%>%
  pull(B_global)%>% unique() # in MtCO2e


B_gvt_negative_sum <- responsability_iso_net_first_df %>% filter(B_gvt < 0) %>%
  mutate(B_gvt_negative_sum = sum(B_gvt))%>%
  pull(B_gvt_negative_sum)%>% unique() # in MtCO2e

negative_iso_allocation <- responsability_iso_net_first_check %>% filter(positive_count == 0) %>% pull(GID_0)

if (abs(B_gvt_negative_sum) < abs(B_global_negative)){
    negative_case   <- 'Case 1'
    ### Negative Part - allocated proportionally only to negative proportionally to global budget (Step 1)
    E_global <- emiss_2020_2100 %>% filter(year > t)%>%
      select(year, emiss_neg_2020_2100)
    
    negative_iso <- responsability_iso_net_first_df %>%
      filter(GID_0 %in% negative_iso_allocation)%>%
      select(GID_0, B_gvt) %>% distinct()%>%
      mutate(B_gvt_neg_prop = B_gvt/B_global_negative)%>%
      cross_join(E_global,.)%>%
      mutate(E_gvt_neg = emiss_neg_2020_2100*B_gvt_neg_prop)
    
    negative_iso_sum <- negative_iso %>%
      group_by(GID_0)%>%
      mutate(B_gvt_neg = sum(E_gvt_neg)) %>% select(GID_0, B_gvt_neg) %>% distinct()%>%
      ungroup()%>%
      mutate(negative_iso_sum = sum(B_gvt_neg))
    
    ## Step 2 
    negative_iso_year <- negative_iso%>%
      select(GID_0, E_gvt_neg, year)%>% distinct()%>%
      group_by(year)%>%
      summarize(E_gvt_neg_year = sum(E_gvt_neg))
    
    E_global_df_mod <- E_global_df %>%
      left_join(negative_iso_year, by = 'year')%>%
      mutate(E_global_mod = E_global - E_gvt_neg_year)
      
    B_global_mod <-   E_global_df_mod %>% filter(year > t) %>%
      mutate(B_global_mod = sum(E_global_mod))%>%
      pull(B_global_mod)%>% unique()
    
    #Step 3
    positive_iso <- responsability_iso_net_first_df %>%
      filter(!GID_0 %in% negative_iso_allocation)%>%
      select(GID_0, B_gvt) %>% distinct()%>%
      mutate(B_gvt_pos_prop = B_gvt/B_global_mod)%>%
      cross_join(E_global_df_mod %>% select(year, E_global_mod),.)%>%
      mutate(E_gvt_pos = E_global_mod*B_gvt_pos_prop)
     
    # Integration
    responsability_iso_positive_df <- positive_iso %>%
      select(GID_0, year, E_gvt_pos)
    
    responsability_iso_negative_df  <- negative_iso %>%
      select(GID_0, year, E_gvt_neg)

    resposability_full_iso_df <- rbind(
      responsability_iso_positive_df %>% mutate(E_gvt_neg = 0),
      responsability_iso_negative_df %>% mutate(E_gvt_pos = 0))%>%
      mutate(E_gvt_full = E_gvt_pos + E_gvt_neg)
    
    ## Equal per capita check
    responsability_full_iso_df_check <- rbind(resposability_full_iso_df %>%
                                                group_by(GID_0)%>% summarise(E_gvt_summ = sum(E_gvt_full)),
                                              edgar_emissions_1970_2022 %>% ungroup() %>% 
                                                group_by(GID_0) %>% summarise(E_gvt_summ = sum(total_GHG)))%>%
      group_by(GID_0) %>% summarise(E_gvt_summ_total = sum(E_gvt_summ))%>%
      left_join(Pop_iso_df)%>%
      mutate(E_gvt_summ_ttotal_pc = E_gvt_summ_total/Pop_gvt)
    
    Pop_iso_df <-  POP_1970_2100 %>% group_by(GID_0) %>% summarise(Pop_gvt = sum(population))
    }   


if (abs(B_gvt_negative_sum) > abs(B_global_negative)){
  negative_case   <- 'Case 2'
  ### Negative Part - allocated proportionally only to negative proportionally to the countries negative budget (Step 1)
  E_global <- emiss_2020_2100 %>% filter(year > t)%>%
    select(year, emiss_neg_2020_2100)
  
  negative_iso <- responsability_iso_net_first_df %>%
    filter(GID_0 %in% negative_iso_allocation)%>%
    select(GID_0, B_gvt) %>% distinct()%>%
    mutate(B_gvt_neg_prop = B_gvt/sum(B_gvt))%>%
    cross_join(E_global,.)%>%
    mutate(E_gvt_neg = emiss_neg_2020_2100*B_gvt_neg_prop)
  
  negative_iso_sum <- negative_iso %>%
    group_by(GID_0)%>%
    mutate(B_gvt_neg = sum(E_gvt_neg)) %>% 
    select(GID_0, B_gvt_neg) %>% distinct()%>%
    ungroup()%>%
    mutate(negative_iso_sum = sum(B_gvt_neg))
  
  ## Step 2 
  negative_iso_mod <- negative_iso %>%
    group_by(GID_0)%>%
    mutate(B_gvt_neg = sum(E_gvt_neg))%>%
    mutate(B_gvt_neg_mod = B_gvt - B_gvt_neg)%>%
    mutate(E_gvt_neg_mod = E_gvt_neg + (B_gvt_neg_mod/(2100-t)))%>%
    select(GID_0, year, E_gvt_neg_mod)
  
  ## Step 3 
  negative_iso_year <- negative_iso_mod%>%
    select(GID_0, E_gvt_neg_mod, year)%>% distinct()%>%
    group_by(year)%>%
    summarize(E_gvt_neg_year = sum(E_gvt_neg_mod))
  
  E_global_df_mod <- E_global_df %>%
    left_join(negative_iso_year, by = 'year')%>%
    mutate(E_global_mod = E_global - E_gvt_neg_year)
  
  B_global_mod <-   E_global_df_mod %>% filter(year > t) %>%
    mutate(B_global_mod = sum(E_global_mod))%>%
    pull(B_global_mod)%>% unique()
  
  #Step 4
  positive_iso <- responsability_iso_net_first_df %>%
    filter(!GID_0 %in% negative_iso_allocation)%>%
    select(GID_0, B_gvt) %>% distinct()%>%
    mutate(B_gvt_pos_prop = B_gvt/B_global_mod)%>%
    cross_join(E_global_df_mod %>% select(year, E_global_mod),.)%>%
    mutate(E_gvt_pos = E_global_mod*B_gvt_pos_prop)
  
  # Integration
  responsability_iso_positive_df <- positive_iso %>%
    select(GID_0, year, E_gvt_pos)
  
  responsability_iso_negative_df  <- negative_iso_mod %>%
    rename(E_gvt_neg = E_gvt_neg_mod)%>%
    select(GID_0, year, E_gvt_neg)
  
  resposability_full_iso_df <- rbind(
    responsability_iso_positive_df %>% mutate(E_gvt_neg = 0),
    responsability_iso_negative_df %>% mutate(E_gvt_pos = 0))%>%
    mutate(E_gvt_full = E_gvt_pos + E_gvt_neg)
  
  ## Equal per capita check
  responsability_full_iso_df_check <- rbind(resposability_full_iso_df %>%
                                              group_by(GID_0)%>% summarise(E_gvt_summ = sum(E_gvt_full)),
                                            edgar_emissions_1970_2022 %>% ungroup() %>% 
                                              group_by(GID_0) %>% summarise(E_gvt_summ = sum(total_GHG)))%>%
    group_by(GID_0) %>% summarise(E_gvt_summ_total = sum(E_gvt_summ))%>%
    left_join(Pop_iso_df)%>%
    mutate(E_gvt_summ_ttotal_pc = E_gvt_summ_total/Pop_gvt)
  
  Pop_iso_df <-  POP_1970_2100 %>% group_by(GID_0) %>% summarise(Pop_gvt = sum(population))
  
  
  
  }

  


# note : historical GHG emissions in 2022: 53.3 GtCO2e; projected GHG emissions in 2022: 47.3 GtCO2e
(edgar_emissions_1970_2022 %>% filter(year == 2022) %>% pull(total_GHG) %>% sum())/(10^3) #tCO2
(emiss_2020_2100 %>% filter(year == 2022) %>% pull(emiss_pos_2020_2100) %>% sum())/(10^3)# tCO2


full_resp_country_df <- rbind(
  edgar_emissions_1970_2022 %>% ungroup() %>% group_by(GID_0, year) %>% summarise(total_GHG = sum(total_GHG)) %>%
    select(GID_0, year, total_GHG) %>% rename(E_gvt_pos= total_GHG) %>%
    mutate(E_gvt_neg =0),
  resposability_full_iso_df %>% ungroup() %>% select(GID_0, year, E_gvt_pos, E_gvt_neg)
)

write_parquet(full_resp_country_df %>%
                mutate(E_gvt_full = E_gvt_pos + E_gvt_neg), paste0(out_dir, 'ISO_fairshare_resp_emissions_1970_2100', scen_suffix, '.parquet'))

gap_iso_resp <- full_resp_country_df %>% filter(year %in% c('2022', '2023'))%>%
  mutate(E_gvt_full = E_gvt_pos + E_gvt_neg)%>%
  arrange(GID_0,year)%>%
  group_by(GID_0)%>%
  mutate(gap_E_gvt = E_gvt_full - lag(E_gvt_full))

write_parquet(gap_iso_resp, paste0(out_dir, 'ISO_fairshare_resp_gap_2022_2023', scen_suffix, '.parquet'))

gap_iso_resp_2030 <- full_resp_country_df %>% filter(year %in% c('2022', '2030'))%>%
  mutate(E_gvt_full = E_gvt_pos + E_gvt_neg)%>%
  arrange(GID_0,year)%>%
  group_by(GID_0)%>%
  mutate(gap_E_gvt = E_gvt_full - lag(E_gvt_full))

write_parquet(gap_iso_resp_2030, paste0(out_dir, 'ISO_fairshare_resp_gap_2022_2030', scen_suffix, '.parquet'))
write_csv(gap_iso_resp_2030, paste0(out_dir, 'ISO_fairshare_resp_gap_2022_2030', scen_suffix, '.csv'))


# 4.1 Capacity Approach
t <- 2022

# Step 1 Country Level
B_positive_global <- emiss_2020_2100 %>% filter(year > t) %>%
  group_by(year)%>% summarise(B_global = sum(emiss_pos_2020_2100))
# in MtCO2e

Pop_iso_df <-  POP_1970_2100  %>% filter(population_year > t) %>% 
  group_by(GID_0, population_year)%>% summarise(Pop_gvt = sum(population)) %>%
  rename(year = population_year)%>% ungroup()

GDP_iso_df <-  GDP_1970_2100_raw %>% filter(gdp_year > t)%>% 
  group_by(GID_0, gdp_year) %>% summarise(GDP_gvt = sum(gdp)) %>%
  rename(year = gdp_year)%>%  ungroup()

capacity_positive_country_df <- Pop_iso_df %>% 
  left_join(GDP_iso_df, by= c('GID_0', 'year'))%>%
  left_join(B_positive_global, by= c('year'))%>%
  filter(GDP_gvt != 0)%>%
  mutate(POP2_GDP = Pop_gvt^2/GDP_gvt)%>%
  group_by(year)%>%
  mutate(Sum_POP2_GDP = sum(Pop_gvt^2/GDP_gvt))%>%
  mutate(E_country = B_global*POP2_GDP/Sum_POP2_GDP)

B_negative_global <- emiss_2020_2100 %>% filter(year > t) %>%
  group_by(year)%>% summarise(B_global = sum(emiss_neg_2020_2100))

capacity_negative_country_df <- Pop_iso_df %>% 
  left_join(GDP_iso_df, by= c('GID_0', 'year'))%>%
  left_join(B_negative_global, by= c('year'))%>%
  filter(GDP_gvt != 0)%>%
  group_by(year)%>%
  mutate(Sum_GDP = sum(GDP_gvt))%>%
  mutate(E_country = B_global*GDP_gvt/Sum_GDP)

capacity_country_full_df <- capacity_positive_country_df %>%
  left_join(capacity_negative_country_df, by = c('GID_0', 'year'), suffix = c("_pos", "_neg"))%>%
  mutate(E_country_full = E_country_pos + E_country_neg)

full_capacity_country_df <- rbind(
  edgar_emissions_1970_2022 %>% ungroup() %>% group_by(GID_0, year) %>% 
    summarise(total_GHG = sum(total_GHG)) %>% rename(E_country_pos = total_GHG) %>%
    mutate(E_country_neg = 0),
  capacity_country_full_df  %>% ungroup() %>% select(GID_0, year, E_country_pos, E_country_neg)
)

write_parquet(full_capacity_country_df %>%
                mutate(E_country_full = E_country_pos + E_country_neg), paste0(out_dir, 'ISO_fairshare_capc_emissions_1970_2100', scen_suffix, '.parquet'))

### Country gap

gap_capacity_country <- full_capacity_country_df %>% filter(year %in% c('2022', '2023'))%>%
  mutate(E_country_full = E_country_pos + E_country_neg)%>%
  arrange(GID_0,year)%>%
  group_by(GID_0)%>%
  mutate(gap_E_gvt = E_country_full - lag(E_country_full))

write_parquet(gap_capacity_country, paste0(out_dir, 'ISO_fairshare_capacity_country_gap_2022_2023', scen_suffix, '.parquet'))

gap_capacity_country_2030 <- full_capacity_country_df %>% filter(year %in% c('2022', '2030'))%>%
  mutate(E_country_full = E_country_pos + E_country_neg)%>%
  arrange(GID_0,year)%>%
  group_by(GID_0)%>%
  mutate(gap_E_gvt = E_country_full - lag(E_country_full))

write_parquet(gap_capacity_country_2030, paste0(out_dir, 'ISO_fairshare_capacity_country_gap_2022_2030', scen_suffix, '.parquet'))
write_csv(gap_capacity_country_2030, paste0(out_dir, 'ISO_fairshare_capacity_country_gap_2022_2030', scen_suffix, '.csv'))


## Joining both
full_resp_capc_country_df<-full_capacity_country_df %>%
  rename_with(~paste0(., "_capc"), -c(GID_0, year))%>%
  left_join(full_resp_country_df %>% rename_with(~paste0(., "_resp"), -c(GID_0, year)), by = c("GID_0", "year"), suffix = c("_capc", "_resp"))%>%
  # mutate(E_country_pos = (E_country_pos_capc + E_gvt_pos_resp)/2)%>%
  # mutate(E_country_neg = (E_country_neg_capc + E_gvt_neg_resp)/2)
  mutate(E_country_resp = E_gvt_pos_resp + E_gvt_neg_resp,
         E_country_capc = E_country_pos_capc + E_country_neg_capc)%>%
  mutate(E_country_avg = (E_country_resp + E_country_capc)/2)%>%
  mutate(E_country_pos = ifelse(E_country_avg >0, E_country_avg, 0))%>%
  mutate(E_country_neg = ifelse(E_country_avg <0, E_country_avg, 0))

# full_resp_capc_country_df_alt <- full_capacity_country_df %>%
#   rename_with(~paste0(., "_capc"), -c(GID_0, year))%>%
#   left_join(full_resp_country_df %>% rename_with(~paste0(., "_resp"), -c(GID_0, year)), by = c("GID_0", "year"), suffix = c("_capc", "_resp"))%>%
#   mutate(E_country_pos = (E_country_pos_capc + E_gvt_pos_resp)/2)%>%
#   mutate(E_country_neg = (E_country_neg_capc + E_gvt_neg_resp)/2)
  
## Step 2 Regions
B_positive_country <- full_resp_capc_country_df %>% select(GID_0, year, E_country_pos)
# in MtCO2e

Pop_gvt_df <-  POP_1970_2100  %>% filter(population_year > t) %>% 
  group_by(GID_0, GID_1, population_year)%>% summarise(Pop_gvt = sum(population)) %>%
  rename(year = population_year)%>% ungroup()

GDP_gvt_df <-  GDP_1970_2100_raw %>% filter(gdp_year > t)%>% 
  group_by(GID_0, GID_1, gdp_year) %>% summarise(GDP_gvt = sum(gdp)) %>%
  rename(year = gdp_year)%>%  ungroup()

capacity_positive_region_df <- Pop_gvt_df %>% 
  left_join(GDP_gvt_df, by= c('GID_0', 'GID_1', 'year'))%>%
  left_join(B_positive_country, by= c('GID_0', 'year'))%>%
  filter(GDP_gvt != 0)%>%
  mutate(POP2_GDP = Pop_gvt^2/GDP_gvt)%>%
  group_by(GID_0, year)%>%
  mutate(Sum_POP2_GDP = sum(Pop_gvt^2/GDP_gvt))%>%
  mutate(E_gvt = E_country_pos*POP2_GDP/Sum_POP2_GDP)

B_negative_country <- full_resp_capc_country_df %>% select(GID_0, year, E_country_neg)

capacity_negative_region_df <- Pop_gvt_df %>% 
  left_join(GDP_gvt_df, by= c('GID_0', 'GID_1', 'year'))%>%
  left_join(B_negative_country, by= c('GID_0', 'year'))%>%
  filter(GDP_gvt != 0)%>%
  group_by(GID_0, year)%>%
  mutate(Sum_GDP = sum(GDP_gvt))%>%
  mutate(E_gvt = E_country_neg*GDP_gvt/Sum_GDP)

capacity_region_full_df <- capacity_positive_region_df %>%
  left_join(capacity_negative_region_df, by = c('GID_0', 'GID_1','year'), suffix = c("_pos", "_neg"))%>%
  mutate(E_region_full = E_gvt_pos + E_gvt_neg)

write_parquet(capacity_region_full_df, paste0(out_dir, 'ADM1_fairshare_capacity_region_emissions_1970_2100_wide', scen_suffix, '.parquet'))

full_capacity_region_df <- rbind(
  edgar_emissions_1970_2022 %>% ungroup() %>% select(GID_1, year, total_GHG) %>% rename(GHG_e = total_GHG),
  capacity_region_full_df  %>% ungroup() %>% select(GID_1, year, E_region_full) %>% rename(GHG_e = E_region_full)
)

write_parquet(full_capacity_region_df, paste0(out_dir, 'ADM1_fairshare_capacity_region_emissions_1970_2100', scen_suffix, '.parquet'))

## Gap Capacity - Regional

gap_capacity <- full_capacity_region_df %>% filter(year %in% c('2022', '2023'))%>%
  arrange(GID_1,year)%>%
  group_by(GID_1)%>%
  mutate(gap_E_gvt = GHG_e - lag(GHG_e))

write_parquet(gap_capacity, paste0(out_dir, 'ADM1_fairshare_capacity_region_gap_2022_2023', scen_suffix, '.parquet'))

gap_capacity_2030 <- full_capacity_region_df %>% filter(year %in% c('2022', '2030'))%>%
  arrange(GID_1,year)%>%
  group_by(GID_1)%>%
  mutate(gap_E_gvt = GHG_e - lag(GHG_e))

write_parquet(gap_capacity_2030, paste0(out_dir, 'ADM1_fairshare_capacity_region_gap_2022_2030', scen_suffix, '.parquet'))


## Target data
## baseline units input: tCO2e
gca_targets_regions_focus_og <- rbind(
  read_csv("data/target_region_focus.csv")
)%>%
  select(GDAM_id, name, iso, baseline_value, baseline_year, target_value, target_year)%>%
  # mutate(baseline_value = baseline_value/(10^6))%>%
  mutate(GHG_self = baseline_value - ((target_value/100)*baseline_value))%>%
  mutate(GHG_self = case_when(target_value == 100 ~ 0,
                              TRUE ~ GHG_self))

gca_targets_regions_focus <- rbind(
  read_csv("data/target_region_focus.csv")
)%>%
  select(GDAM_id, name, iso, baseline_year, target_value, target_year)%>%
  left_join(edgar_emissions_1970_2022, by = c('baseline_year'='year', 'GDAM_id'='GID_1'))%>%
  rename(baseline_value = total_GHG)%>%
  mutate(baseline_value = baseline_value*(10^6))%>%
  mutate(GHG_self = baseline_value - ((target_value/100)*baseline_value))%>%
  mutate(GHG_self = case_when(target_value == 100 ~ 0,
                              TRUE ~ GHG_self))

#output: t CO2e
gca_targets_df <- rbind(gca_targets_regions_focus %>% select(GDAM_id, name, iso, baseline_value, baseline_year)%>%
                          rename(year = baseline_year, GHG_self = baseline_value),
                        gca_targets_regions_focus %>% select(GDAM_id, name, iso, GHG_self, target_year)%>%
                          rename(year = target_year)
) %>% filter(complete.cases(.))%>%distinct()

write_parquet(gca_targets_df, paste0(out_dir, 'self_reported_targets_prio_region.parquet'))


iso_lby <- data.frame(
  year = c(1990, 2000, 2005, 2010, 2015, 2020, 2025, 2030),
  GHG_self = c(88.3, 88.8, 99.5, 106.9, 71.6, 66.4, 94.3, 101.0),
  iso = 'LBY'
)%>% mutate(GHG_self = GHG_self*(10^6))

gca_targets_country_og <- read_csv("data/ndc_final_exclude_hotair.csv") %>% 
  filter(columns.category == "Current")%>%
  rename(iso = columns.region, GHG_self_raw = value)%>%
  select(iso, year, GHG_self_raw, columns.ambition)%>%
  filter(!is.na(GHG_self_raw))%>%
  group_by(iso, year)%>%
  mutate(GHG_self = mean(GHG_self_raw)*(10^6))%>%
  select(iso, year, GHG_self)%>% distinct()%>%
  rbind(iso_lby)

gca_targets_country <- read_csv("data/ndc_final_exclude_hotair.csv")%>% 
  filter(columns.category == "Current")%>%
  rename(iso = columns.region, GHG_self_raw = value)%>%
  select(iso, year, GHG_self_raw, columns.ambition)%>%
  filter(!is.na(GHG_self_raw))%>%
  group_by(iso, year)%>%
  mutate(GHG_self = mean(GHG_self_raw)*(10^6))%>%
  select(iso, year, GHG_self)%>% distinct()%>%
  rbind(iso_lby)%>%
  left_join(edgar_emissions_1970_2022 %>% ungroup() %>% 
              group_by(GID_0, year) %>% summarise(GHG_edgar = sum(total_GHG)*(10^6)), by = c('year', 'iso'='GID_0'))%>%
  group_by(iso) %>%
  mutate(cor_factor = GHG_self[year == min(year)] / GHG_edgar[year == min(year)])%>%
  mutate(GHG_self_og = GHG_self)%>%
  mutate(GHG_self = GHG_self_og/cor_factor)%>%
  select(iso, year, GHG_self)

#output: T CO2e
#
write_parquet(gca_targets_country, paste0(out_dir, 'ndc_targets_prio_country.parquet'))
