# Plots of the fair share allocations; run it through src/R/run_fairshare_plots.R.
# Reads the _VLow, _Low and _Med results.
# Expects out_dir (e.g. "results/1990/") and plot_dir (e.g. "plots/1990/") to be defined before it is sourced.
# The pledge assessment maps compare the pledges with one scenario at a time: Yes (#66c2a5) when the
# 2030 allocation is above the pledge, No (#d53e4f) when below.
library(readxl)
library(tidyverse)
library(dplyr)
library(tidyr)
library(purrr)
library(hrbrthemes)
library(arrow)
library(Cairo)
library(sf)
library(tidyverse)
library(viridis)
library(Cairo)
library(rmapshaper)
library(scales)
# library(plyr)
library(scales)
library(geojsonsf)
library(maps)
library(showtext)
# library(rjson)
library(readxl)
library(psych)
library(patchwork)   # inset maps

# Base theme of the plots: theme_UESI() of the UESIplots package by Zhi Yi Yeo, Andrew Feierman and
# John Brandt (https://github.com/datadrivenenvirolab/UESIplots), included here so that the package
# is not needed.
theme_UESI <- function() {
  ggplot2::theme_bw() +
    ggplot2::theme(panel.grid.major = ggplot2::element_blank(),
                   panel.grid.minor = ggplot2::element_blank(),
                   strip.background = ggplot2::element_blank(),
                   panel.background = ggplot2::element_rect(fill = "white"),
                   panel.border = ggplot2::element_rect(color = "grey70", fill = NA),
                   axis.ticks = ggplot2::element_line(color = "grey70"),
                   plot.caption = ggplot2::element_text(color = "grey60"),
                   plot.margin = ggplot2::unit(c(0.5, 0.5, 0.5, 0.5), "cm"),
                   legend.key = ggplot2::element_rect(fill = "white", colour = NA),
                   legend.position = "bottom",
                   text = ggplot2::element_text(family = "Myriad Pro Light",
                                                face = "plain", size = 12))
}

# Import the project font if you haven't done so
font_add_google("Noto Sans", family = "noto-sans")
showtext_auto()

setwd("~/GitHub/Subnational_Equity_Allocations_Paper/")



gadm_path <- "data/gadm_410-levels_ADM_0_1.gpkg"
gadm_path_sov <-"data/GADM_SOV.gpkg"
gadm_country <- st_read(gadm_path_sov)%>%
  filter(!GID_0 %in% c('ATA', 'XCA', 'GRL'))

gadm_sp <- st_read(gadm_path, layer = 'gadm_410-levels — ADM_1') %>%
  left_join(read_csv("data/gadm_sov_state.csv"), by = 'GID_0') %>% select(-GID_0)%>% rename(GID_0= iso_state)%>% 
  filter(!GID_0 %in% c('ATA', 'XCA', 'GRL'))

emiss_2020_2100 <- read_parquet(paste0(out_dir, 'GBL_emissions_2020_2100_VLow.parquet'))

full_responsability_country_df <- read_parquet(paste0(out_dir, 'ISO_fairshare_resp_emissions_1970_2100_VLow.parquet'))
full_capacity_country_df <- read_parquet(paste0(out_dir, 'ISO_fairshare_capc_emissions_1970_2100_VLow.parquet'))
gap_capacity_country_2030 <- read_parquet(paste0(out_dir, 'ISO_fairshare_capacity_country_gap_2022_2030_VLow.parquet'))
gap_resp_country_2030 <- read_parquet(paste0(out_dir, 'ISO_fairshare_resp_gap_2022_2030_VLow.parquet'))
POP_1970_2100_country <- read_parquet(paste0(out_dir, 'ADM1_POP_1970_2100.parquet')) %>% group_by(GID_0, population_year)%>%
  summarise(population = sum(population, na.rm = TRUE))

POP_1970_2100 <- read_parquet(paste0(out_dir, 'ADM1_POP_1970_2100.parquet'))
emissions_og <- read_parquet("data/edgar_emissions_TOTAL_ADM1.parquet")%>% ungroup() %>% select(GID_1, NAME_1, GID_0) %>% distinct()
edgar_emissions_1970_2022 <- read_parquet(paste0(out_dir, 'ADM1_emissions_1970_2022.parquet'))
gap_capacity_region_2030 <- read_parquet(paste0(out_dir, 'ADM1_fairshare_capacity_region_gap_2022_2030_VLow.parquet'))
full_capacity_region_df <- read_parquet(paste0(out_dir, 'ADM1_fairshare_capacity_region_emissions_1970_2100_VLow.parquet'))


edgar_emissions_1970_2022_uesi<- read_parquet(paste0(out_dir, 'UESI_emissions_1970_2022.parquet'))
full_capacity_city_df  <- read_parquet(paste0(out_dir, 'UESI_fairshare_capacity_city_emissions_1970_2100_VLow.parquet'))%>%
  filter(!grepl('^NO_', uesi_id))
POP_1970_2100_city<- read_parquet(paste0(out_dir, 'UESI_POP_1970_2100.parquet'))%>%
  filter(!grepl('^NO_', uesi_id))


eu_iso3 <- c(
  "AUT", "BEL", "BGR", "HRV", "CYP", "CZE", "DNK", "EST", "FIN", "FRA",
  "DEU", "GRC", "HUN", "IRL", "ITA", "LVA", "LTU", "LUX", "MLT", "NLD",
  "POL", "PRT", "ROU", "SVK", "SVN", "ESP", "SWE"
)
### 2. TIMESERIES ###
##### 2.1 Global Trend #####

global_cap <- full_capacity_country_df %>% dplyr::group_by(year) %>% summarise(year_sum = sum(E_country_full))
global_full_resp_cap_df <- full_capacity_country_df %>% dplyr::group_by(year) %>% 
  summarise(year_sum = sum(E_country_full))%>%
  left_join(emiss_2020_2100)

# a <-global_full_resp_cap_df %>% select(year, year_sum, emiss_net_2020_2100_wo_lulucf) %>% filter(!is.na(emiss_net_2020_2100_wo_lulucf))%>%
#   mutate(diff =  emiss_net_2020_2100_wo_lulucf-year_sum)
# 
# ggplot(a, aes(x = year, y = diff))+
#   geom_line()

Cairo(paste0(plot_dir, 'Global_Timeseries_VLow.png'), type = "png", res = 100, width = 700, height = 500)
ggplot()+
  geom_line(data=subset(global_full_resp_cap_df,year<2023),
            aes(x=year,y=year_sum/(10^3),color="Historical Data"),size=1)+
  # geom_line(data=subset(emiss_2020_2100,year>2022),
  #           aes(x=year,y=emiss_lulucf/(10^3),color="LULUCF Emissions"),
  #           linetype="dashed",size=0.7)+
  geom_line(data=subset(emiss_2020_2100,year>2022),
            aes(x=year,y=emiss_neg_2020_2100/(10^3),color="Negative Emissions"),
            linetype="dashed",size=0.7)+
  geom_line(data=subset(emiss_2020_2100,year>2022),
            aes(x=year,y=emiss_pos_2020_2100/(10^3),color="Positive Emissions"),
            linetype="dashed",size=0.7)+
  geom_line(data=subset(emiss_2020_2100,year>2022),
            aes(x=year,y=emiss_net_2020_2100_wo_lulucf/(10^3),color="Net Emissions (excl. LULUCF)"),
            size=0.7)+
  ylab("Emissions (GtCO2e)")+ xlab("Year")+
  labs(title="Global Emissions Timeseries",color="Emissions", subtitle = 'Scenario: Very Low - SSP2 (Marker) (REMIND-MAgPIE 3.5-4.11)')+
  scale_color_manual(values=c(
    "Historical Data"="black",
    # "LULUCF Emissions"="#66c2a5",
    "Negative Emissions"="#d53e4f",
    "Positive Emissions"="#3288bd",
    "Net Emissions (excl. LULUCF)"="#5e4fa2"
  ))+
  guides(color = guide_legend(nrow = 2))+
  theme_ipsum()+
  theme(legend.position="bottom",
        plot.title = element_text(size=14),
        plot.subtitle = element_text(size=10))
dev.off()

##### 2.1b Global Trend - Low and Medium scenarios #####
for (scen in c("Low", "Med")) {
  
  emiss_scen <- read_parquet(paste0(out_dir, 'GBL_emissions_2020_2100_', scen, '.parquet'))
  global_scen <- read_parquet(paste0(out_dir, 'ISO_fairshare_capc_emissions_1970_2100_', scen, '.parquet')) %>%
    dplyr::group_by(year) %>%
    summarise(year_sum = sum(E_country_full)) %>%
    left_join(emiss_scen, by = "year")
  scen_subtitle <- paste0('Scenario: ', unique(emiss_scen$Scenario), ' (', unique(emiss_scen$Model), ')')
  
  Cairo(paste0(plot_dir, 'Global_Timeseries_', scen, '.png'), type = "png", res = 100, width = 700, height = 500)
  print(
    ggplot()+
      geom_line(data=subset(global_scen,year<2023),
                aes(x=year,y=year_sum/(10^3),color="Historical Data"),size=1)+
      # geom_line(data=subset(emiss_scen,year>2022),
      #           aes(x=year,y=emiss_lulucf/(10^3),color="LULUCF Emissions"),
      #           linetype="dashed",size=0.7)+
      geom_line(data=subset(emiss_scen,year>2022),
                aes(x=year,y=emiss_neg_2020_2100/(10^3),color="Negative Emissions"),
                linetype="dashed",size=0.7)+
      geom_line(data=subset(emiss_scen,year>2022),
                aes(x=year,y=emiss_pos_2020_2100/(10^3),color="Positive Emissions"),
                linetype="dashed",size=0.7)+
      geom_line(data=subset(emiss_scen,year>2022),
                aes(x=year,y=emiss_net_2020_2100_wo_lulucf/(10^3),color="Net Emissions (excl. LULUCF)"),
                size=0.7)+
      ylab("Emissions (GtCO2e)")+ xlab("Year")+
      labs(title="Global Emissions Timeseries",color="Emissions", subtitle = scen_subtitle)+
      scale_color_manual(values=c(
        "Historical Data"="black",
        # "LULUCF Emissions"="#66c2a5",
        "Negative Emissions"="#d53e4f",
        "Positive Emissions"="#3288bd",
        "Net Emissions (excl. LULUCF)"="#5e4fa2"
      ))+
      guides(color = guide_legend(nrow = 2))+
      theme_ipsum()+
      theme(legend.position="bottom",
            plot.title = element_text(size=14),
            plot.subtitle = element_text(size=10))
  )
  dev.off()
}


### 3 MAPS ###
#### Mapping functions ####
asinh_trans <- scales::trans_new(
  "inverse_hyperbolic_sine",
  transform = function(x) {asinh(x)},
  inverse = function(x) {sinh(x)})

# gap_map_plot() builds the gap map (eu = TRUE zooms into Europe); plot_gap_map_linear_trunc() and
# plot_gap_map_linear_trunc_eu() save it as before. The builder is also used for the inset maps.
gap_map_plot <- function(df, variable, scale, Title, min_val, max_val, legend_name, eu = FALSE) {

  # Calculate min, max, and midpoints
  min_value <- min_val
  max_value <- max_val

  # Create 3 equidistant points between min and 0, and 0 and max
  breaks <- c(
    min_value,
    min_value / 3 * 2,  # 2/3 between min and 0
    min_value / 3,      # 1/3 between min and 0
    0,                  # Zero point
    max_value / 3,      # 1/3 between 0 and max
    max_value / 3 * 2,  # 2/3 between 0 and max
    max_value
  )

  ggplot(df, aes(fill = df[[variable]] / scale)) +
    geom_sf(colour = '#F2F6F7') +
    scale_fill_gradientn(
      colors = c("#d53e4f", "#f46d43", "#fdae61", "#fee08b",
                 "#e6f598",
                 "#abdda4", "#66c2a5", "#3288bd", "#5e4fa2"),
      values = scales::rescale(c(-300, -200, -100, -50, 0, 50, 100, 200, 300), to = c(0, 1)),
      limits = c(min_value, max_value),
      breaks = breaks,  # Set equidistant breaks in the linear scale
      labels = round(breaks, 2)# Labels for the breaks
    ) +
    (if (eu) coord_sf(xlim = c(-25, 30), ylim = c(34, 71), crs = 4326, expand = FALSE)) +
    labs(fill = legend_name,
         title = Title) +  # Custom legend title with full subscript "2e"
    theme(legend.text = element_text(face = "bold", size=24), legend.position="left") +
    guides(fill = guide_colorbar(barwidth = 2, barheight = 50, title.position = "left",  # Ensure title is on the left
                                 title.theme = element_text(angle = 90, size = 60, vjust = 0.5,hjust = 0.5))) +
    theme_UESI() +
    theme(
      legend.position = "left",
      legend.text = element_text(size= 45),
      legend.title = element_text(size= 60, angle = 90, vjust = 0.5,hjust = 0.5),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank(),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      strip.background = element_blank(),
      strip.text.x = element_text(size = 50, face = "bold"),
      plot.title = element_text(size=80),
      text = element_text(family = "noto-sans")
    )
}

plot_gap_map_linear_trunc <- function(df, variable, scale, Title, output_file , min_val, max_val, legend_name, res = 250, width = 7000, height = 3000) {
  Cairo(output_file, type = "png", res = res, width = width, height = height)
  print(gap_map_plot(df, variable, scale, Title, min_val, max_val, legend_name))
  dev.off()
}

plot_gap_map_linear_trunc_eu <- function(df, variable, scale, Title, output_file , min_val, max_val, legend_name, res = 250, width = 4000, height = 2500) {
  Cairo(output_file, type = "png", res = res, width = width, height = height)
  print(gap_map_plot(df, variable, scale, Title, min_val, max_val, legend_name, eu = TRUE))
  dev.off()
}

# Global map with the Europe map (bottom left) and the Japan map (right) as insets, at the positions
# of Figure 1c of the paper. Positions are fractions of the global map panel (0 = left / bottom,
# 1 = right / top); the insets lose their legend and title (the global map's apply) and get a
# light grey frame.
inset_eu  <- c(left = 0,    bottom = 0,    right = 0.19, top = 0.53)
inset_jpn <- c(left = 0.89, bottom = 0.38, right = 1,    top = 0.73)
inset_style <- theme(legend.position = "none", plot.title = element_blank(), panel.border = element_blank(),
                     plot.background = element_rect(colour = "grey80", fill = "white", linewidth = 0.8))

plot_map_with_insets <- function(global, eu, jpn, output_file, res = 250, width = 7000, height = 3000) {
  p <- global +
    inset_element(eu + inset_style, left = inset_eu[["left"]], bottom = inset_eu[["bottom"]],
                  right = inset_eu[["right"]], top = inset_eu[["top"]], align_to = "panel") +
    inset_element(jpn + inset_style, left = inset_jpn[["left"]], bottom = inset_jpn[["bottom"]],
                  right = inset_jpn[["right"]], top = inset_jpn[["top"]], align_to = "panel")
  Cairo(output_file, type = "png", res = res, width = width, height = height)
  print(p)
  dev.off()
}


plot_align_map_linear_trunc <- function(df, variable, scale, Title, output_file , min_val, max_val, legend_name, res = 250, width = 7000, height = 3000) {
  
  # Calculate min, max, and midpoints
  min_value <- min_val
  max_value <- max_val
  
  # Create 3 equidistant points between min and 0, and 0 and max
  breaks <- c(
    min_value, 
    min_value / 3 * 2,  # 2/3 between min and 0
    min_value / 3,      # 1/3 between min and 0
    0,                  # Zero point
    max_value / 3,      # 1/3 between 0 and max
    max_value / 3 * 2,  # 2/3 between 0 and max
    max_value
  )
  
  # Start the plot with Cairo
  Cairo(output_file, type = "png", res = res, width = width, height = height)
  
  # Create the plot
  print(
    ggplot(df, aes(fill = df[[variable]])) +
      geom_sf() +
      scale_fill_manual(
        breaks = c("0", "1", "2"),  # Set equidistant breaks in the linear scale
        values = c("#ee6055","#ffd97d","#60d394"),
        na.value = "#F5F5F5"# Set labels
      ) +
      labs(fill = legend_name, 
           title = Title) +  # Custom legend title with full subscript "2e"
      theme(legend.text = element_text(face = "bold", size=24), legend.position="bottom") +
      # guides(fill = guide_colorbar(barwidth = 100, barheight = 2)) +
      theme_UESI() +
      theme(
        legend.position = "bottom",
        legend.text = element_text(size=45),
        legend.title = element_text(size=60),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(), 
        axis.text.y = element_blank(),  
        axis.ticks.y = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        strip.background = element_blank(),
        strip.text.x = element_text(size = 50, face = "bold"),
        plot.title = element_text(size=80),
        text = element_text(family = "noto-sans")
      )
  )
  
  # Close the Cairo device
  dev.off()
}

plot_align_map_linear_integrated <- function(df, variable, scale, Title, output_file , min_val, max_val, legend_name,
                                             breaks = c("1.5 °C", "2.0 °C", "> 2.0 °C"),
                                             values = c("#60d394","#ffd97d","#ee6055"), res = 250, width = 7000, height = 3000) {
  # breaks / values: the categories and their colours (default: the 1.5 / 2.0 / > 2.0 °C ones)

  # Start the plot with Cairo
  Cairo(output_file, type = "png", res = res, width = width, height = height)
  
  # Create the plot
  print(
    ggplot(df, aes(fill = df[[variable]])) +
      geom_sf() +
      scale_fill_manual(
        breaks = breaks,
        values = values,
        na.value = "#F5F5F5"# Set labels
      ) +
      labs(fill = legend_name, 
           title = Title) +  # Custom legend title with full subscript "2e"
      theme(legend.text = element_text(face = "bold", size=24), legend.position="bottom") +
      # guides(fill = guide_colorbar(barwidth = 100, barheight = 2)) +
      theme_UESI() +
      theme(
        legend.position = "bottom",
        legend.text = element_text(size=45),
        legend.title = element_text(size=60),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(), 
        axis.text.y = element_blank(),  
        axis.ticks.y = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        strip.background = element_blank(),
        strip.text.x = element_text(size = 50, face = "bold"),
        plot.title = element_text(size=80),
        text = element_text(family = "noto-sans")
      )
  )
  
  # Close the Cairo device
  dev.off()
}

#### Country gap map
Byear_resp_sp_country_2030 <- gadm_country %>% left_join(
  gap_resp_country_2030 %>% 
    filter(year %in% c(2022, 2030)) %>% select(GID_0, E_gvt_full, gap_E_gvt) %>%
    mutate(gap_E_gvt_prop = gap_E_gvt*100 / lag(E_gvt_full)) %>% select(GID_0, gap_E_gvt, gap_E_gvt_prop), 
  by = "GID_0")%>% filter(is.finite(gap_E_gvt_prop))%>%
  mutate(gap_E_gvt_prop_og = gap_E_gvt_prop)%>%
  mutate(gap_E_gvt_prop = case_when(gap_E_gvt_prop > 3*100  ~ 3*100 ,
                                    gap_E_gvt_prop < -3*100  ~ -3*100 ,
                                    TRUE ~ gap_E_gvt_prop))

Byear_cap_sp_country_2030 <- gadm_country %>% left_join(
  gap_capacity_country_2030 %>% 
    filter(year %in% c(2022, 2030)) %>% rename(E_gvt_full = E_country_full) %>%select(GID_0, E_gvt_full, gap_E_gvt) %>%
    mutate(gap_E_gvt_prop = gap_E_gvt*100 / lag(E_gvt_full)) %>% select(GID_0, gap_E_gvt, gap_E_gvt_prop), 
  by = "GID_0")%>% filter(is.finite(gap_E_gvt_prop))%>%
  mutate(gap_E_gvt_prop_og = gap_E_gvt_prop)%>%
  mutate(gap_E_gvt_prop = case_when(gap_E_gvt_prop > 3*100  ~ 3*100 ,
                                    gap_E_gvt_prop < -3*100  ~ -3*100 ,
                                    TRUE ~ gap_E_gvt_prop))

Byear_avg_sp_country_2030 <- gadm_country %>% left_join(
  gap_resp_country_2030 %>% 
  filter(year %in% c(2022, 2030)) %>% select(GID_0, year, E_gvt_full)%>%
  left_join(gap_capacity_country_2030 %>% 
  filter(year %in% c(2022, 2030)) %>% rename(E_gvt_full = E_country_full) %>%select(GID_0, year, E_gvt_full), 
            by = c('GID_0', 'year'), suffix = c("_resp", "_capc"))%>%
  mutate(E_gvt_avg = (E_gvt_full_resp + E_gvt_full_capc)/2)%>%
  arrange(GID_0,year)%>%
  mutate(gap_E_gvt = E_gvt_avg - lag(E_gvt_avg))%>%
  mutate(gap_E_gvt_prop = gap_E_gvt*100 / lag(E_gvt_avg))%>%
  filter(is.finite(gap_E_gvt_prop))%>%
  mutate(gap_E_gvt_prop_og = gap_E_gvt_prop)%>%
  mutate(gap_E_gvt_prop = case_when(gap_E_gvt_prop > 3*100  ~ 3*100 ,
                                    gap_E_gvt_prop < -3*100  ~ -3*100 ,
                                    TRUE ~ gap_E_gvt_prop)), by = "GID_0")
  


plot_gap_map_linear_trunc(df = Byear_resp_sp_country_2030, variable = "gap_E_gvt_prop", scale = 1, min_val = -300, max_val = 300,
                          Title = 'Responsibility approach',
                          output_file = paste0(plot_dir, 'Map_fairshare_resp_Bg_gap_2030_prop_country_VLow.png'),
                          legend_name = "2030 Allocation as percent change to 2022 levels")

plot_gap_map_linear_trunc(df = Byear_cap_sp_country_2030, variable = "gap_E_gvt_prop", scale = 1, min_val = -300, max_val = 300,
                          Title = 'Capacity approach',
                          output_file = paste0(plot_dir, 'Map_fairshare_cap_Bg_gap_2030_prop_country_VLow.png'),
                          legend_name = "2030 Allocation as percent change to 2022 levels")

plot_gap_map_linear_trunc(df = Byear_avg_sp_country_2030, variable = "gap_E_gvt_prop", scale = 1, min_val = -300, max_val = 300,
                          Title = 'Average (Responsability and Capacity) approach',
                          output_file = paste0(plot_dir, 'Map_fairshare_avg_Bg_gap_2030_prop_country_VLow.png'),
                          legend_name = "2030 Allocation as percent change to 2022 levels")

#### Region gap map ####
Byear_cap_sp_2030 <- gadm_sp %>% left_join(gap_capacity_region_2030 %>%                              
                                        filter(year %in% c(2022, 2030)) %>% select(GID_1, GHG_e, gap_E_gvt) %>%
                                        mutate(gap_E_gvt_prop = gap_E_gvt*100  / lag(GHG_e)) %>% select(GID_1,gap_E_gvt, gap_E_gvt_prop), 
                                      by = "GID_1")%>% filter(is.finite(gap_E_gvt_prop))%>%
  mutate(gap_E_gvt_prop_og = gap_E_gvt_prop)%>%
  mutate(gap_E_gvt_prop = case_when(gap_E_gvt_prop > 3*100  ~ 3*100 ,
                                    gap_E_gvt_prop < -3*100  ~ -3*100 ,
                                    TRUE ~ gap_E_gvt_prop))

# Global region gap map with the Europe and Japan maps as insets
plot_map_with_insets(
  global = gap_map_plot(Byear_cap_sp_2030, variable = "gap_E_gvt_prop", scale = 1, min_val = -300, max_val = 300,
                        Title = 'Capacity approach',
                        legend_name = "2030 Allocation as percent change to 2022 levels"),
  eu     = gap_map_plot(Byear_cap_sp_2030, variable = "gap_E_gvt_prop", scale = 1, min_val = -300, max_val = 300,
                        Title = 'Capacity approach',
                        legend_name = "2030 Allocation as percent change to 2022 levels", eu = TRUE),
  jpn    = gap_map_plot(Byear_cap_sp_2030 %>% filter(GID_0 == "JPN"), variable = "gap_E_gvt_prop", scale = 1, min_val = -300, max_val = 300,
                        Title = 'Capacity approach',
                        legend_name = "2030 Allocation as percent change to 2022 levels"),
  output_file = paste0(plot_dir, 'Map_fairshare_cap_reg_Bg_gap_2030_prop_VLow_insets.png'))

#### Comparative analysis ####

wb_context <- read_csv('data/WB_class.csv')
oecd_df <- data.frame(
  iso = c("AUS", "AUT", "BEL", "CAN", "CHL", "COL", "CZE", "DNK", "EST",
           "FIN", "FRA", "DEU", "GRC", "HUN", "ISL", "IRL", "ISR", "ITA",
           "JPN", "KOR", "LVA", "LTU", "LUX", "MEX", "NLD", "NZL", "NOR",
           "POL", "PRT", "SVK", "SVN", "ESP", "SWE", "CHE", "TUR", "GBR",
           "USA"),
  oecd = "OECD"
)


full_resp_cap_df_iso <- full_responsability_country_df %>% select(GID_0, E_gvt_full, year)%>% rename(GHG_e_resp = E_gvt_full)%>%
  left_join(full_capacity_country_df %>% select(GID_0, E_country_full, year)%>% rename(GHG_e_capc = E_country_full), by = c('GID_0', 'year'))%>%
  left_join(POP_1970_2100_country, by = c('GID_0', 'year'='population_year'))%>%
  left_join(wb_context, by = c('GID_0'='iso'))%>%
  left_join(oecd_df, by = c('GID_0'='iso'))%>%
  mutate(region_wb = region)%>%
  mutate(region = coalesce(oecd, region_wb))%>%
  mutate(GHG_e_capc_og = GHG_e_capc)%>%
  mutate(GHG_e_capc = (GHG_e_resp + GHG_e_capc_og)/2)%>%
  mutate(GHG_e_capc_pc = GHG_e_capc*(10^6)/population)%>%
  group_by(region) %>%
  mutate(pop_size = mean(population, na.rm = TRUE))

full_resp_cap_region_df <- full_capacity_region_df %>% 
  select(GID_1, GHG_e, year)%>% rename(GHG_e_capc = GHG_e) %>%
  left_join(POP_1970_2100, by = c('GID_1', 'year'='population_year'))%>%
  left_join(wb_context, by = c('GID_0'='iso'))%>%
  left_join(oecd_df, by = c('GID_0'='iso'))%>%
  mutate(region_wb = region)%>%
  mutate(region = coalesce(oecd, region_wb))%>%
  mutate(GHG_e_capc_pc = GHG_e_capc*(10^6)/population)


full_resp_cap_city_df <- full_capacity_city_df %>% rename(GHG_e_capc = GHG_e) %>%
  mutate(GID_0 = str_sub(uesi_id, 1, 3))%>%
  left_join(wb_context, by = c('GID_0'='iso'))%>%
  left_join(oecd_df, by = c('GID_0'='iso'))%>%
  mutate(region_wb = region)%>%
  mutate(region = coalesce(oecd, region_wb))%>%
  left_join(POP_1970_2100_city, by = c('uesi_id', 'year'='population_year'))%>%
  mutate(GHG_e_capc_pc = GHG_e_capc*(10^6)/population)

full_resp_cap_region_agg <- full_resp_cap_df_iso %>% 
  group_by(year, region_wb)%>% summarize(GHG_e_resp_agg = sum(GHG_e_resp, na.rm=TRUE),
                                   GHG_e_capc_agg = sum(GHG_e_capc_og, na.rm=TRUE))%>%
  filter(!is.na(region_wb))
                                
Cairo(paste0(plot_dir, 'Region_Timeseries_Resp_VLow.png'), type = "png", res = 100, width = 1400, height = 1400)
ggplot()+
  geom_line(data=subset(full_resp_cap_region_agg,year<2023),
            aes(x=year,y=GHG_e_resp_agg/(10^3),color=region_wb),
            linetype="dashed",size=1.2)+
  geom_line(data=subset(full_resp_cap_region_agg,year>2023),
            aes(x=year,y=GHG_e_resp_agg/(10^3),color=region_wb),
            size=1.2)+
  ylab("Emissions (GtCO2e)")+ xlab("Year")+
  labs(title="Regional Emissions Timeseries",color="Region", subtitle = 'Responsability Allocation')+
  guides(color = guide_legend(nrow = 2))+
  facet_wrap(~region_wb, scales = "free_y")+
  theme_ipsum()+
  theme(legend.position="bottom",
        plot.title = element_text(size=16),
        plot.subtitle = element_text(size=12))
dev.off()

Cairo(paste0(plot_dir, 'Region_Timeseries_Cap_VLow.png'), type = "png", res = 100, width = 1400, height = 1400)
ggplot()+
  geom_line(data=subset(full_resp_cap_region_agg,year<2023),
            aes(x=year,y=GHG_e_capc_agg/(10^3),color=region_wb),
            linetype="dashed",size=1.2)+
  geom_line(data=subset(full_resp_cap_region_agg,year>2023),
            aes(x=year,y=GHG_e_capc_agg/(10^3),color=region_wb),
            size=1.2)+
  ylab("Emissions (GtCO2e)")+ xlab("Year")+
  labs(title="Regional Emissions Timeseries",color="Region", subtitle = 'Capacity Allocation')+
  guides(color = guide_legend(nrow = 2))+
  facet_wrap(~region_wb, scales = "free_y")+
  theme_ipsum()+
  theme(legend.position="bottom",
        plot.title = element_text(size=16),
        plot.subtitle = element_text(size=12))
dev.off()


eu_iso <- c("AUT", "BEL", "BGR", "HRV", "CYP", "CZE", "DNK", "EST", "FIN", 
             "FRA", "DEU", "GRC", "HUN", "IRL", "ITA", "LVA", "LTU", "LUX", 
             "MLT", "NLD", "POL", "PRT", "ROU", "SVK", "SVN", "ESP", "SWE")

## Comparative plots
full_resp_cap_df_2022_comp_eu <- full_responsability_country_df %>% select(GID_0, E_gvt_full, year)%>% rename(GHG_e_resp = E_gvt_full)%>%
  left_join(full_capacity_country_df %>% select(GID_0, E_country_full, year)%>% rename(GHG_e_capc = E_country_full), by = c('GID_0', 'year'))%>%
  left_join(POP_1970_2100_country, by = c('GID_0', 'year'='population_year'))%>%
  filter(GID_0 %in% eu_iso)%>% ungroup()%>%
  group_by(year)%>%
  summarise(GHG_e_resp = sum(GHG_e_resp), GHG_e_capc = sum(GHG_e_capc), population = sum(population))%>%
  mutate(GHG_e_capc_og = GHG_e_capc)%>%
  mutate(GHG_e_capc = (GHG_e_resp + GHG_e_capc_og)/2)%>%
  mutate(GHG_e_capc_pc = GHG_e_capc*(10^6)/population)%>%
  mutate(global_region = "European Union")

full_resp_cap_df_2022_comp_og <- full_resp_cap_region_df  %>% group_by(GID_1) %>%
  mutate(ref_cap_2022 = GHG_e_capc_pc[year == 2022])%>%
  mutate(GHG_e_capc_pc_ref = GHG_e_capc_pc/ref_cap_2022)

full_resp_cap_df_iso_2022_comp_og  <- full_resp_cap_df_iso %>% group_by(GID_0) %>%
  mutate(ref_cap_2022 = GHG_e_capc_pc[year == 2022])%>%
  mutate(GHG_e_capc_pc_ref = GHG_e_capc_pc/ref_cap_2022)

full_resp_cap_df_city_2022_comp_og  <- full_resp_cap_city_df%>% 
  group_by(uesi_id) %>%
  mutate(ref_cap_2022 = GHG_e_capc_pc[year == 2022])%>%
  mutate(GHG_e_capc_pc_ref = GHG_e_capc_pc/ref_cap_2022)

countries <- c("USA", "CHN", "IND", "KEN")

full_resp_cap_df_city_2022_comp <- full_resp_cap_df_city_2022_comp_og %>% filter(GID_0 %in% countries) %>% 
                                   mutate(GID_0 = factor(GID_0, levels = c("USA", "CHN", "IND", "KEN")))

full_resp_cap_df_2022_comp<- full_resp_cap_df_2022_comp_og %>% filter(GID_0 %in% countries) %>% 
  mutate(GID_0 = factor(GID_0, levels = c("USA", "CHN", "IND", "KEN")))
         
full_resp_cap_df_iso_2022_comp<- full_resp_cap_df_iso_2022_comp_og %>% filter(GID_0 %in% countries) %>% 
  mutate(GID_0 = factor(GID_0, levels = c("USA", "CHN", "IND", "KEN")))

countries <- c("USA", "CHN", "IND", "KEN", "AUS")

full_resp_cap_df_city_2022_comp <- full_resp_cap_df_city_2022_comp_og %>% filter(GID_0 %in% c(countries, eu_iso))%>%
  mutate(global_region = case_when(GID_0 %in% eu_iso ~ "European Union",
                                   GID_0 == "USA" ~ "United States",
                                   GID_0 == "CHN" ~ "China",
                                   GID_0 == "IND" ~ 'India',
                                   GID_0 == "KEN" ~ 'Kenya',
                                   GID_0 == "AUS" ~ 'Australia'))%>%
  mutate(GID_0 = factor(GID_0, levels = c("European Union","United States","China",'India','Kenia','Australia')))

full_resp_cap_df_2022_comp<- full_resp_cap_df_2022_comp_og %>% filter(GID_0 %in% c(countries, eu_iso)) %>% 
  mutate(global_region = case_when(GID_0 %in% eu_iso ~ "European Union",
                                   GID_0 == "USA" ~ "United States",
                                   GID_0 == "CHN" ~ "China",
                                   GID_0 == "IND" ~ 'India',
                                   GID_0 == "KEN" ~ 'Kenya',
                                   GID_0 == "AUS" ~ 'Australia'))%>%
mutate(GID_0 = factor(GID_0, levels = c("European Union","United States","China",'India','Kenia','Australia')))

full_resp_cap_df_iso_2022_comp<- full_resp_cap_df_iso_2022_comp_og %>% filter(GID_0 %in% c(countries, eu_iso)) %>% 
  mutate(global_region = case_when(GID_0 %in% eu_iso ~ "European Union",
                                   GID_0 == "USA" ~ "United States",
                                   GID_0 == "CHN" ~ "China",
                                   GID_0 == "IND" ~ 'India',
                                   GID_0 == "KEN" ~ 'Kenya',
                                   GID_0 == "AUS" ~ 'Australia'))%>%
mutate(GID_0 = factor(GID_0, levels = c("European Union","United States","China",'India','Kenia','Australia')))

Cairo(paste0(plot_dir, "fairshare_cap_country_region_timeseries_abs_VLow_EU.png"), type = "png", res=250, width = 6000, height = 1500)
(ggplot()+ 
    geom_line(data = full_resp_cap_df_city_2022_comp   %>% filter(year > 2022), aes(x = year, y=GHG_e_capc_pc, group = uesi_id, color = 'Cities'), alpha = 0.3, size = 0.5)+
    geom_line(data = full_resp_cap_df_2022_comp %>% filter(year > 2022), aes(x = year, y=GHG_e_capc_pc, group = GID_1, color = 'Regions'), alpha = 0.3, size = 0.5)+
    geom_line(data = full_resp_cap_df_iso_2022_comp%>% filter(year > 2022), aes(x = year, y=GHG_e_capc_pc, group = country, color = 'Country'), alpha = 0.7, size = 0.5)+
    geom_line(data = full_resp_cap_df_city_2022_comp %>%  filter(!year > 2022), aes(x = year, y=GHG_e_capc_pc, group = uesi_id, color = 'Cities'), alpha = 0.3, size = 0.5)+
    geom_line(data = full_resp_cap_df_2022_comp %>% filter(!year > 2022), aes(x = year, y=GHG_e_capc_pc, group = GID_1,color = 'Regions'), alpha = 0.3, size = 0.5, size = 0.5)+
    geom_line(data = full_resp_cap_df_iso_2022_comp%>% filter(!year > 2022), aes(x = year, y=GHG_e_capc_pc, group = country, color = 'Country'), alpha = 0.7, size = 0.5)+
    geom_line(data = full_resp_cap_df_2022_comp_eu  %>% filter(year > 2022), aes(x = year, y=GHG_e_capc_pc, color = 'EU'), size= 0.6)+
    geom_line(data = full_resp_cap_df_2022_comp_eu  %>% filter(!year > 2022), aes(x = year, y=GHG_e_capc_pc, color = 'EU'), size = 0.6)+
    # geom_point(data = full_resp_cap_df_region %>% filter(GID_0 == 'USA'), aes(x = year, y=GHG_e_capc_pc), size = 7)+
    # geom_abline(intercept = 0)+
    # geom_text(label=paste0(full_resp_cap_df_2030$NAME_1, ", ", full_resp_cap_df_2030$GID_0))+
    scale_color_manual(
      name = "Entities",
      values = c(
        "Cities" = "#949D43",
        "Regions" = "#57879E",
        "Country" = "#E84855",
        "EU" = "black"
      )) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "black", size = 0.5)+
    scale_y_continuous(
      transform = asinh_trans(),
      # This calculates equidistant breaks in the transformed (asinh) space
      breaks = function(x) {
        tr <- asinh_trans()
        rng <- tr$transform(x)
        # Sequence in the transformed space, then back-transformed to data space
        tr$inverse(seq(min(rng), max(rng), length.out = 5))
      },
      labels = function(x) round(x, 0) # Keeps labels clean
    ) +
    scale_x_continuous(
      breaks = seq(1970, 2100, by = 10),
      labels = function(x) ifelse(x %in% c(1970, 1990, 2010, 2022, 2030, 2050, 2070, 2100), x, ""),
      limits = c(1970, 2100)
    ) +
    labs(x= 'Year', y = 'Capacity Allocation per capita (TCO2eq)', 
         title = 'Capacity Allocation Time Series') + 
    facet_wrap(~global_region, scales = 'free_y', nrow = 1)+
    theme_UESI()+
    theme(
      legend.position = "bottom",
      legend.text = element_text(size=40),
      legend.title = element_text(size=50),
      axis.text.x = element_text(size = 30),
      axis.title.x = element_text(size = 50),
      axis.ticks.x = element_blank(), 
      axis.text.y = element_text(size = 25),
      axis.title.y = element_text(size = 40),
      axis.ticks.y = element_blank(),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      strip.background = element_blank(),
      strip.text.x = element_text(size = 50, face = "bold"),
      plot.title = element_text(size=60),
      text = element_text(family = "noto-sans")
    ))%>% print()
dev.off()


#### Target Comparison ####
### 1.5 degree ###

# Country
gca_targets_country_df<- read_parquet(paste0(out_dir, 'ndc_targets_prio_country.parquet'))%>%
  mutate(GHG_self = GHG_self/(10^6))%>%
  ungroup()

write_csv(gca_targets_country_df, paste0(out_dir, 'ndc_targets_country.csv'))

full_resp_cap_target_iso_df <- full_resp_cap_df_iso %>% 
  right_join(gca_targets_country_df, by = c('GID_0'='iso', 'year'))%>%
  mutate(resp_fair = case_when(GHG_e_resp > GHG_self ~ 1,
                               GHG_e_resp < GHG_self ~ 0,
                               TRUE ~ NA))%>%
  mutate(capc_fair = case_when(GHG_e_capc > GHG_self ~ 1,
                               GHG_e_capc < GHG_self ~ 0,
                               TRUE ~ NA))%>%
  filter(year == 2030)

full_resp_cap_target_iso <- gadm_country %>% 
  left_join(full_resp_cap_target_iso_df, by = c('GID_0'))

##

gca_targets_region_df_baseline<- read_parquet(paste0(out_dir, 'self_reported_targets_prio_region.parquet'))%>%
  group_by(GDAM_id, iso, name)%>% add_count()%>%
  filter(n==1)%>%
  mutate(year = 2022)%>%
  left_join(edgar_emissions_1970_2022, by = c('GDAM_id'='GID_1', 'year'))%>%
  mutate(GHG_self = total_GHG*(10^6))%>%
  select(GDAM_id, name, iso, GHG_self, year)
  
gca_targets_region_df_int<- read_parquet(paste0(out_dir, 'self_reported_targets_prio_region.parquet'))%>%
  rbind(gca_targets_region_df_baseline)%>%
  group_by(GDAM_id, iso, name)%>% add_count()%>%
  filter(n>=2)%>%
  select(-n) %>% distinct()%>% ungroup()%>%
  group_by(GDAM_id, iso, name, year)%>%
  slice_min(GHG_self)%>% ungroup()%>% 
  group_by(GDAM_id, iso, name)%>%
  complete(year = full_seq(year, 1)) %>%
  # Linearly interpolate GHG_self values within each group
  mutate(GHG_self = approx(year, GHG_self, year)$y) %>%
  mutate(GHG_self = GHG_self/(10^6))%>%
  ungroup()

full_resp_cap_target_df <- full_resp_cap_region_df%>%
  right_join(gca_targets_region_df_int, by = c('GID_1'='GDAM_id', 'year'))%>%
  filter(GID_1 %in% gca_targets_region_df_int$GDAM_id)%>%
  mutate(capc_fair = case_when(GHG_e_capc > GHG_self ~ 1,
                               GHG_e_capc < GHG_self ~ 0,
                               TRUE ~ NA))%>%
  mutate(sum_approach = capc_fair)%>%
  filter(year == 2030)

write_csv(gca_targets_region_df_int, paste0(out_dir, 'regions_targets.csv'))

full_resp_cap_target <- gadm_sp %>% 
  left_join(full_resp_cap_target_df, by = c('GID_1', 'GID_0'))
  

### 2 degree ###


full_responsability_country_df_2deg <- read_parquet(paste0(out_dir, 'ISO_fairshare_resp_emissions_1970_2100_Low.parquet'))
full_capacity_country_df_2deg <- read_parquet(paste0(out_dir, 'ISO_fairshare_capc_emissions_1970_2100_Low.parquet'))
full_capacity_region_df_2deg <- read_parquet(paste0(out_dir, 'ADM1_fairshare_capacity_region_emissions_1970_2100_Low.parquet'))

wb_context <- read_csv('data/WB_class.csv')
oecd_df <- data.frame(
  iso = c("AUS", "AUT", "BEL", "CAN", "CHL", "COL", "CZE", "DNK", "EST",
          "FIN", "FRA", "DEU", "GRC", "HUN", "ISL", "IRL", "ISR", "ITA",
          "JPN", "KOR", "LVA", "LTU", "LUX", "MEX", "NLD", "NZL", "NOR",
          "POL", "PRT", "SVK", "SVN", "ESP", "SWE", "CHE", "TUR", "GBR",
          "USA"),
  oecd = "OECD"
)

full_resp_cap_df_iso_2deg <- full_responsability_country_df_2deg %>% select(GID_0, E_gvt_full, year)%>% rename(GHG_e_resp = E_gvt_full)%>%
  left_join(full_capacity_country_df_2deg %>% select(GID_0, E_country_full, year)%>% rename(GHG_e_capc = E_country_full), by = c('GID_0', 'year'))%>%
  left_join(POP_1970_2100_country, by = c('GID_0', 'year'='population_year'))%>%
  left_join(wb_context, by = c('GID_0'='iso'))%>%
  left_join(oecd_df, by = c('GID_0'='iso'))%>%
  mutate(region_wb = region)%>%
  mutate(region = coalesce(oecd, region_wb))%>%
  mutate(GHG_e_capc_og = GHG_e_capc)%>%
  mutate(GHG_e_capc = (GHG_e_resp + GHG_e_capc_og)/2)%>%
  mutate(GHG_e_capc_pc = GHG_e_capc*(10^6)/population)%>%
  group_by(region) %>%
  mutate(pop_size = mean(population, na.rm = TRUE))

full_resp_cap_region_df_2deg <- full_capacity_region_df_2deg %>% 
  select(GID_1, GHG_e, year)%>% rename(GHG_e_capc = GHG_e) %>%
  left_join(POP_1970_2100, by = c('GID_1', 'year'='population_year'))%>%
  left_join(wb_context, by = c('GID_0'='iso'))%>%
  left_join(oecd_df, by = c('GID_0'='iso'))%>%
  mutate(region_wb = region)%>%
  mutate(region = coalesce(oecd, region_wb))%>%
  mutate(GHG_e_capc_pc = GHG_e_capc*(10^6)/population)


full_resp_cap_target_df_2deg <- full_resp_cap_region_df_2deg %>%
  right_join(gca_targets_region_df_int, by = c('GID_1'='GDAM_id', 'year'))%>%
  filter(GID_1 %in% gca_targets_region_df_int$GDAM_id)%>%
  mutate(capc_fair = case_when(GHG_e_capc > GHG_self ~ 1,
                               GHG_e_capc < GHG_self ~ 0,
                               TRUE ~ NA))%>%
  mutate(sum_approach = capc_fair)%>%
  filter(year == 2030)

full_resp_cap_target_2deg <- gadm_sp %>% 
  left_join(full_resp_cap_target_df_2deg, by = c('GID_1', 'GID_0'))


full_resp_cap_target_iso_df_2deg <- full_resp_cap_df_iso_2deg%>% 
  right_join(gca_targets_country_df, by = c('GID_0'='iso', 'year'))%>%
  mutate(resp_fair = case_when(GHG_e_resp > GHG_self ~ 1,
                               GHG_e_resp < GHG_self ~ 0,
                               TRUE ~ NA))%>%
  mutate(capc_fair = case_when(GHG_e_capc > GHG_self ~ 1,
                               GHG_e_capc < GHG_self ~ 0,
                               TRUE ~ NA))%>%
  filter(year == 2030)

full_resp_cap_target_iso_2deg <- gadm_country %>% 
  left_join(full_resp_cap_target_iso_df_2deg, by = c('GID_0'))


#### Pledge assessment, one scenario at a time ####
# Each 2030 pledge is compared with the allocation of one scenario (Very Low, Low, Medium), in
# separate plots:
#   Yes -> the allocation is above the pledge (pledge aligned with the scenario)
#   No  -> the allocation is below the pledge
# The allocations are the ones the VLow / Low assessment above used: for countries
# GHG_e_int = (GHG_e_resp + GHG_e_capc) / 2, where GHG_e_capc is already the average
# (responsibility + capacity) / 2, as in full_resp_cap_df_iso; for regions and cities their allocation.
assessment_scenarios <- c(VLow = "Very Low", Low = "Low", Med = "Medium")
assessment_breaks <- c("Yes", "No")
assessment_values <- c(Yes = "#66c2a5", No = "#d53e4f")
assessment_legend <- function(scen) paste0("Pledge aligned with ", assessment_scenarios[[scen]], " Scenario")

align_yes_no <- function(allocation, pledge) {
  case_when(allocation > pledge ~ "Yes",
            allocation < pledge ~ "No",
            TRUE ~ NA_character_)
}

assessment_country <- function(scen) {
  read_parquet(paste0(out_dir, 'ISO_fairshare_resp_emissions_1970_2100_', scen, '.parquet')) %>% ungroup() %>%
    select(GID_0, E_gvt_full, year) %>% rename(GHG_e_resp = E_gvt_full) %>%
    left_join(read_parquet(paste0(out_dir, 'ISO_fairshare_capc_emissions_1970_2100_', scen, '.parquet')) %>% ungroup() %>%
                select(GID_0, E_country_full, year) %>% rename(GHG_e_capc_og = E_country_full),
              by = c('GID_0', 'year')) %>%
    mutate(GHG_e_capc = (GHG_e_resp + GHG_e_capc_og)/2) %>%
    right_join(gca_targets_country_df %>% ungroup(), by = c('GID_0'='iso', 'year')) %>%
    mutate(GHG_e_int = (GHG_e_resp + GHG_e_capc)/2,
           align_final = align_yes_no(GHG_e_int, GHG_self)) %>%
    filter(year == 2030, !is.na(align_final))
}

assessment_region <- function(scen) {
  read_parquet(paste0(out_dir, 'ADM1_fairshare_capacity_region_emissions_1970_2100_', scen, '.parquet')) %>% ungroup() %>%
    select(GID_1, GHG_e, year) %>% rename(GHG_e_capc = GHG_e) %>%
    left_join(POP_1970_2100 %>% ungroup() %>% distinct(GID_1, GID_0), by = 'GID_1') %>%
    right_join(gca_targets_region_df_int, by = c('GID_1'='GDAM_id', 'year')) %>%
    mutate(align_final = align_yes_no(GHG_e_capc, GHG_self)) %>%
    filter(year == 2030)
}

assessment_city <- function(scen) {
  read_parquet(paste0(out_dir, 'UESI_fairshare_capacity_city_emissions_1970_2100_', scen, '.parquet')) %>% ungroup() %>%
    select(uesi_id, GHG_e, year) %>% rename(GHG_e_capc = GHG_e) %>%
    right_join(gca_targets_city_df, by = c('uesi_id', 'year')) %>%
    mutate(align_final = align_yes_no(GHG_e_capc, GHG_self)) %>%
    filter(year == 2030, !is.na(align_final)) %>%
    left_join(area_centroid_Diss, by = 'uesi_id')
}

for (scen in names(assessment_scenarios)) {
  plot_align_map_linear_integrated(df = gadm_country %>% left_join(assessment_country(scen), by = c('GID_0')),
                                   variable = "align_final", scale = 1, min_val = 0, max_val = 2,
                                   Title = 'Comparison of pledges with averaged fairshare allocations',
                                   output_file = paste0(plot_dir, 'Map_fairshare_assessment_country_', scen, '.png'),
                                   legend_name = assessment_legend(scen),
                                   breaks = assessment_breaks, values = assessment_values)
}

## City Alignment
area_centroid_Diss_raw  <- read_csv('data/area_D_cities.csv')
area_centroid_Diss <- st_as_sf(data.frame(area_centroid_Diss_raw, geom= geojson_sf(area_centroid_Diss_raw$centroid)))%>%
  mutate(long_city = unlist(purrr::map(.$geometry,1)),
         lat_city = unlist(purrr::map(.$geometry,2)))%>% as.data.frame()%>%
  rename(area_city = area)%>%
  select(area_city, uesi_id, lat_city, long_city)

 
gca_targets_city_df_baseline<- read_parquet(paste0(out_dir, 'self_reported_targets_prio_cities.parquet'))%>%
  group_by(uesi_id, iso, name)%>% add_count()%>%
  filter(n==1)%>%
  mutate(year = 2022)%>%
  left_join(edgar_emissions_1970_2022_uesi, by = c('uesi_id', 'year'))%>%
  mutate(GHG_self = total_GHG)%>%
  select(uesi_id, name, iso, GHG_self, year)%>% 
  filter(!is.na(GHG_self))


gca_targets_city_df<- read_parquet(paste0(out_dir, 'self_reported_targets_prio_cities.parquet'))%>%
  select(uesi_id, name, iso, GHG_self, year)%>%
  rbind(gca_targets_city_df_baseline)%>%
  group_by(uesi_id, iso, name)%>% add_count()%>%
  filter(n>=2)%>% select(-n) %>% distinct()%>% ungroup()%>%
  group_by(uesi_id, iso, name, year)%>%
  slice_min(GHG_self)%>% ungroup()%>% 
  group_by(uesi_id, iso, name)%>%
  complete(year = full_seq(year, 1)) %>%
  # Linearly interpolate GHG_self values within each group
  mutate(GHG_self = approx(year, GHG_self, year)$y) %>%
  ungroup()

write_csv(gca_targets_city_df, paste0(out_dir, 'city_targets.csv'))

full_resp_cap_city_df <- read_parquet(paste0(out_dir, 'UESI_fairshare_capacity_city_emissions_1970_2100_VLow.parquet')) %>% 
  rename(GHG_e_capc = GHG_e) %>%
  mutate(GID_0 = str_sub(uesi_id, 1, 3))%>%
  left_join(wb_context, by = c('GID_0'='iso'))%>%
  left_join(oecd_df, by = c('GID_0'='iso'))%>%
  mutate(region_wb = region)%>%
  mutate(region = coalesce(oecd, region_wb))%>%
  left_join(read_parquet(paste0(out_dir, 'UESI_POP_1970_2100.parquet')), by = c('uesi_id', 'year'='population_year'))%>%
  mutate(GHG_e_capc_pc = GHG_e_capc*(10^6)/population)%>%
  group_by(region) %>%
  mutate(pop_size = mean(population, na.rm = TRUE))

full_resp_cap_city_df_2deg <- read_parquet(paste0(out_dir, 'UESI_fairshare_capacity_city_emissions_1970_2100_Low.parquet')) %>% 
  rename(GHG_e_capc = GHG_e)%>%
  mutate(GID_0 = str_sub(uesi_id, 1, 3))%>%
  left_join(wb_context, by = c('GID_0'='iso'))%>%
  left_join(oecd_df, by = c('GID_0'='iso'))%>%
  mutate(region_wb = region)%>%
  mutate(region = coalesce(oecd, region_wb))%>%
  left_join(read_parquet(paste0(out_dir, 'UESI_POP_1970_2100.parquet')), by = c('uesi_id', 'year'='population_year'))%>%
  mutate(GHG_e_capc_pc = GHG_e_capc*(10^6)/population)%>%
  group_by(region) %>%
  mutate(pop_size = mean(population, na.rm = TRUE))

full_resp_cap_city_df_15_2deg <- full_resp_cap_city_df_2deg %>%
  left_join(full_resp_cap_city_df,
            by = c("uesi_id", "year", "GID_0", "country", "region", "wb_income_group",
                   "oecd", "region_wb", "population"),
            suffix = c("_2deg", "_15deg"))


## Summarize table
country_vlow <- assessment_country("VLow")

region_vlow <- assessment_region("VLow")

city_vlow <- assessment_city("VLow")%>%
  mutate(GID_0 = str_sub(uesi_id, 1, 3))

full_resp_cap_target_df_15_2deg_country_city <- rbind(
  region_vlow %>% 
  ungroup()%>% select(GID_0, GID_1, year, align_final) %>% 
    mutate(entity_type = 'Region') %>% rename(entity_id = GID_1),
  city_vlow %>% 
  ungroup()%>% select(GID_0, uesi_id, year, align_final)%>% 
    mutate(entity_type = 'City') %>% rename(entity_id = uesi_id)
  )%>%
  left_join(country_vlow %>% select(GID_0, year, align_final), 
            by = c('GID_0', 'year'), suffix = c("_entity", "_country"),
  )%>%
  mutate(ambition_country = case_when(align_final_entity == 'Yes' & align_final_country == 'No' ~ 'More Ambitious',
                                      align_final_entity == 'Yes' & align_final_country == 'Yes' ~ 'As Ambitious (Aligned)',
                                      align_final_entity == 'No' & align_final_country == 'No' ~ 'As Ambitious (Not Aligned)',
                                      align_final_entity == 'No' & align_final_country == 'Yes' ~ 'Less Ambitious'))

summary_df <- full_resp_cap_target_df_15_2deg_country_city %>%
  group_by(entity_type, ambition_country) %>%
  summarise(count = n(), .groups = "drop")%>%
  group_by(entity_type) %>%
  mutate(percent = round((count / sum(count)) * 100,2))

assessment_country("VLow") %>% count(align_final)
assessment_country("Low") %>% count(align_final)
assessment_country("Med") %>% count(align_final)

assessment_region("VLow")  %>% count(align_final)
assessment_region("Low")  %>% count(align_final)
assessment_region("Med")  %>% count(align_final)

assessment_city("VLow")    %>% count(align_final)
assessment_city("Low")    %>% count(align_final)
assessment_city("Med")    %>% count(align_final)

### Region and city alignment, one scenario at a time ####
# view: "global", "JPN" (Japan only) or "EU" (zoom into Europe, no legend or title)
assessment_map_plot <- function(regions, cities, legend_name, view = "global") {
  if (view == "JPN") {
    regions <- regions %>% filter(iso == 'JPN')
    cities  <- cities %>% filter(iso == 'JPN')
  }
  p <- ggplot(regions) +
    geom_sf(aes(fill = align_final))+
    scale_fill_manual(
      breaks = assessment_breaks,
      values = assessment_values,
      na.value = "#F5F5F5"# Set labels
    ) +
    geom_point(data = cities, aes(x = long_city, y = lat_city, fill = align_final), colour="black",pch=21, size = 5)
  if (view == "EU") {
    p +
      # Zooming into the EU region
      coord_sf(xlim = c(-25, 30), ylim = c(34, 71), crs = 4326, expand = FALSE) +
      labs(fill = "",
           title = "",
           x = "", y = "") +
      theme_UESI() +
      theme(
        legend.position = "none",
        legend.text = element_text(size = 45),
        legend.title = element_text(size = 60),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        strip.background = element_blank(),
        strip.text.x = element_text(size = 50, face = "bold"),
        plot.title = element_text(size = 80),
        text = element_text(family = "noto-sans")
      )
  } else {
    p +
      labs(fill = legend_name,
           title = "Comparison of pledges with averaged fairshare allocations",
           x = "", y="") +  # Custom legend title with full subscript "2e"
      theme(legend.text = element_text(face = "bold", size=35), legend.position="bottom") +
      theme_UESI() +
      theme(
        legend.position = "bottom",
        legend.text = element_text(size=45),
        legend.title = element_text(size=60),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        strip.background = element_blank(),
        strip.text.x = element_text(size = 50, face = "bold"),
        plot.title = element_text(size=80),
        text = element_text(family = "noto-sans")
      )
  }
}

for (scen in names(assessment_scenarios)) {
  regions_scen <- gadm_sp %>% left_join(assessment_region(scen), by = c('GID_1', 'GID_0'))
  cities_scen  <- assessment_city(scen)
  legend_scen  <- assessment_legend(scen)

  map_global <- assessment_map_plot(regions_scen, cities_scen, legend_scen)
  map_JPN    <- assessment_map_plot(regions_scen, cities_scen, legend_scen, view = "JPN")
  map_EU     <- assessment_map_plot(regions_scen, cities_scen, legend_scen, view = "EU")

  # global map with the Europe and Japan maps as insets
  plot_map_with_insets(map_global, map_EU, map_JPN,
                       output_file = paste0(plot_dir, 'Map_fairshare_assessment_region_city_', scen, '_insets.png'))
}

### Case Studies
pilot_cities <- c("IND_R9381363", "FRA_R7444", "USA_R111968")
pilot_regions <- c("IND.36_1","FRA.8_1", "USA.5_1")
pilot_iso <- c("IND","FRA", "USA")

# >>> NEW (Medium): build Medium scenario data frames, same steps as the _2deg (Low) ones
full_responsability_country_df_med <- read_parquet(paste0(out_dir, 'ISO_fairshare_resp_emissions_1970_2100_Med.parquet'))
full_capacity_country_df_med <- read_parquet(paste0(out_dir, 'ISO_fairshare_capc_emissions_1970_2100_Med.parquet'))
full_capacity_region_df_med <- read_parquet(paste0(out_dir, 'ADM1_fairshare_capacity_region_emissions_1970_2100_Med.parquet'))

full_resp_cap_df_iso_med <- full_responsability_country_df_med %>% select(GID_0, E_gvt_full, year)%>% rename(GHG_e_resp = E_gvt_full)%>%
  left_join(full_capacity_country_df_med %>% select(GID_0, E_country_full, year)%>% rename(GHG_e_capc = E_country_full), by = c('GID_0', 'year'))%>%
  left_join(POP_1970_2100_country, by = c('GID_0', 'year'='population_year'))%>%
  left_join(wb_context, by = c('GID_0'='iso'))%>%
  left_join(oecd_df, by = c('GID_0'='iso'))%>%
  mutate(region_wb = region)%>%
  mutate(region = coalesce(oecd, region_wb))%>%
  mutate(GHG_e_capc_og = GHG_e_capc)%>%
  mutate(GHG_e_capc = (GHG_e_resp + GHG_e_capc_og)/2)%>%
  mutate(GHG_e_capc_pc = GHG_e_capc*(10^6)/population)%>%
  group_by(region) %>%
  mutate(pop_size = mean(population, na.rm = TRUE))

full_resp_cap_region_df_med <- full_capacity_region_df_med %>%
  select(GID_1, GHG_e, year)%>% rename(GHG_e_capc = GHG_e) %>%
  left_join(POP_1970_2100, by = c('GID_1', 'year'='population_year'))%>%
  left_join(wb_context, by = c('GID_0'='iso'))%>%
  left_join(oecd_df, by = c('GID_0'='iso'))%>%
  mutate(region_wb = region)%>%
  mutate(region = coalesce(oecd, region_wb))%>%
  mutate(GHG_e_capc_pc = GHG_e_capc*(10^6)/population)

full_resp_cap_city_df_med <- read_parquet(paste0(out_dir, 'UESI_fairshare_capacity_city_emissions_1970_2100_Med.parquet')) %>%
  rename(GHG_e_capc = GHG_e)%>%
  mutate(GID_0 = str_sub(uesi_id, 1, 3))%>%
  left_join(wb_context, by = c('GID_0'='iso'))%>%
  left_join(oecd_df, by = c('GID_0'='iso'))%>%
  mutate(region_wb = region)%>%
  mutate(region = coalesce(oecd, region_wb))%>%
  left_join(read_parquet(paste0(out_dir, 'UESI_POP_1970_2100.parquet')), by = c('uesi_id', 'year'='population_year'))%>%
  mutate(GHG_e_capc_pc = GHG_e_capc*(10^6)/population)%>%
  group_by(region) %>%
  mutate(pop_size = mean(population, na.rm = TRUE))
# <<<

pilots_df <- rbind(full_resp_cap_city_df%>% filter(uesi_id %in% pilot_cities)%>% rename(id_code = uesi_id) %>% mutate(scenario = "1.5°C"),
                   full_resp_cap_region_df %>% filter(GID_1 %in% pilot_regions)%>% rename(id_code = GID_1)%>% mutate(scenario = "1.5°C"),
                   full_resp_cap_df_iso %>% filter(GID_0 %in% pilot_iso)%>% rename(id_code = GID_0)%>% mutate(scenario = "1.5°C"),
                   full_resp_cap_city_df_2deg%>% filter(uesi_id %in% pilot_cities)%>% rename(id_code = uesi_id)%>% mutate(scenario = "2.0°C"),
                   full_resp_cap_region_df_2deg %>% filter(GID_1 %in% pilot_regions)%>% rename(id_code = GID_1)%>% mutate(scenario = "2.0°C"),
                   full_resp_cap_df_iso_2deg %>% filter(GID_0 %in% pilot_iso)%>% rename(id_code = GID_0)%>% mutate(scenario = "2.0°C"),
                   # >>> NEW (Medium)
                   full_resp_cap_city_df_med%>% filter(uesi_id %in% pilot_cities)%>% rename(id_code = uesi_id)%>% mutate(scenario = "Medium"),
                   full_resp_cap_region_df_med %>% filter(GID_1 %in% pilot_regions)%>% rename(id_code = GID_1)%>% mutate(scenario = "Medium"),
                   full_resp_cap_df_iso_med %>% filter(GID_0 %in% pilot_iso)%>% rename(id_code = GID_0)%>% mutate(scenario = "Medium")
                   # <<<
)%>%
  ungroup()%>%
  select(id_code, year, GHG_e_capc, scenario, country)%>%
  rename(GHG = GHG_e_capc)%>%
  mutate(name = case_when(id_code == "USA_R111968" ~ "San Francisco",
                          id_code == "USA.5_1" ~ "California",
                          id_code == "USA" ~ "United States",
                          id_code == "IND_R9381363" ~ "Kolkata",
                          id_code == "FRA_R7444" ~ "Paris",
                          id_code == "IND.36_1" ~ "West Bengal",
                          id_code == "FRA.8_1" ~ "Île-de-France",
                          id_code == "FRA" ~ "France",
                          id_code == "IND" ~"India",
  ))

targets_df <- rbind(gca_targets_city_df%>% filter(uesi_id %in% pilot_cities)%>% rename(id_code = uesi_id) %>% select(id_code, year, GHG_self) %>% mutate(scenario = "Target") ,
                    gca_targets_region_df_int %>% filter(GDAM_id %in% pilot_regions)%>% rename(id_code = GDAM_id)%>% select(id_code, year, GHG_self) %>% mutate(scenario = "Target"),
                    gca_targets_country_df %>% filter(iso %in% pilot_iso)%>% mutate(id_code = iso)%>% select(id_code, year, GHG_self) %>% mutate(scenario = "Target")
)%>%
  left_join(pilots_df %>% select(id_code, country)%>% distinct(), by = 'id_code')%>%
  rename(GHG = GHG_self)%>%
  mutate(name = case_when(id_code == "USA_R111968" ~ "San Francisco",
                          id_code == "USA.5_1" ~ "California",
                          id_code == "USA" ~ "United States",
                          id_code == "IND_R9381363" ~ "Kolkata",
                          id_code == "FRA_R7444" ~ "Paris",
                          id_code == "IND.36_1" ~ "West Bengal",
                          id_code == "FRA.8_1" ~ "Île-de-France",
                          id_code == "FRA" ~ "France",
                          id_code == "IND" ~"India"
  ))

pilot_target_df<- rbind(pilots_df, targets_df)%>%
  mutate(name = factor(name, levels = c(
    "India", "West Bengal", "Kolkata",
    "France", "Île-de-France", "Paris",
    "United States", "California", "San Francisco"
  )))


Cairo(paste0(plot_dir, 'pilot_studies_cities.png'), type = "png", res=250, width = 4000, height = 3000)

ggplot() +
  geom_line(data = pilot_target_df %>% filter(year > 2022) %>% filter(scenario == '1.5°C') %>% mutate(scenario = 'Very Low'),
            aes(x = year, y = GHG, color = scenario), size = 0.5) +
  geom_line(data = pilot_target_df %>% filter(year <= 2022)%>% filter(scenario != 'Target'),
            aes(x = year, y = GHG, color = "Historical"), size = 0.5) +
  geom_line(data = pilot_target_df %>% filter(scenario == 'Target'),
            aes(x = year, y = GHG, color = "Pathway to emissions targets"), size = 0.5) +
  ylab("Emissions (MtCO2e)") + xlab("Year") +
  labs(title = "Emissions Timeseries", color = "Emissions") +
  scale_color_manual(values = c(
    "Very Low" = "#dd4027",
    "Historical" = "#111314",
    "Pathway to emissions targets" = "#417777"
  )) +
  scale_x_continuous(
    breaks = seq(1970, 2100, by = 10),
    labels = function(x) ifelse(x %in% c(1970, 1990, 2010, 2022, 2030, 2050, 2070, 2100), x, ""),
    limits = c(1970, 2100)
  ) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", size = 0.5)+
  facet_wrap(~name, nrow = 3, ncol = 3, scales = "free_y") +
  guides(color = guide_legend(nrow = 1)) +
  theme_UESI()+
  theme(
    legend.position = "bottom",
    legend.text = element_text(size=45),
    legend.title = element_text(size=60),
    axis.text.x = element_text(size = 30),
    axis.title.x = element_text(size = 50),
    axis.ticks.x = element_blank(),
    axis.text.y = element_text(size = 30),
    axis.title.y = element_text(size = 50),
    axis.ticks.y = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    strip.background = element_blank(),
    strip.text.x = element_text(size = 50, face = "bold"),
    plot.title = element_text(size=80),
    text = element_text(family = "noto-sans")
  )
dev.off()
#### Country gap map - Average approach, Low and Medium scenarios ####
for (scen in c("Low", "Med")) {
  
  gap_resp_scen <- read_parquet(paste0(out_dir, 'ISO_fairshare_resp_gap_2022_2030_', scen, '.parquet'))
  gap_capc_scen <- read_parquet(paste0(out_dir, 'ISO_fairshare_capacity_country_gap_2022_2030_', scen, '.parquet'))
  
  Byear_avg_sp_country_2030_scen <- gadm_country %>% left_join(
    gap_resp_scen %>%
      filter(year %in% c(2022, 2030)) %>% select(GID_0, year, E_gvt_full)%>%
      left_join(gap_capc_scen %>%
                  filter(year %in% c(2022, 2030)) %>% rename(E_gvt_full = E_country_full) %>%select(GID_0, year, E_gvt_full),
                by = c('GID_0', 'year'), suffix = c("_resp", "_capc"))%>%
      group_by(GID_0)%>%
      mutate(E_gvt_avg = (E_gvt_full_resp + E_gvt_full_capc)/2)%>%
      arrange(GID_0,year)%>%
      mutate(gap_E_gvt = E_gvt_avg - lag(E_gvt_avg))%>%
      mutate(gap_E_gvt_prop = gap_E_gvt*100 / lag(E_gvt_avg))%>%
      filter(is.finite(gap_E_gvt_prop))%>%
      mutate(gap_E_gvt_prop_og = gap_E_gvt_prop)%>%
      mutate(gap_E_gvt_prop = case_when(gap_E_gvt_prop > 3*100  ~ 3*100 ,
                                        gap_E_gvt_prop < -3*100  ~ -3*100 ,
                                        TRUE ~ gap_E_gvt_prop)), by = "GID_0")
  
  plot_gap_map_linear_trunc(df = Byear_avg_sp_country_2030_scen, variable = "gap_E_gvt_prop", scale = 1, min_val = -300, max_val = 300,
                            Title = 'Average (Responsability and Capacity) approach',
                            output_file = paste0(plot_dir, 'Map_fairshare_avg_Bg_gap_2030_prop_country_', scen, '.png'),
                            legend_name = "2030 Allocation as percent change to 2022 levels")
}
