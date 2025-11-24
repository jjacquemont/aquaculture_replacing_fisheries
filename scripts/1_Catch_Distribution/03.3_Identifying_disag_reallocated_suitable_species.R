library(tidyverse)
library(janitor)
library(here)
library(data.table)
library(dtplyr)
library(RColorBrewer)
library(terra)
library(readxl)
library(here)

#### 0. Data download ####
# catch data per pixel coordinates, country code, gear type, and taxa.
catch <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/fishing_w_reallocated_Gage_GFW_0.5_Nov10_25.csv")
w_cells <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv")  %>% janitor::clean_names() 
w_country <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_country.csv") %>% janitor::clean_names() 
w_gears <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_gear.csv") |> dplyr::select(Gear, FleetGearName, VBDesc) |> distinct() %>% janitor::clean_names() 
w_taxa <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_taxa.csv") %>% janitor::clean_names() 

## join the catch and reference data
catch_density <- catch %>% 
  left_join(w_cells, by = "cell") %>%
  #left_join(w_country, by = c("c_number" = "c_number")) |>
  #left_join(w_gears, by = c("gear")) |>
  #left_join(w_taxa, by = "taxonkey")|>
  as.data.table()


#checks - Industrial and non industrial reported over 3 years
catch_density |> pull(reported_ind) |> sum(na.rm=TRUE) # 211 million tons
catch_density |> pull(reported_nind) |> sum(na.rm=TRUE) # 14 million tons


catch_density <- catch_density %>%
  dplyr::select(species_name, loiczid, c_number, f_gear_code,reported_ind, ocean_areasqkm) %>%
  mutate(catch_per_km = reported_ind/(ocean_areasqkm*3), # per km2 and per year
         catch_per_km_log=log(reported_ind/(ocean_areasqkm*3)))

#check integrity of data is maintained
sum(catch_density$reported_ind) # 211 million tons, OK
