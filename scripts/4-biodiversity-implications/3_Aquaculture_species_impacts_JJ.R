library(data.table)
library(janitor)
library(tidyverse)
library(raster)
library(RColorBrewer)
library(furrr)
library(rnaturalearth)

#### 0. Downloads ####
## vulnerability
spp_vuln <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/spp_vuln.csv") %>%
  left_join(read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/spp_vuln_tx_code.csv"),by="vuln_tx_id") %>%
  left_join(read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/spp_vuln_str_code.csv"),by="vuln_str_id")
  
## species distribution layers 


## aquaculture
tonnage_per_farms <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/Aquaculture_Clawson_22/tonnage_per_farm_category.csv") 

nutrient_per_farms <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/mariculture_nutrients.csv",
                               skip=1) 

farm_locations <- 
  readRDS("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/all_farms_1_16Dec25.rds")  %>%
  # add continent info
  mutate(continent = countrycode(sourcevar = iso3c, origin = "iso3c", destination = "continent"))
