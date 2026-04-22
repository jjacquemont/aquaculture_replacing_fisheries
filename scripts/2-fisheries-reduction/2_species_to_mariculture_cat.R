'This script takes takes the outputs from "Dropping_cell_JJ.R", in
which a file with the tonnage of dropped catch per species and per country
is computed. It matches each species to a mariculture category, and returns 
a file with tonnage drop per country and mariculture category'


library(tidyverse)
library(janitor)
library(vroom)
library(here)
library(purrr)
library(oharac)

source('/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/disaggregation_Casey/common_fxns.R')
source('/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/disaggregation_Casey/stressor_fxns.R')

#### 0. Data download ####
sp_info <- read_csv(file.path("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/aquaculture/FAO_2025/CL_FI_SPECIES_GROUPS.csv"),show_col_types = FALSE) %>%
  dplyr::select("3A_Code","Taxonomic_Code","Identifier","Name_En", "Scientific_Name","Major_Group","Yearbook_Group_En","ISSCAAP_Group_En","CPC_Class_En") %>%
  janitor::clean_names() %>%
  mutate(scientific_name=tolower(scientific_name))

# file produced from "Dropping_cell_JJ.R"
catch_drop <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_catch_drop_1_30March26.csv") %>%
  left_join(sp_info %>% dplyr::select(scientific_name,isscaap_group_en), by=c("species_name"="scientific_name")) %>%
  rename(ISSCAAP=isscaap_group_en)

w_country <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_country.csv") %>% 
  janitor::clean_names() 

# species taxonomy
worms_long <- assemble_worms(aspect = 'long') %>%
  filter(rank=="phylum")

#### 1. Total aquaculture expansion per country and farming category ####
## 1.1. Assigning ISSCAAP group to species
assign_string <- function(string_x, vector_y, vector_z){
  identified <- which(grepl(string_x, vector_y))
  selected <- vector_z[identified]
  if_else(length(selected)>0, true=return(selected), false = NA_real_, missing=NA_real_)
  
}

# mapping categories and the ISSCAAP groups assigned to them
marine_fishes <- c("Cods, hakes, haddocks", "Flounders, halibuts, soles", "Miscellaneous coastal fishes",
                   "Miscellaneous demersal fishes","Miscellaneous diadromous fishes", 
                   "Miscellaneous pelagic fishes", "Shads", "Sharks, rays, chimaeras", 
                   "River eels", "Miscellaneous", "Miscellaneous freshwater fishes",  
                   "Squids, cuttlefishes, octopuses","Herrings, sardines, anchovies")
salmons <- "Salmons, trouts, smelts"  
shrimps <- c("Shrimps, prawns")
tunas <- "Tunas, bonitos, billfishes" 
bivalves <- c("Abalones, winkles, conchs" , "Clams, cockles, arkshells",  "Mussels",
              "Scallops, pectens", "Oysters", "Miscellaneous marine molluscs",
              "Pearls, mother-of-pearl, shells")
crustaceans <- c("Crabs, sea-spiders" , "Freshwater crustaceans",  "King crabs, squat-lobsters", 
                 "Krill, planktonic crustaceans", "Lobsters, spiny-rock lobsters", 
                 "Miscellaneous marine crustaceans", "Sea-squirts and other tunicates", 
                 "Sea-urchins and other echinoderms","Horseshoe crabs and other arachnoids") #note sea squirts, urchins & echinoderms also added to crustaceans


isscaap_to_map_cats <- 
  tibble(ISSCAAP = sort(catch_drop %>% .$ISSCAAP %>% unique())) %>% 
  mutate(mapping_cat = case_when(ISSCAAP %in% marine_fishes ~ "Marine fishes",
                                 ISSCAAP %in% salmons ~ "Salmonids",
                                 ISSCAAP %in% shrimps ~ "Shrimps",
                                 ISSCAAP %in% tunas ~ "Tunas",
                                 ISSCAAP %in% bivalves ~ "Bivalves",
                                 ISSCAAP %in% crustaceans ~ "Crustaceans"))

## save a file with a correspondence between all fished species dropped 
  # and mariculture categories
species_to_cat <- read_csv(paste("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_catch_drop_1_30March26.csv",sep="")) %>%
  left_join(sp_info %>% dplyr::select(scientific_name,isscaap_group_en), by=c("species_name"="scientific_name")) %>%
  rename(ISSCAAP=isscaap_group_en) %>% 
  left_join(worms_long, by=c("species_name"="spp")) %>%
  left_join(isscaap_to_map_cats, by="ISSCAAP") %>%
  mutate(mapping_cat=case_when(is.na(mapping_cat) & name %in% c("arthropoda","echinodermata") ~ "Crustaceans",
                               is.na(mapping_cat) & name %in% c("mollusca") ~ 'Bivalves',
                               is.na(mapping_cat) & name %in% c("chordata") ~ "Marine fishes",
                               TRUE ~ mapping_cat)) %>%
  distinct(species_name,mapping_cat)

#write_csv(species_to_cat,
 #"/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/fished_sp_to_mariculture_cat_30March26.csv")


#### 2. Running for 100% replacement level ####
catch_drop_1 <- read_csv(paste("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_catch_drop_1_30March26.csv",sep="")) %>%
    left_join(sp_info %>% dplyr::select(scientific_name,isscaap_group_en), by=c("species_name"="scientific_name")) %>%
    rename(ISSCAAP=isscaap_group_en) %>% 
    left_join(worms_long, by=c("species_name"="spp")) %>%
    left_join(isscaap_to_map_cats, by="ISSCAAP") %>%
    mutate(mapping_cat=case_when(is.na(mapping_cat) & name %in% c("arthropoda","echinodermata") ~ "Crustaceans",
                                 is.na(mapping_cat) & name %in% c("mollusca") ~ 'Bivalves',
                                 is.na(mapping_cat) & name %in% c("chordata") ~ "Marine fishes",
                                 TRUE ~ mapping_cat)) %>% 
    group_by(fao_name, mapping_cat) %>% 
    summarise(catch_drop = sum(catch_drop)) %>%
    group_by(fao_name) %>%
    mutate(country_drop_totals = sum(catch_drop)) %>%
    ungroup()

sum(catch_drop_1$catch_drop) #9,550,026

#write_csv(catch_drop_1,
        #"/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/farm_categories_1_30March26.csv")









