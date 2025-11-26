library(tidyverse)
library(janitor)
library(vroom)
library(ggpubr)
library(here)
library(purrr)
library(rredlist)
library(taxize)
library(slackr)

source('/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/disaggregation_Casey/common_fxns.R')
source('/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/disaggregation_Casey/stressor_fxns.R')

CL_FI_sp_2025 <- read_csv(file.path("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/Aquaculture_2025/CL_FI_SPECIES_GROUPS.csv"),show_col_types = FALSE) %>%
  dplyr::select("3A_Code","Taxonomic_Code","Identifier","Name_En", "Scientific_Name","Major_Group","Yearbook_Group_En","ISSCAAP_Group_En","CPC_Class_En") %>%
  janitor::clean_names() %>%
  mutate(scientific_name=tolower(scientific_name))

lost_catch <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_catch_drop_1") %>%
  left_join(CL_FI_sp_2025 %>% dplyr::select(scientific_name,isscaap_group_en), by=c("species_name"="scientific_name")) %>%
  rename(ISSCAAP=isscaap_group_en)


#### 1. Assigning species to main aquaculture categories ####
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
  tibble(ISSCAAP = sort(lost_catch %>% .$ISSCAAP %>% unique())) %>% 
  mutate(mapping_cat = case_when(ISSCAAP %in% marine_fishes ~ "Marine fishes",
                                 ISSCAAP %in% salmons ~ "Salmonids",
                                 ISSCAAP %in% shrimps ~ "Shrimps",
                                 ISSCAAP %in% tunas ~ "Tunas",
                                 ISSCAAP %in% bivalves ~ "Bivalves",
                                 ISSCAAP %in% crustaceans ~ "Crustaceans"))

## 1.2. Assigning the rest of disaggregated species based on Worms' classification
worms_long <- assemble_worms(aspect = 'long') %>%
  filter(rank=="phylum")

lost_catch_w_aquaculture_cat <- lost_catch %>% 
  left_join(worms_long, by=c("species_name"="spp")) %>%
  left_join(isscaap_to_map_cats, by="ISSCAAP") %>%
  mutate(mapping_cat=case_when(is.na(mapping_cat) & name %in% c("arthropoda","echinodermata") ~ "Crustaceans",
                               is.na(mapping_cat) & name %in% c("mollusca") ~ 'Bivalves',
                               is.na(mapping_cat) & name %in% c("chordata") ~ "Marine fishes")) 
