library(data.table)
library(janitor)
library(tidyverse)
library(raster)
library(RColorBrewer)
library(furrr)
library(rnaturalearth)

#### 0. Downloads ####
## catch data
'file with values of dropped catch per species and gear type produced in "2-fishery-reduction" '
w_gear <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_gear.csv") %>% 
  janitor::clean_names() %>%
  dplyr::select(f_gear_code,fleet_gear_name) %>%
  distinct()

species_gear_drop <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_gear_catch_drop_1.csv") %>%
  left_join(w_gear)

w_catch_df <- fread(file.path("shares/aquaculture/input/Watson/v5.0/Catch2015_2019.csv")) %>%
  janitor::clean_names() %>%
  filter(i_year == 2017) %>%

  left_join(w_gear_df %>%
              dplyr::select(gear, fleet_gear_name, vb_desc) %>%
              distinct(), by='gear') 
  
  
#cell_id_w <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv") %>%
 # janitor::clean_names()

#w_country <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_country.csv") %>% 
 # janitor::clean_names() 


#coord_reallocation <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/fishing_w_reallocated_Gage_GFW_0.5_Nov10_25.csv") %>%
 # distinct(lon_centre.x,lat_centre,new_lat,new_lon,cell)

## emission data
'emission data was downloaded from the Seafood Carbon Emission Tool.
Ref: Parker, R.W.R., Blanchard, J.L., Gardner, C., Green, B.S., Hartmann, K., Tyedmers, P.H., and Watson, R.A. (2018). 
Fuel use and greenhouse gas emissions of world fisheries. Nature Climate Change 8, 333.'

ghg_species <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/fisheries_emissions.csv") %>%
  janitor::clean_names() %>%
  filter(farmed_wild=="Wild") %>%
  dplyr::select(-farmed_wild) %>%
  mutate(scientific_name=tolower(scientific_name))


#### 1. Joining emission values with catch dataset ####e
#### 1.1. Calculating emission intensities ####
## 1.1.1. Calculate GHG midpoint
ghg_species_gear <- ghg_species %>%
  mutate(ghg_midpoint=(ghg_low + ghg_high)/2)

ghg_genera_gear <- ghg_species_gear %>%
  mutate(genus = word(scientific_name, 1)) %>%
  group_by(genus,gear) %>%
  summarize(ghg_midpoint=mean(ghg_midpoint))

ghg_avg_species <- ghg_species_gear %>%
  group_by(scientific_name) %>%
  summarize(ghg_midpoint=mean(ghg_midpoint))

ghg_avg_genera <- ghg_genera_gear %>%
  group_by(genus) %>%
  summarize(ghg_midpoint=mean(ghg_midpoint))

ghg_avg_gear<- ghg_species_gear %>%
  group_by(gear) %>%
  summarize(ghg_midpoint=mean(ghg_midpoint))

#### 1.2. Catch data preparation
#### 1.2.1. Checking that no forage fish are included  ####
## Forage fish datasets 
'Forage fish are identified from the ISSCAAP classification and from 
Froehlich, H.E., Jacobsen, N.S., Essington, T.E., Clavelle, T., and Halpern, B.S. (2018).
Avoiding the ecological limits of forage fish for fed aquaculture. Nature Sustainability 1, 298.'

forage_spp1 <- read_csv("/home/shares/aquaculture/ARF/data/CL_FI_SPECIES_GROUPS.csv") %>%
  filter(ISSCAAP_Group == "Herrings, sardines, anchovies") %>% 
  mutate(Scientific_Name = tolower(Scientific_Name),
         Family_Group = tolower(Family_Group),
         Name_en = tolower(Name_en),
         Order_Group = tolower(Order_Group))

forage_spp2 <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/fisheries/Catch_Spp_Grps.csv")%>%
  filter(Forage_fish == "yes")

forage_spp <- unique(c(forage_spp1$Scientific_Name, 
                       forage_spp1$Family_Group,
                       forage_spp1$Name_en, 
                       forage_spp1$Order_Group,
                       forage_spp2$TaxonName))

sum(species_gear_drop$species_name %in% forage_spp) #0 : great. 

#### 1.2.2. Matching gear types between Watson and Seafood Emissions datasets ####
unique(ghg_species$Gear)
'[1] "Purse seine"    "Midwater trawl" "Longlines"      "Troll lines"    "Pole and line" 
[6] "Gillnets"       "Bottom trawl"   "Traps"          "Dredge"  '

unique(species_gear_drop$fleet_gear_name)
'"Trawl"   "Lines Non-tuna"  "Trawl midwater"  "Other"   "Trap"  "Dredge"              
"Seine"  "Gillnet"    "Purse seine Non-tuna" "Longline Non-tuna" 
"Pole and Line Tuna"   "LonglineTuna"    "Purse seine Tuna"  '

gear_match <- tibble(gear_watson=unique(species_gear_drop$fleet_gear_name)) %>%
  mutate(gear_ghg=case_when(
    gear_watson=="Trawl"~"Bottom trawl",
    gear_watson=="Trawl midwater"~"Midwater trawl",
    gear_watson=="Other"~"Other" ,
    gear_watson=="Trap"~ "Traps",
    gear_watson=="Dredge"~ "Dredge",
    gear_watson %in% c("Seine", "Purse seine Non-tuna", "Purse seine Tuna")~ "Purse seine",
    gear_watson=="Gillnet"~ "Gillnets",
    gear_watson %in% c("Longline Non-tuna","LonglineTuna") ~ "Longlines",
    gear_watson %in% c("Pole and Line Tuna","Lines Non-tuna") ~ "Pole and line",
  ))


#### 1.2.3. Attributing caught species to species listed in Seafood Emissions ####

## First check to see that all emissions intensity species are in the watson data
# first remove forage fish

setdiff(ghg_species$scientific_name,species_gear_drop$species_name)

## matches of species and gear type 
fisheries_ghg1 <- species_gear_drop %>%
  left_join(gear_match, by=c("fleet_gear_name"="gear_watson")) %>%
  left_join(ghg_species_gear %>% dplyr::select(scientific_name, gear, ghg_midpoint),
            by=c("species_name"="scientific_name", "gear_ghg"="gear")) %>%
  mutate(match_level="species_gear")
'matches 49 lines'

## matches of species
fisheries_ghg2 <- fisheries_ghg1 %>%
  # only assign lines that have not yet been matched 
  filter(is.na(ghg_midpoint)) %>%
  dplyr::select(-ghg_midpoint,-match_level) %>%
  left_join(ghg_avg_species %>% dplyr::select(scientific_name, ghg_midpoint),
            by=c("species_name"="scientific_name")) %>%
  mutate(match_level="species")
  
## matches of genus and gear type
fisheries_ghg3 <- fisheries_ghg2 %>%
  # only assign lines that have not yet been matched 
  filter(is.na(ghg_midpoint)) %>%
  dplyr::select(-ghg_midpoint,-match_level) %>%
  mutate(genus = word(species_name, 1)) %>%
  left_join(ghg_genera_gear, by=c("genus", "gear_ghg"="gear")) %>%
  dplyr::select(-genus) %>%
  mutate(match_level="genus_gear")

## matches of genus
fisheries_ghg4 <- fisheries_ghg3 %>%
  # only assign lines that have not yet been matched 
  filter(is.na(ghg_midpoint)) %>%
  dplyr::select(-ghg_midpoint,-match_level) %>%
  mutate(genus = word(species_name, 1)) %>%
  left_join(ghg_avg_genera, by=c("genus")) %>%
  dplyr::select(-genus) %>%
  mutate(match_level="genus")

## matching by gear type
fisheries_ghg5 <- fisheries_ghg4 %>%
  # only assign lines that have not yet been matched 
  filter(is.na(ghg_midpoint)) %>%
  dplyr::select(-ghg_midpoint,-match_level) %>%
  left_join(ghg_avg_gear, by=c("gear_ghg"="gear")) %>%
  mutate(ghg_midpoint=case_when(gear_ghg=="Other" ~ 0,
                                TRUE ~ ghg_midpoint)) %>%
  mutate(match_level="gear")


## joining all tables 
fisheries_ghg <- rbind(fisheries_ghg1,fisheries_ghg2,fisheries_ghg3,fisheries_ghg4,
                       fisheries_ghg5) %>%
  # only keep lines of each table that were filled 
  filter(!is.na(ghg_midpoint))



