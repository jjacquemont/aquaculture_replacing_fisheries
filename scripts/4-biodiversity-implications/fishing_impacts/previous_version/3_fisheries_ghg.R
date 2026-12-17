# LEGACY stacked-plot workflow, kept so the previous total-pressure figures can be reproduced.
# The R1 per-tonne scripts are the parent files in fishing_impacts/. Do not write this output into pressure_per_tonne_R1.csv.

library(data.table)
library(janitor)
library(tidyverse)
library(raster)
library(RColorBrewer)
library(furrr)
library(rnaturalearth)

#### 0. Downloads ####
## catch data
w_gear <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_gear.csv") %>% 
  janitor::clean_names() %>%
  dplyr::select(f_gear_code,fleet_gear_name) %>%
  distinct()

'file with values of dropped catch per species and gear type produced in "2-fishery-reduction" '
species_gear_drop <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_gear_catch_drop_1_30March26.csv") %>%
  left_join(w_gear)

# correspondence between fished species and mariculture categories
species_to_cat <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/fished_sp_to_mariculture_cat_30March26.csv")
          
## emission data
'emission data was downloaded from the Seafood Carbon Emission Tool.
Ref: Parker, R.W.R., Blanchard, J.L., Gardner, C., Green, B.S., Hartmann, K., Tyedmers, P.H., and Watson, R.A. (2018). 
Fuel use and greenhouse gas emissions of world fisheries. Nature Climate Change 8, 333.'

ghg_species <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/fisheries_emissions.csv") %>%
  janitor::clean_names() %>%
  filter(farmed_wild=="Wild") %>%
  dplyr::select(-farmed_wild) %>%
  mutate(scientific_name=tolower(scientific_name))%>%
  mutate(ghg_midpoint=(ghg_low + ghg_high)/2) %>%
  mutate(genus = word(scientific_name, 1))


#### 1. Joining emission values with catch dataset ####e
#### 1.1. Calculating emission intensities ####
## 1.1.1. Calculate GHG midpoint

## average by genus and gear
ghg_genera_gear <- ghg_species %>%
  group_by(genus,gear) %>%
  summarize(ghg_midpoint=mean(ghg_midpoint),
            ghg_low=mean(ghg_low),
            ghg_high=mean(ghg_high),
            n=n())

## average by species, across gear
ghg_avg_species <- ghg_species %>%
  group_by(scientific_name) %>%
  summarize(ghg_midpoint=mean(ghg_midpoint),
            ghg_low=mean(ghg_low),
            ghg_high=mean(ghg_high),
            n=n())

## average by genera, across gear
ghg_avg_genera <- ghg_species %>%
  group_by(genus) %>%
  summarize(ghg_midpoint=mean(ghg_midpoint),
            ghg_low=mean(ghg_low),
            ghg_high=mean(ghg_high),
            n=n())

ghg_avg_gear<- ghg_species %>%
  group_by(gear) %>%
  summarize(ghg_midpoint=mean(ghg_midpoint),
            ghg_low=mean(ghg_low),
            ghg_high=mean(ghg_high),
            n=n())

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
unique(ghg_species$gear)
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
  left_join(ghg_species %>% dplyr::select(scientific_name, gear, ghg_midpoint,ghg_low,ghg_high),
            by=c("species_name"="scientific_name", "gear_ghg"="gear")) %>%
  mutate(match_level="species_gear",n=1)
'matches 49 lines'

## matches of species
fisheries_ghg2 <- fisheries_ghg1 %>%
  # only assign lines that have not yet been matched 
  filter(is.na(ghg_midpoint)) %>%
  dplyr::select(-ghg_midpoint,-ghg_low,-ghg_high,-match_level,-n) %>%
  left_join(ghg_avg_species %>% dplyr::select(scientific_name, ghg_midpoint,ghg_low,ghg_high,n),
            by=c("species_name"="scientific_name")) %>%
  mutate(match_level="species")
  
## matches of genus and gear type
fisheries_ghg3 <- fisheries_ghg2 %>%
  # only assign lines that have not yet been matched 
  filter(is.na(ghg_midpoint)) %>%
  dplyr::select(-ghg_midpoint,-ghg_low,-ghg_high,-match_level,-n) %>%
  mutate(genus = word(species_name, 1)) %>%
  left_join(ghg_genera_gear, by=c("genus", "gear_ghg"="gear")) %>%
  dplyr::select(-genus) %>%
  mutate(match_level="genus_gear")

## matches of genus
fisheries_ghg4 <- fisheries_ghg3 %>%
  # only assign lines that have not yet been matched 
  filter(is.na(ghg_midpoint)) %>%
  dplyr::select(-ghg_midpoint,-ghg_low,-ghg_high,-match_level,-n) %>%
  mutate(genus = word(species_name, 1)) %>%
  left_join(ghg_avg_genera, by=c("genus")) %>%
  dplyr::select(-genus) %>%
  mutate(match_level="genus")

## matching by gear type
fisheries_ghg5 <- fisheries_ghg4 %>%
  # only assign lines that have not yet been matched 
  filter(is.na(ghg_midpoint)) %>%
  dplyr::select(-ghg_midpoint,-ghg_low,-ghg_high,-match_level,-n) %>%
  left_join(ghg_avg_gear, by=c("gear_ghg"="gear")) %>%
  
  # fill in "other" gear type category: average emission for global fisheries, Parker et al., 2018
  mutate(ghg_midpoint=case_when(gear_ghg=="Other" ~ 2.2, # avg global fisheries
                                TRUE ~ ghg_midpoint),
         ghg_low=case_when(gear_ghg=="Other" ~ 1, # lowest regional avg (Latin Am.)
                                TRUE ~ ghg_midpoint),
         ghg_high=case_when(gear_ghg=="Other" ~ 3.7, # highest regional avg (China)
                                TRUE ~ ghg_midpoint)) %>%
  mutate(match_level="gear")


## joining all tables 
fisheries_ghg <- rbind(fisheries_ghg1,fisheries_ghg2,fisheries_ghg3,fisheries_ghg4,
                       fisheries_ghg5) %>%
  # only keep lines of each table that were filled 
  filter(!is.na(ghg_midpoint)) %>%
  
  # calculate emissions for the volume of catch per gear type and species 
  mutate(tot_ghg_midpoint=catch_drop*1000*ghg_midpoint, # catch in tons, ghg in kgCO2/kg fish, tot_ghg in kg CO2
         tot_ghg_low=catch_drop*1000*ghg_low,
         tot_ghg_high=catch_drop*1000*ghg_high)
  

# sum(fisheries_ghg$catch_drop) # 9,550,026 YAY

#### 2. Summarizing by fishing type ####
#---------- 2.1. Data prep -----------
levels_fishery <- c("pel_lb","pel_hb","dem_nd_lb","dem_nd_hb","dem_dest")

fisheries_ghg_drop <- fisheries_ghg %>%
  
  # from gear codes to fishing categories
  mutate(fishery_cat=case_when(f_gear_code %in% c(2,10,12,14) ~ "pel_lb",
                               f_gear_code %in% c(3,8,13) ~ "pel_hb",
                               f_gear_code %in% c(6,5) ~ "dem_dest",
                               f_gear_code %in% c(4,9,11) ~ "dem_nd_hb",
                               f_gear_code == 1 ~ "dem_nd_lb")) %>%
  group_by(fishery_cat) %>%
  
  
  summarize(
            # values of total CO2 emitted from farmed catch
            # sum and convert from CO2 kg to mega tons CO2
            mid_ghg_Mt=sum(tot_ghg_midpoint,na.rm=T)/10^9, 
            low_ghg_Mt=sum(tot_ghg_low,na.rm=T)/10^9,
            high_ghg_Mt=sum(tot_ghg_high,na.rm=T)/10^9,
            
            # values of kg CO2 / kg fished by gear type
            mid_ghg_norm=mean(ghg_midpoint,na.rm=T),
            low_ghg_norm=mean(ghg_low,na.rm=T),
            high_ghg_norm=mean(ghg_high,na.rm=T),
            n=n_distinct(ghg_midpoint)) %>%
  mutate(fishery_cat=factor(fishery_cat, levels=levels_fishery),
         
         # calculate total error for stacked barplot
         low_ghg_Mt_barplot=sum(mid_ghg_Mt,na.rm=T)-sum(low_ghg_Mt,na.rm=T),
         high_ghg_Mt_barplot=sum(high_ghg_Mt,na.rm=T))


#---------- 2.2. Figure -----------
fishery_cat <- c("#deebf7","#9ecae1","#807dba","#08519c","#54278f")

ggplot(fisheries_ghg_drop , aes(x = 1, y = mid_ghg_Mt, fill = fishery_cat)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  geom_errorbar(aes(ymax = high_ghg_Mt_barplot, ymin=low_ghg_Mt_barplot),width=0.1)+
  coord_flip() +
  scale_fill_manual(values=fishery_cat)+
  theme_classic() +
  scale_y_reverse()+
  labs(x = "decrease in ghg (Mt CO2 eq)", y = "",fill = "")

ggplot(fisheries_ghg_drop , aes(x = fishery_cat, y = mid_ghg_norm, fill = fishery_cat)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.7) +
  geom_errorbar(aes(ymax = high_ghg_norm, ymin=low_ghg_norm),width=0.1)+
  geom_text(aes(label=n),hjust=-0.3, vjust=1.5,size=3)+
  coord_flip() +
  scale_fill_manual(values=fishery_cat)+
  theme_classic() +
  labs(y = "kg CO2eq / kg fished", x = "",fill = "")


#### 2. Summarizing by mariculture category ####
#---------- 2.1. Data prep -----------
levels_mariculture <- c("Tunas","Marine fishes","Salmonids",
                        "Bivalves", "Crustaceans","Shrimps")

## decrease in ghg due to fishing reduction
fish_cat_ghg_drop <- fisheries_ghg %>%
  
  # from species to mariculture categories
  left_join(species_to_cat,by="species_name") %>%
  group_by(mapping_cat) %>%
  
  # sum and convert from kg CO2 to mega tons CO2
  summarize(mid_ghg_Mt=sum(tot_ghg_midpoint,na.rm=T)/10^9,
            low_ghg_Mt=sum(tot_ghg_low,na.rm=T)/10^9,
            high_ghg_Mt=sum(tot_ghg_high,na.rm=T)/10^9,
            n=n_distinct(ghg_midpoint)) %>%
  
  mutate(mapping_cat=factor(mapping_cat, levels=levels_mariculture),
         # calculate total error for stacked barplot
         
         low_ghg_Mt_barplot=sum(mid_ghg_Mt,na.rm=T)-sum(low_ghg_Mt,na.rm=T),
         high_ghg_Mt_barplot=sum(high_ghg_Mt,na.rm=T))

## ghg to fish one ton of each category
fish_sp_ghg <- fisheries_ghg %>%
  
  # from species to mariculture categories
  left_join(species_to_cat,by="species_name") %>%
  group_by(mapping_cat) %>%
  
  # weighted mean CO2 eq for CO2 prod
  summarize(n=n_distinct(ghg_midpoint),
            ghg_midpoint=weighted.mean(ghg_midpoint, w = catch_drop, na.rm = TRUE),
            ghg_high=weighted.mean(ghg_high, w = catch_drop, na.rm = TRUE),
            ghg_low=weighted.mean(ghg_low, w = catch_drop, na.rm = TRUE)) %>%
  
  mutate(mapping_cat=factor(mapping_cat, levels=levels_mariculture),
         error_high=sum(ghg_high,na.rm=T),
         error_low=sum(ghg_low,na.rm=T))

#---------- 2.2. Figure -----------

## total GHG drop associated to fishery reductions
ggplot(fish_cat_ghg_drop , aes(x = mapping_cat, y = mid_ghg_Mt, fill = mapping_cat)) +
  geom_bar(stat="identity",color="black",linewidth=0.1,width=0.7) +
  geom_errorbar(aes(ymax = high_ghg_Mt, ymin=low_ghg_Mt),width=0.1)+
  coord_flip() +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_minimal() +
  geom_text(aes(label=n),hjust=-0.3, vjust=1.5,size=3)+
  labs(y = "decrease in ghg (Mt CO2 eq)", x = "",fill = "")

## stacked barplot version
ggplot(fish_cat_ghg_drop , aes(x = 1, y = mid_ghg_Mt, fill = mapping_cat)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  geom_errorbar(aes(ymax = high_ghg_Mt_barplot, ymin=low_ghg_Mt_barplot),width=0.1)+
  coord_flip() +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  scale_y_reverse() +
  labs(x = "decrease in ghg (Mt CO2 eq)", y = "",fill = "")

## kg CO2 eq / kg fished 
ggplot(fish_sp_ghg , aes(x = mapping_cat, y = ghg_midpoint, fill = mapping_cat)) +
  geom_bar(stat="identity",color="black",linewidth=0.1,width=0.7) +
  geom_errorbar(aes(ymax = ghg_high, ymin=ghg_low),width=0.1)+
  geom_text(aes(label=n),hjust=-0.3, vjust=1.5,size=3)+
  coord_flip() +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_minimal() +
  labs(y = "kg CO2 eq/ kg fished", x = "",fill = "")

fishery_per_tonne_ghg_stacked <- ggplot(fish_sp_ghg , aes(x = 1, y = ghg_midpoint, fill = mapping_cat)) +
  geom_bar(stat="identity",position="stack",color="black",linewidth=0.1,width=0.7) +
  coord_flip() +
  geom_errorbar(aes(ymax = error_high, ymin=error_low),width=0.1)+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  scale_y_reverse()+
  theme(axis.line.x = element_blank(),
        theme(text = element_text(family = "Arial"))) +
  labs(y = "kg CO2 eq/ kg fished", x = "",fill = "")

#ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/fishery_per_tonne_ghg_stacked.png", 
 #      plot = fishery_per_tonne_ghg_stacked,
  #     width = 5.5, height = 1, units = "in", dpi = 300)


# ----------- 3. Summary table --------------------

summary_pressures <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv") %>%
  filter(!(pressure=="ghg" & production=="fishing"))

summary_ghg <- fish_cat_ghg_drop %>%
  mutate(production="fishing", pressure="ghg") %>%
  dplyr::select(pressure,seafood=mapping_cat,production,mid=mid_ghg_Mt,upper=high_ghg_Mt,lower=low_ghg_Mt)

summary_pressures <- rbind(summary_pressures,summary_ghg)%>%
  distinct(pressure,seafood,production,mid,upper,lower)

#write_csv(summary_pressures,"/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv")
