'Script for calculating 
(1) yields (tonne/ha) for each mariculture category
(2) additional production and additional area by country and mariculture category
(3) making map with increase in mariculture area by country.

Takes in total tonnage of replaceable catch by country and mariculture category from
"Expanding aquaculture script". '

#### 0. load libraries and data ####
library(sf)
library(terra)
library(spatialEco)
library(tidyverse)
library(raster)
library(rmapshaper)
library(mapview)
library(rnaturalearth)
library(countrycode)


#### 0.1 current aquaculture production #### 
## (FAO, 2025)
CL_FI_sp_2025 <- read_csv(file.path("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/Aquaculture_2025/CL_FI_SPECIES_GROUPS.csv"),show_col_types = FALSE) %>%
  dplyr::select("3A_Code","Taxonomic_Code","Identifier","Name_En", "Scientific_Name","Major_Group","Yearbook_Group_En","ISSCAAP_Group_En","CPC_Class_En") %>%
  janitor::clean_names() %>%
  mutate(scientific_name=tolower(scientific_name))

aqua_prod <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/Aquaculture_2025/Aquaculture_Quantity.csv") %>%
  janitor::clean_names() %>%
  filter(period>2020) %>% # 3 most recent years of data
  group_by(species_alpha_3_code, country_un_code) %>%
  summarize(tons_aqua=sum(value)/3) %>% # tons / year
  #filter(tons_aqua>1) %>%
  left_join(read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/country_codes/ISO_nb_to_country.csv") %>%
              dplyr::select(ISO_code,country) %>%
              mutate(ISO_code=str_pad(as.character(ISO_code), width = 3, pad = "0")),
            by=c("country_un_code"="ISO_code"))

#### 0.2 Files to link species to mariculture categories ####
library(oharac)
source('/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/disaggregation_Casey/common_fxns.R')
source('/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/disaggregation_Casey/stressor_fxns.R')

worms_long <- assemble_worms(aspect = 'long') %>%
  filter(rank=="phylum")

#### 1. Yields by mariculture categories ####
#### 1.1. Yield summary table ####
## aquaculture yields from systematic review Fong et al., 2023
yields <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/Aquaculture_Yields/yield_Fong_2023.csv") %>%
  filter(Environment=="sw") # select only saltwater species

# shrimp
yield_shrimp <- yields %>%
  filter(fishprint_taxa=="shrimp") %>%
  summarize(mean=mean(mean_tonnes_ha_year),
            q25 = quantile(mean_tonnes_ha_year, 0.25, na.rm = TRUE),
            q75 = quantile(mean_tonnes_ha_year, 0.75, na.rm = TRUE),
            median=quantile(mean_tonnes_ha_year, 0.5, na.rm = TRUE),
            n=n()) %>%
  mutate(category="shrimps")

# salmon
yield_salmon <- yields %>%
  filter(fishprint_taxa=="salmon") %>%
  summarize(mean=mean(mean_tonnes_ha_year),
            q25 = quantile(mean_tonnes_ha_year, 0.25, na.rm = TRUE),
            q75 = quantile(mean_tonnes_ha_year, 0.75, na.rm = TRUE),
            median=quantile(mean_tonnes_ha_year, 0.5, na.rm = TRUE),
            n=n()) %>%
  mutate(category="salmonids")

# bivalve
yield_bivalve <- yields %>%
  filter(fishprint_taxa=="bivalves") %>%
  summarize(mean=120,
            q25 = 43,
            q75 = 186,
            median=120,
            n=n()) %>%
  mutate(category="bivalves")

# other fish
## too much variation, not keeping this
yield_fish <- yields %>%
  filter(taxa=="fish",fishprint_taxa!="salmon") %>%
  summarize(mean=mean(mean_tonnes_ha_year),
            q25 = quantile(mean_tonnes_ha_year, 0.25, na.rm = TRUE),
            q75 = quantile(mean_tonnes_ha_year, 0.75, na.rm = TRUE),
            median=quantile(mean_tonnes_ha_year, 0.5, na.rm = TRUE),
            n=n())

# summary table
yields_crustaceans <- yield_shrimp %>%
  mutate(category="other crustaceans")

yields_fishes <- yield_salmon %>%
  mutate(category="other marine fishes")

yields_tuna <- tibble(mean=54,q25 = 3,q75 = 60,median=13,n=5,category="tunas")

summary_yields <- yield_bivalve %>%
  rbind(yield_salmon,yield_shrimp,yields_crustaceans,yields_fishes,yields_tuna) 


#### 1.2. Figure ####
ggplot(summary_yields, aes(x=category,y=median))+
  geom_point()+
  geom_errorbar(aes(ymin = q25, ymax = q75),width=0.1)+
  theme_classic()+
  coord_flip()+
  labs(x="",y="yield (tonne/ha/year)")+
  scale_y_log10()

#### 2. Additional farming production (tonnes) ####
#### 2.1. Data prep ####
additional_farming_tonnage_country <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/farm_categories_1.csv") %>% 
  left_join(read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/country_codes/watson_country_to_code.csv") %>%
              dplyr::select(watson_name,GFW_country_code) %>%
              rename(iso_code=GFW_country_code),by=c("fao_name"="watson_name")) %>%
  mutate(species_group = case_when(mapping_cat=="Marine fishes" ~ "other marine fishes",
                                   mapping_cat=="Tunas" ~ "tunas",
                                   mapping_cat=="Crustaceans" ~ "other crustaceans",
                                   mapping_cat=="Bivalves" ~ "bivalves",
                                   mapping_cat=="Shrimps" ~ "shrimps",
                                   mapping_cat=="Salmonids"  ~ "salmonids"))%>%
  arrange(desc(catch_drop_totals)) %>%
  mutate(species_group=factor(species_group,levels=c("other crustaceans","bivalves","shrimps",
                                                     "other marine fishes","tunas","salmonids")),
         fao_name=factor(fao_name,levels=rev(unique(additional_farming_tonnage_country$fao_name))))%>%
  arrange(desc(catch_drop_totals))

additional_farming_tonnage_global <- additional_farming_tonnage_country
  group_by(species_group) %>%
  summarize(add_tonnage=sum(catch_drop)) %>%
  left_join(summary_yields, by=c("species_group"="category")) %>%
  mutate(across(3:6, ~ add_tonnage / .x, .names = "area_ha_{.col}")) 


#### 2.2. figure - tonnage ####
ggplot(additional_farming_tonnage_global,aes(x=1,y=add_tonnage,fill=species_group)) +
  geom_bar(position="stack",stat="identity",
           color="black",linewidth=0.3) +
  scale_fill_manual(values = c("salmonids"="#01665e","other marine fishes"="#c7eae5","tunas"="#80cdc1",
                               "other crustaceans"="#dfc27d", "bivalves"="#bf812d","shrimps"="#8c510a"))+
  theme_classic()+
  coord_flip() +
  labs(y="additional mariculture production (tonnes)")

## production by country
ggplot(additional_farming_tonnage_country[1:99,],aes(x=fao_name,y=catch_drop,fill=species_group)) +
  geom_bar(position="stack",stat="identity",
           color="black",linewidth=0.3) +
  scale_fill_manual(values = c("salmonids"="#01665e","other marine fishes"="#c7eae5","tunas"="#80cdc1",
                               "other crustaceans"="#dfc27d", "bivalves"="#bf812d","shrimps"="#8c510a"))+
  theme_classic()+
  coord_flip() +
  labs(y="additional mariculture production (tonnes)")


#### 2.3. figure - area ####
ggplot(additional_farming_tonnage_global,aes(x=species_group,y=area_ha_median,fill=species_group)) +
  geom_bar(position="stack",stat="identity",width=0.5,
           color="black",linewidth=0.3) +
  geom_errorbar(aes(ymin = area_ha_q25, ymax = area_ha_q75),width=0.1)+
  scale_fill_manual(values = c("salmonids"="#01665e","other marine fishes"="#c7eae5","tunas"="#80cdc1",
                               "other crustaceans"="#dfc27d", "bivalves"="#bf812d","shrimps"="#8c510a"))+
  theme_classic()+
  coord_flip()+
  scale_y_log10()+
  labs(x="",y="additional mariculture area (ha)")


#### 3. Current mariculture productions ####
#### 3.1. Assigning ISSCAAP group to species produced ####
assign_string <- function(string_x, vector_y, vector_z){
  identified <- which(grepl(string_x, vector_y))
  selected <- vector_z[identified]
  if_else(length(selected)>0, true=return(selected), false = NA_real_, missing=NA_real_)
  
}

#  ISSCAAP groups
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
  tibble(ISSCAAP = sort(CL_FI_sp_2025 %>% .$isscaap_group_en %>% unique())) %>% 
  mutate(mapping_cat = case_when(ISSCAAP %in% marine_fishes ~ "other marine fishes",
                                 ISSCAAP %in% salmons ~ "salmonids",
                                 ISSCAAP %in% shrimps ~ "shrimps",
                                 ISSCAAP %in% tunas ~ "tunas",
                                 ISSCAAP %in% bivalves ~ "bivalves",
                                 ISSCAAP %in% crustaceans ~ "other crustaceans"))

#### 3.2 joining with aquaculture production ####
current_farming_country <- aqua_prod %>%
  left_join(CL_FI_sp_2025, by=c("species_alpha_3_code"="x3a_code")) %>%
  left_join(worms_long, by=c("scientific_name"="spp")) %>%
  left_join(isscaap_to_map_cats, by=c("isscaap_group_en"="ISSCAAP")) %>%
  filter(!major_group %in% c("PLANTAE AQUATICAE","AMPHIBIA, REPTILIA")) %>%
  filter(!grepl("freshwater", isscaap_group_en, ignore.case = TRUE)) %>%
  filter(!grepl("freshwater", cpc_class_en, ignore.case = TRUE)) %>%
  mutate(mapping_cat=case_when(is.na(mapping_cat) & isscaap_group_en == "Miscellaneous aquatic invertebrates" ~ "other crustaceans",
                               is.na(mapping_cat) & isscaap_group_en %in% c("Marine fishes not identified","Sturgeons, paddlefishes") ~ "other marine fishes",
                               is.na(mapping_cat) & isscaap_group_en == "Miscellaneous marine molluscs" ~ "bivalves",
                               TRUE ~ mapping_cat),
         iso_code=countrycode(country, origin = "country.name", destination = "iso3c")) %>%
  group_by(country,mapping_cat,iso_code)%>%
  summarize(tons_aqua=sum(tons_aqua))%>%
  full_join(additional_farming_tonnage_country,by=c("iso_code","mapping_cat"="species_group")) %>%
  # re-fill names for territories with fishing but no aquaculture
  mutate(country=case_when(is.na(country)~fao_name,
                           TRUE~country)) %>%
  arrange(desc(catch_drop_totals)) %>%
  mutate(country=factor(country, levels=rev(unique(current_farming_country$country))),
         mapping_cat=factor(mapping_cat,levels=c("other crustaceans","bivalves","shrimps",
                                                            "other marine fishes","tunas","salmonids")))

# has the list of all countries / territories present either in the fishing or aquaculture
country_levels=unique(current_farming_country$country)

current_farming_global <- current_farming_country %>%
  group_by(mapping_cat)%>%
  summarize(tons_aqua=sum(tons_aqua,na.rm=T))

#### 3.3. figure - current production ####
## global production
ggplot(current_farming_global,aes(x=1,y=tons_aqua,fill=mapping_cat)) +
  geom_bar(position="stack",stat="identity",
           color="black",linewidth=0.3) +
  scale_fill_manual(values = c("salmonids"="#01665e","other marine fishes"="#c7eae5","tunas"="#80cdc1",
                               "other crustaceans"="#dfc27d", "bivalves"="#bf812d","shrimps"="#8c510a"))+
  theme_classic()+
  coord_flip() +
  labs(y="current mariculture production (tonnes)")+
  scale_y_reverse()

## production by country
ggplot(current_farming_country[1:108,]) +
  geom_bar(aes(x=country,y=tons_aqua,fill=mapping_cat),position="stack",stat="identity",
           color="black",linewidth=0.3) +
  scale_fill_manual(values = c("salmonids"="#01665e","other marine fishes"="#c7eae5","tunas"="#80cdc1",
                               "other crustaceans"="#dfc27d", "bivalves"="#bf812d","shrimps"="#8c510a"))+
  theme_classic()+
  coord_flip() +
  scale_y_continuous(trans = scales::compose_trans("sqrt", "reverse"),
    breaks = c(0, 1000000, 10000000, 50000000))+
  scale_x_discrete(position = "top")+
  labs(y="current mariculture production (tonnes)")



#### 4. Increase in mariculture production ####
#### 4.1. country level ####

increase_farming_country <- current_farming_country %>%
  group_by(country,iso_code) %>%
  summarize(additional_farming=sum(catch_drop,na.rm=T),current_farming=sum(tons_aqua,na.rm=T)) %>%
  mutate(prop_increase=additional_farming/current_farming*100) %>%
  pivot_longer(cols = c(additional_farming, current_farming),
    names_to = "farming", values_to = "tons") %>%
  arrange(desc(country))

## country-level figure
ggplot(increase_farming_country[1:40,],aes(x=country,y=tons,fill=farming)) +
  geom_bar(position="stack",stat="identity",
           color="black",linewidth=0.3) +
  scale_fill_manual(values=c("gold","#440154FF"))+
  theme_classic()+
  coord_flip() +
  labs(y="total mariculture production (tonnes)",x="") 


#### 4.2. global level ####

ggplot(increase_farming_country,aes(x=1,y=tons,fill=farming)) +
  geom_bar(position="stack",stat="identity",
           color="black",linewidth=0.02) +
  scale_fill_manual(values=c("gold","#440154FF"))+
  theme_classic()+
  coord_flip() +
  labs(y="total mariculture production (tonnes)",x="") 

#### 5. Mapping representation ####
#### 5.1. 2D color scale and other required files ####

## turn off spherical geometry
sf_use_s2(FALSE)

library(RColorBrewer)
library(scales)


rightGradient  <- rev(c("#FDE725FF", "#35B779FF", "#31688EFF", "#440154FF"))
twoDpalette <- c(alpha(rightGradient, 0.1),alpha(rightGradient, 0.5),rightGradient) 
twoDindex <- matrix(1:12,ncol=4,byrow=T)
show_col(twoDpalette,label=FALSE)

## EEZ shapefile
eez_sf <- st_read("/home/shares/food-systems/Global_datasets/EEZ/eez_v10.shp")

## coastline length
coastline_length <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/EEZ/coastline_length.csv")%>%
  mutate(iso3c=countrycode(country,
                           origin = "country.name",
                           destination = "iso3c"))

#### 5.2. Link farm area increase to country shapefiles ####
farm_areas <- current_farming_country %>%
  dplyr::select(country,mapping_cat,iso_code,current_prod=tons_aqua,add_prod=catch_drop) %>%
  # replace NAs by 0 and calculate total production (current + additional)
  mutate(current_prod=case_when( is.na(current_prod) ~1, TRUE ~current_prod), #change to 1 to avoid Inf when dividing
         add_prod=case_when(is.na(add_prod) ~0, TRUE ~ add_prod),
         tot_prod=current_prod+add_prod) %>%
  
  # join yield values and calculate farming areas
  left_join(summary_yields,by=c("mapping_cat"="category")) %>%
  mutate(area_km2_median=tot_prod/(median*100), # *100 to convert from ha to km2
         area_km2_q25=tot_prod/(q25*100),
         area_km2_q75=tot_prod/(q75*100)) %>%
  
  # sum areas and production across mariculture categories
  group_by(country,iso_code) %>%
  summarize(area_km2_median=sum(area_km2_median,na.rm=T),
            area_km2_q25=sum(area_km2_q25,na.rm=T),
            area_km2_q75=sum(area_km2_q75,na.rm=T),
            current_prod=sum(current_prod,na.rm=T),
            add_prod=sum(add_prod,na.rm=T)) %>%

  # join eez shapefiles
  left_join(eez_sf %>% dplyr::select(GeoName,ISO_Ter1,Area_km2) %>%
              ms_simplify(0.001) %>%
              st_make_valid() %>%
              group_by(ISO_Ter1) %>%
              summarise(geometry = st_union(geometry),
                        area_eez_km2=sum(Area_km2),
                        .groups = "drop"),
            by=c("iso_code"="ISO_Ter1"))
    
farm_areas2 <- farm_areas %>%
  left_join(coastline_length,by=c("iso_code"="iso3c")) %>%
  mutate(prop_eez_farmed=area_km2_median/area_eez_km2*100,
         coast_area_km2=coastline_km*1, # we consider coastal area as up to 1 km off the coast
         prop_coast_farmed=area_km2_median/coast_area_km2*100,
         prod_increase=add_prod/current_prod*100,
         prod_increase_cat=case_when(prod_increase<10 ~ 1,
                                     prod_increase<50 ~ 2,
                                     prod_increase<=100 ~ 3,
                                     prod_increase>100 ~ 4,
                                     is.na(prod_increase) ~1),
         
         prop_coast_cat=case_when(prop_coast_farmed<5 ~1,
                                  prop_coast_farmed<=20 ~ 2,
                                  prop_coast_farmed>20 ~ 3,
                                  TRUE ~ 1)) %>%
    mutate(color=twoDindex[cbind(prop_coast_cat,prod_increase_cat)],
         color=factor(color,levels=c(1:12))) %>%
  st_as_sf() 

ggplot()+
  geom_sf(data=farm_areas2, aes(fill=color),size=0.5)+
  scale_fill_manual(values=twoDpalette)+
  #scale_alpha_manual(values = c("0.1"=0.2, "0.3"=0.5,"1"= 1))
  #scale_fill_viridis_d(begin = 1, end = 0)+
  theme_classic()
