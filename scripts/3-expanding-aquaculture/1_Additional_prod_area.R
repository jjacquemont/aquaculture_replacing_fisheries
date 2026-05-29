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


#### 0.1 Current mariculture production #### 
## File to link species to mariculture categories
species_to_cat <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/fished_sp_to_mariculture_cat_4May26.csv")

## (FAO, 2025)
sp_info <- read_csv(file.path("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/aquaculture/FAO_2025/CL_FI_SPECIES_GROUPS.csv"),show_col_types = FALSE) %>%
  dplyr::select("3A_Code","Taxonomic_Code","Identifier","Name_En", "Scientific_Name","Major_Group","Yearbook_Group_En","ISSCAAP_Group_En","CPC_Class_En") %>%
  janitor::clean_names() %>%
  mutate(scientific_name=tolower(scientific_name))

aqua_prod <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/aquaculture/FAO_2025/Aquaculture_Quantity.csv") %>%
  janitor::clean_names() %>%
  left_join(sp_info, by=c("species_alpha_3_code"="x3a_code")) %>%
  filter(period>2020) %>% # 3 most recent years of data
  
  ## filter out aquaculture production which is not relevant to this study:
  filter(!major_group %in% c("PLANTAE AQUATICAE","AMPHIBIA, REPTILIA")) %>% # seaweeds, amphibians, reptiles
  filter(!grepl("freshwater", isscaap_group_en, ignore.case = TRUE)) %>% # freshwater species
  filter(!grepl("freshwater", cpc_class_en, ignore.case = TRUE))  %>% # freshwater species
  
  # summarize by country and species
  group_by(species_alpha_3_code, country_un_code,scientific_name,isscaap_group_en) %>%
  summarize(tons_aqua=sum(value)/3) %>% # tons / year
  #filter(tons_aqua>1) %>%
  left_join(read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/country_codes/ISO_nb_to_country.csv") %>%
              dplyr::select(ISO_code,country) %>%
              mutate(ISO_code=str_pad(as.character(ISO_code), width = 3, pad = "0")),
            by=c("country_un_code"="ISO_code")) 

sum(aqua_prod$tons_aqua) #37,677,152

#### 0.2 Additional mariculture production ####

seafood_drop <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_catch_drop_4May26.csv") %>%
  left_join(species_to_cat, by="species_name") %>%
  group_by(mapping_cat,fao_name) %>%
  summarize(catch_drop=sum(tot_catch,na.rm=T))

sum(seafood_drop$catch_drop) # 9,933,475

#### 1. Yields by mariculture categories ####
# ---------- Yield summary table -------------
## aquaculture yields from systematic review Fong et al., 2023
yields <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/aquaculture/yield_Fong_2023.csv") %>%
  filter(Environment=="sw") # select only saltwater species

# shrimp
yield_shrimp <- yields %>%
  filter(fishprint_taxa=="shrimp") %>%
  summarize(mean=mean(mean_tonnes_ha_year),
            q25 = quantile(mean_tonnes_ha_year, 0.25, na.rm = TRUE),
            q75 = quantile(mean_tonnes_ha_year, 0.75, na.rm = TRUE),
            median=quantile(mean_tonnes_ha_year, 0.5, na.rm = TRUE),
            n=n()) %>%
  mutate(category="Shrimps")

# salmon
yield_salmon <- yields %>%
  filter(fishprint_taxa=="salmon") %>%
  summarize(mean=mean(mean_tonnes_ha_year),
            q25 = quantile(mean_tonnes_ha_year, 0.25, na.rm = TRUE),
            q75 = quantile(mean_tonnes_ha_year, 0.75, na.rm = TRUE),
            median=quantile(mean_tonnes_ha_year, 0.5, na.rm = TRUE),
            n=n()) %>%
  mutate(category="Salmonids")

# bivalve
yield_bivalve <- tibble(yields=c(26,5,15,565,172,65,138,110,200)) %>%
  summarize(mean=mean(yields),
            q25 = quantile(yields, 0.25, na.rm = TRUE),
            q75 = quantile(yields, 0.75, na.rm = TRUE),
            median=quantile(yields, 0.5, na.rm = TRUE),
            n=n()) %>%
  mutate(category="Bivalves")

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
  mutate(category="Crustaceans")

yields_fishes <- yield_salmon %>%
  mutate(category="Marine fishes")

yields_tuna <- tibble(mean=54,q25 = 3,q75 = 60,median=13,n=5,category="Tunas")

summary_yields <- yield_bivalve %>%
  rbind(yield_salmon,yield_shrimp,yields_crustaceans,yields_fishes,yields_tuna) %>%
  arrange(desc(median)) 


#write_csv(summary_yields, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/farm_yields_30March26.csv")

# ---------- Figure ---------------
ggplot(summary_yields, aes(x=category,y=median))+
  geom_point()+
  geom_errorbar(aes(ymin = q25, ymax = q75),width=0.1)+
  theme_classic()+
  coord_flip()+
  labs(x="",y="yield (ton/ha/year)")+
  scale_y_log10()

#### 2. Additional farming production (tonnes) ####
#### 2.1. Data prep ####
additional_farming_tonnage_country <- seafood_drop %>%
  mutate(species_group = case_when(mapping_cat=="Marine fishes" ~ "other marine fishes",
                                   mapping_cat=="Tunas" ~ "tunas",
                                   mapping_cat=="Crustaceans" ~ "other crustaceans",
                                   mapping_cat=="Bivalves" ~ "bivalves",
                                   mapping_cat=="Shrimps" ~ "shrimps",
                                   mapping_cat=="Salmonids"  ~ "salmonids")) %>%
  mutate(species_group=factor(species_group,levels=c("other crustaceans","bivalves","shrimps",
                                                     "other marine fishes","tunas","salmonids"))) %>%
  filter(fao_name!="Other nei") %>%
  
  ## resolve territories belonging to same country
  # group by country code
  left_join(read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/country_codes/watson_country_to_code.csv") %>%
              dplyr::select(watson_name,group_with),
            by=c("fao_name"="watson_name")) %>%

  group_by(group_with,species_group,mapping_cat) %>%
  summarize(catch_drop=sum(catch_drop)) %>%
  group_by(group_with) %>%
  mutate(country_drop_totals=sum(catch_drop)) %>%
  ungroup() %>%
  arrange(desc(country_drop_totals)) %>%
  mutate(fao_name=countrycode(group_with, origin = "iso3c", destination = "country.name"),
         fao_name=factor(ao_name,levels=rev(unique(fao_name))))

sum(additional_farming_tonnage_country$catch_drop) # 9,933,475

#write_csv(additional_farming_tonnage_country,"/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/seafood_country_drop_totals_28May26.csv")


levels_mariculture <- c("Marine fishes","Salmonids","Tunas","Shrimps",
                        "Bivalves", "Crustaceans")

additional_farming_tonnage_global <- additional_farming_tonnage_country %>%
  group_by(mapping_cat) %>%
  summarize(catch_drop=sum(catch_drop)) %>%
  left_join(summary_yields, by=c("mapping_cat"="category")) %>%
  mutate(across(3:6, ~ catch_drop / (.x*100), .names = "area_km_{.col}")) %>%
  arrange(catch_drop)%>%
  mutate(mapping_cat=factor(mapping_cat,levels=rev(levels_mariculture))) 
#sum(additional_farming_tonnage_country$catch_drop) # 9,932,994: YES

#--------- Figure 3A - Additional mariculture production by seafood group -------

## global added production
fig3A_global_tonnage <- ggplot(additional_farming_tonnage_global,aes(x=1,y=catch_drop/1000000,fill=mapping_cat)) +
  geom_bar(position="stack",stat="identity",
           color="black",linewidth=0.3) +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic()+
  coord_flip() +
  theme(axis.text = element_text(size = 11),legend.position = "none")+
  labs(y="Million tonnes",x="")
fig3A_global_tonnage

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/fig3A_global_28May26.png", 
       plot = fig3A_global_tonnage,
       width = 4, height = 1.1, units = "in", dpi = 300)

## production by country
fig3A_country_tonnage <-ggplot(additional_farming_tonnage_country[1:99,],
                               aes(x=fao_name,y=catch_drop/1000000,fill=species_group)) +
  geom_bar(position="stack",stat="identity",
           color="black",linewidth=0.3,width=0.8) +
  scale_fill_manual(values = c("salmonids"="#01665e","other marine fishes"="#c7eae5","tunas"="#80cdc1",
                               "other crustaceans"="#dfc27d", "bivalves"="#bf812d","shrimps"="#8c510a"))+
  theme_classic()+
  theme(axis.text = element_text(size = 11), legend.position = "none")+
  coord_flip() +
  labs(y="Million tonnes",x="")

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/fig3A_country_28May26.png", 
       plot = fig3A_country_tonnage, height=5,width=4, dpi = 300)

## by mariculture group
ggplot(additional_farming_tonnage_global,aes(x=species_group,y=catch_drop/1000000,fill=species_group)) +
  geom_bar(stat="identity",width=0.5,
           color="black",linewidth=0.3)+
  scale_fill_manual(values = c("salmonids"="#01665e","other marine fishes"="#c7eae5","tunas"="#80cdc1",
                               "other crustaceans"="#dfc27d", "bivalves"="#bf812d","shrimps"="#8c510a"))+
  theme_classic()+
  coord_flip()+
  labs(x="",y="additional production (tons)")


#### 2.3. figure - area ####
## area required by mariculture group
ggplot(additional_farming_tonnage_global,aes(x=mapping_cat,y=area_km_median,fill=mapping_cat)) +
  geom_bar(position="stack",stat="identity",width=0.5,
           color="black",linewidth=0.3) +
  geom_errorbar(aes(ymin = area_km_q25, ymax = area_km_q75),width=0.1)+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic()+
  coord_flip()+
  scale_y_log10()+
  labs(x="",y="additional mariculture area (km)")

ggplot(additional_farming_tonnage_global,aes(x=catch_drop,y=area_km_median,fill=species_group)) +
  geom_errorbar(aes(ymin = area_km_q25, ymax = area_km_q75),width=0.1)+
  geom_point(size=4,shape=21) +
  scale_fill_manual(values = c("salmonids"="#01665e","other marine fishes"="#c7eae5","tunas"="#80cdc1",
                               "other crustaceans"="#dfc27d", "bivalves"="#bf812d","shrimps"="#8c510a"))+
  theme_classic()+
  scale_y_log10()+
  labs(x="additional production (tons)",y="additional area (km2)")
  #geom_text(aes(label = species_group), size = 4, hjust = -0.2)


#### 3. Current mariculture productions ####

marine_fishes <- c("Cods, hakes, haddocks", "Flounders, halibuts, soles", "Miscellaneous coastal fishes",
                   "Miscellaneous demersal fishes","Miscellaneous diadromous fishes", 
                   "Miscellaneous pelagic fishes", "Shads", "Sharks, rays, chimaeras", 
                   "River eels", "Miscellaneous", "Miscellaneous freshwater fishes",  
                   "Squids, cuttlefishes, octopuses","Herrings, sardines, anchovies",
                   "Sturgeons, paddlefishes","Marine fishes not identified")

bivalves <- c("Abalones, winkles, conchs" , "Clams, cockles, arkshells",  "Mussels",
              "Scallops, pectens", "Oysters", "Miscellaneous marine molluscs",
              "Pearls, mother-of-pearl, shells")

crustaceans <- c("Crabs, sea-spiders" , "Freshwater crustaceans",  "King crabs, squat-lobsters", 
                 "Krill, planktonic crustaceans", "Lobsters, spiny-rock lobsters", 
                 "Miscellaneous marine crustaceans", "Sea-squirts and other tunicates", 
                 "Sea-urchins and other echinoderms","Horseshoe crabs and other arachnoids",
                 "Miscellaneous aquatic invertebrates") #note sea squirts, urchins & echinoderms also added to crustaceans

current_farming_country <- aqua_prod %>%
  left_join(species_to_cat, by=c("scientific_name"="species_name")) %>%
  
  ## attribute all relevant species to a mariculture categories
  mutate(mapping_cat=case_when(is.na(mapping_cat) & isscaap_group_en %in% crustaceans ~ "Crustaceans",
                               is.na(mapping_cat) & isscaap_group_en %in% marine_fishes ~ "Marine fishes",
                               is.na(mapping_cat) & isscaap_group_en %in% bivalves ~ "Bivalves",
                               is.na(mapping_cat) & isscaap_group_en =="Tunas, bonitos, billfishes" ~ "Tunas",
                               is.na(mapping_cat) & isscaap_group_en =="Salmons, trouts, smelts" ~ "Salmonids",
                               is.na(mapping_cat) & isscaap_group_en =="Shrimps, prawns" ~ "Shrimps",
                               TRUE ~ mapping_cat),
         iso_code=countrycode(country, origin = "country.name", destination = "iso3c")) %>%
  filter(!is.na(mapping_cat)) %>% # at this point only a few corals which we remove
  group_by(mapping_cat,iso_code)%>%
  summarize(tons_aqua=sum(tons_aqua)) %>% ## 37,666,749 tons
  full_join(additional_farming_tonnage_country,by=c("iso_code"="group_with","mapping_cat")) %>%
  
  ## lines with NAs in "catch drop" correspond to countries aquaculture but no farmable catch 
  mutate(country_drop_totals=case_when(is.na(country_drop_totals)~0,
                                       TRUE~country_drop_totals),
         catch_drop=case_when(is.na(catch_drop)~0,
                                       TRUE~catch_drop),
         fao_name=case_when(is.na(fao_name)~countrycode(iso_code, origin = "iso3c", destination = "country.name"),
                            TRUE ~ fao_name), 
         mapping_cat=factor(mapping_cat,levels=c("Crustaceans","Bivalves","Shrimps",
                                                     "Marine fishes","Tunas","Salmonids"))) %>%
  arrange(desc(country_drop_totals)) %>%
  mutate(fao_name=factor(fao_name,levels=rev(fao_levels))) %>%
  
  ## lines with NAs in "tons aqua" correspond to countries with farmable catch but no mariculture for that category
  mutate(tons_aqua=case_when(is.na(tons_aqua)~0,
                                       TRUE~tons_aqua)) 


# sum(current_farming_country$tons_aqua) # still 37,666,749: OK
# sum(current_farming_country$catch_drop,na.rm=T) # 9,932,994: OK
# sum(current_farming_country$catch_drop,na.rm=T)/sum(current_farming_country$tons_aqua) *100 # 26%

current_farming_global <- current_farming_country %>%
  group_by(mapping_cat)%>%
  summarize(tons_aqua=sum(tons_aqua,na.rm=T))

#### 3.3. figure - current production ####
## global production
ggplot(current_farming_global,aes(x=1,y=tons_aqua/1000000,fill=mapping_cat)) +
  geom_bar(position="stack",stat="identity",
           color="black",linewidth=0.3) +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic()+
  coord_flip() +
  labs(y="current mariculture production (Mt)")+
  scale_y_reverse()

## production by country
ggplot(current_farming_country[1:78,]) +
  geom_bar(aes(x=fao_name,y=tons_aqua/1000000,fill=mapping_cat),position="stack",stat="identity",
           color="black",linewidth=0.3) +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic()+
  coord_flip() +
  scale_y_continuous(trans = scales::compose_trans("sqrt", "reverse"))+
   # breaks = c(0,1,2,10000))+
  scale_x_discrete(position = "top")+
  labs(y="current mariculture production (Mt)",x="")



#### 4. Increase in mariculture production ####
#### 4.1. country level ####

increase_farming_country <- current_farming_country %>%
  group_by(fao_name,iso_code) %>%
  summarize(additional_farming=sum(catch_drop,na.rm=T),
            current_farming=sum(tons_aqua,na.rm=T)) %>%
  mutate(prop_increase=additional_farming/current_farming*100) %>%
  pivot_longer(cols = c(additional_farming, current_farming),
    names_to = "farming", values_to = "tons") %>%
  arrange(desc(fao_name)) %>%
  filter(!is.na(fao_name))

## country-level figure
fig3B_country <- ggplot(increase_farming_country[0:40,],aes(x=fao_name,y=tons/1000000,fill=farming)) +
  geom_bar(position="stack",stat="identity",
           color="black",linewidth=0.3,width=0.8) +
  scale_fill_manual(values=c("gold","#440154FF"))+
  scale_y_continuous(trans = scales::compose_trans("sqrt"))+
  theme_classic()+
  theme(axis.text = element_text(size = 11), legend.position = "none")+
  coord_flip() +
  labs(y="Million tonnes",x="") 

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/fig3B_country_28May26.png", 
       plot = fig3B_country, height=5,width=4, dpi = 300)

#### 4.2. global level ####

fig3B_global <-ggplot(increase_farming_country %>% group_by(farming) %>%
                        summarize(tons=sum(tons)) ,aes(x=1,y=tons/1000000,fill=farming)) +
  geom_bar(position="stack",stat="identity",
           color="black",linewidth=0.3) +
  scale_fill_manual(values=c("gold","#440154FF"))+
  theme_classic()+
  theme(axis.text = element_text(size = 11), legend.position = "none")+
  coord_flip() +
  labs(y="",x="") 

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/fig3B_global_28May26.png", 
       plot = fig3B_global,
       width = 4, height = 1.1, units = "in", dpi = 300)

#### 5. Mapping representation ####
#### 5.1. 2D color scale and other required files ####

## turn off spherical geometry
sf_use_s2(FALSE)

library(RColorBrewer)
#library(scales)


rightGradient  <- c("#FDE725FF", "#35B779FF", "#31688EFF", "#440154FF")
twoDpalette <- c(alpha(rightGradient, 0.2),alpha(rightGradient, 0.5),rightGradient) 
twoDindex <- matrix(1:12,ncol=4,byrow=T)
#show_col(twoDpalette,label=FALSE)

## EEZ shapefile
eez_sf <- st_read("/home/shares/food-systems/Global_datasets/EEZ/eez_v10.shp")

## coastline length
coastline_length <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/EEZ/coastline_length.csv")%>%
  mutate(iso3c=countrycode(country,
                           origin = "country.name",
                           destination = "iso3c"))

#### 5.2. Link farm area increase to country shapefiles ####
farm_areas <- current_farming_country %>%
  dplyr::select(fao_name,mapping_cat,species_group,iso_code,current_prod=tons_aqua,add_prod=catch_drop) %>%
  
  # calculate total production = current + additional
  mutate(
    # change current prods to 1 minimum to avoid infinity values 
    current_prod=case_when(current_prod<1 ~1,
                                TRUE~current_prod),
    tot_prod=current_prod+add_prod) %>%
  
  # join yield values and calculate farming areas
  left_join(summary_yields,by=c("mapping_cat"="category")) %>%
  
  mutate( # area associated with total aquaculture
         tot_area_km2_median=tot_prod/(median*100), # *100 to convert from ha to km2
         tot_area_km2_q25=tot_prod/(q25*100),
         tot_area_km2_q75=tot_prod/(q75*100),
         
         # area associated with additional aquaculture
         add_area_km2_median=add_prod/(median*100), # *100 to convert from ha to km2
         add_area_km2_q25=add_prod/(q25*100),
         add_area_km2_q75=add_prod/(q75*100),
         
         # area associated with current aquaculture
         current_area_km2_median=current_prod/(median*100), # *100 to convert from ha to km2
         current_area_km2_q25=current_prod/(q25*100),
         current_area_km2_q75=current_prod/(q75*100)) %>%
  
  # sum areas and production across mariculture categories
  group_by(fao_name,iso_code) %>%
  summarize(tot_km2_median=sum(tot_area_km2_median,na.rm=T),
            tot_km2_q25=sum(tot_area_km2_q25,na.rm=T),
            tot_km2_q75=sum(tot_area_km2_q75,na.rm=T),
            tot_prod=sum(tot_prod,na.rm=T),
            
            add_km2_median=sum(add_area_km2_median,na.rm=T),
            add_km2_q25=sum(add_area_km2_q25,na.rm=T),
            add_km2_q75=sum(add_area_km2_q75,na.rm=T),
            add_prod=sum(add_prod,na.rm=T),
            
            current_km2_median=sum(current_area_km2_median,na.rm=T),
            current_km2_q25=sum(current_area_km2_q25,na.rm=T),
            current_km2_q75=sum(current_area_km2_q75,na.rm=T),
            current_prod=sum(current_prod,na.rm=T)) %>%

  # join eez shapefiles
  left_join(eez_sf %>% dplyr::select(GeoName,ISO_Ter1,Area_km2) %>%
              ms_simplify(0.001) %>%
              st_make_valid() %>%
              group_by(ISO_Ter1) %>%
              summarise(geometry = st_union(geometry),
                        area_eez_km2=sum(Area_km2),
                        .groups = "drop"),
            by=c("iso_code"="ISO_Ter1"))

' data checks
sum(farm_areas$current_prod) # 37,666,749 OK
sum(farm_areas$add_prod) # 9,550,026 OK'

## total areas
sum(farm_areas$tot_km2_median) # 26,056 km2
sum(farm_areas$tot_km2_q25) # 54,160.58 km2
sum(farm_areas$tot_km2_q75) # 15,993.79 km2

## additional areas
sum(farm_areas$add_km2_median) # 6,196 km2
sum(farm_areas$add_km2_q25) # 14,028 km2
sum(farm_areas$add_km2_q75) # 3,678 km2
    
farm_areas_map <- farm_areas %>%
  left_join(coastline_length,by=c("iso_code"="iso3c")) %>%
  
  mutate(prop_eez_farmed=tot_km2_median/area_eez_km2*100,
         
         coast_area_km2=coastline_km*1, # we consider coastal area as up to 1 km off the coast
         prop_coast_farmed_tot=tot_km2_median/coast_area_km2*100,
         prop_coast_farmed_current=current_km2_median/coast_area_km2*100,
         prop_coast_farmed_increased=prop_coast_farmed_tot-prop_coast_farmed_current, # increase in the % of farmed coastal area
         
         prod_increase=add_prod/current_prod*100,
         prod_increase_cat=case_when(prod_increase<10 ~ 1,
                                     prod_increase<50 ~ 2,
                                     prod_increase<=100 ~ 3,
                                     prod_increase>100 ~ 4,
                                     is.na(prod_increase) ~1),
         
         prop_coast_cat=case_when(prop_coast_farmed_tot<5 ~1,
                                  prop_coast_farmed_tot<=20 ~ 2,
                                  prop_coast_farmed_tot>20 ~ 3,
                                  TRUE ~ 1)) %>%
    mutate(color=twoDindex[cbind(prop_coast_cat,prod_increase_cat)],
         color=factor(color,levels=c(1:12))) %>%
  st_as_sf() 

# countries with over doubling of production
## nrow(farm_areas_map %>% filter(prod_increase>100))

#--------- map 2 scales (% coastal area farmed x % increase in production) ---------

ggplot()+
  geom_sf(data=farm_areas_map , aes(fill=color),size=0.5)+
  scale_fill_manual(values=twoDpalette)+
  #scale_alpha_manual(values = c("0.1"=0.2, "0.3"=0.5,"1"= 1))
  #scale_fill_viridis_d(begin = 1, end = 0)+
  theme_classic()


#--------- map 1 scale: % increase in coastal area occupied ---------
ggplot()+
  geom_sf(data=farm_areas_map , aes(fill=prop_coast_farmed_increased),size=0.5)+
  scale_fill_viridis(option="magma",breaks = c(0,3,6,9), begin=1, end=0.2,
                     na.value = "white")+
  #scale_alpha_manual(values = c("0.1"=0.2, "0.3"=0.5,"1"= 1))
  #scale_fill_viridis_d(begin = 1, end = 0)+
  theme_classic()


# --------- scatter plot (% coastal area farmed x % increase in production) --------------
extreme_pts <- farm_areas_map %>%
  filter(prod_increase > 750000 |
           current_prod  > 189353)

ggplot(data=farm_areas_map, aes(y=prod_increase,x=current_prod/1000000,fill=prop_coast_farmed))+
  geom_point(shape=21,size=4) +
  scale_y_log10( breaks = scales::log_breaks(n = 7),
    labels = scales::label_number(accuracy = 0.1)) +
  scale_x_log10(breaks = scales::log_breaks(n = 5),
    labels = scales::label_number(accuracy = 0.1)) +
  #geom_text(data=extreme_pts,aes(label = fao_name,y=prod_increase,x=current_prod), size = 3)+
  scale_fill_viridis_c()+
  theme_classic() +
  labs(x="current mariculture production (Mt)",y="increase in production (%)")
  


