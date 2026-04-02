' Compared to v1:
- added values of uncertainty estimates, based on propagation of area uncertainty
- updated the files used for catch drop based on the newest versions (30 March 26)
- re-adjusted production per farm in the locations assigned 
- only plotting impacts from increases in mariculture production '

library(data.table)
library(janitor)
library(tidyverse)
library(raster)
library(RColorBrewer)
library(furrr)
library(rnaturalearth)

#### 0. Downloads ####
## ocean cell rasters
equal_area_raster <- raster("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/ocean_raster/ea_cell_id_rast.tif") #cell ids for gall peters
ocean_area_raster <- raster("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/ocean_raster/ocean_area_rast.tif") # has representative cell areas in equal area projection
watson_reprojected_id <- raster("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/ocean_raster/watson_cell_id_rast.tif") #useful for cell id's in reprojected data from WGS84 to equal area 

plot(ocean_area_raster)
unique(raster::values(ocean_area_raster))

## habitat layers 
habitat_rasters <- dir(file.path("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/marine_habitats/"),
                       full.names = TRUE, pattern = "\\.tif$",) %>%
  setNames(tools::file_path_sans_ext(basename(.))) %>%
  lapply(rast)

crs_habitat <- crs(habitat_rasters$beach)
res_habitat <- res(habitat_rasters$beach) # resolution: 10000x10000
ext_habitat <- ext(habitat_rasters$beach)
raster_template_habitat <- rast(xmin=ext(habitat_rasters$beach)[1],xmax=ext(habitat_rasters$beach)[2],
                                ymin=ext(habitat_rasters$beach)[3],ymax=ext(habitat_rasters$beach)[4],
                                resolution=res_habitat,crs=crs_habitat)

## aquaculture
tonnage_per_farms <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/aquaculture/Aquaculture_Clawson_22/tonnage_per_farm_category.csv") 

nutrient_per_farms <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/mariculture_nutrients.csv",
                               skip=1) 

farm_locations <- 
  readRDS("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/all_farms_1_16Dec25.rds")  %>%
  # add continent info
  mutate(continent = countrycode(sourcevar = iso3c, origin = "iso3c", destination = "continent"),
         species_group= case_when(species_group=="Bluefin tuna"~"Tunas",
                          species_group=="General marine fish"~"Marine fishes",
                          species_group=="Non-shrimp crustaceans"~"Crustaceans",
                          species_group=="Shrimps and prawns"~"Shrimps",
                          species_group=="Unfed or algae fed bivalve molluscs"~"Bivalves",
                          species_group=="Salmonidae fish"~"Salmonids"))

farm_habitat <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/mariculture_habitat.csv",
                         skip=1) 

mariculture_vuln <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/mariculture_vuln.csv",
                             skip=1) 

habitat_vuln <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/habitat_vuln.csv")%>%
  # rescale from 0 to 4 to 0 to 1
  mutate(across(where(is.numeric), ~ . / 4))

##  yields by seafood categories
farm_yields <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/farm_yields_30March26.csv")


#### 1. Rebalancing production per farm ####

country_totals <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/farm_categories_30March26.csv") %>%
  left_join(read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/country_codes/watson_country_to_code.csv") %>%
              dplyr::select(watson_name,iso3c=group_with),
            by=c("fao_name"="watson_name")) %>%
  group_by(iso3c,mapping_cat) %>%
  summarize(catch_drop=sum(catch_drop))

setdiff(country_totals$iso3c,new_farms$iso3c)

new_farms <- farm_locations %>%
  dplyr::select(-tonnes_per_farm) %>%
  filter(data_source=="this_study") %>%
  group_by(iso3c, species_group) %>%
  mutate(farm_nb=n()) %>%
  ungroup() %>%
  left_join(country_totals, by=c("iso3c","species_group"="mapping_cat")) %>%
  mutate(farm_prod=catch_drop/farm_nb)

sum(new_farms$farm_prod,na.rm=T) # 9,435,714 - OK

#### 1. Habitat disturbance ####
#### 1.1. Computing impacts scores ####
#### STEPS
# 1. assign tropical vs. temperate climate to each farm point
# 2. calculate total area impacted by each farm 
# 3. assign habitats to each farm category x climate
# 4. multiply by vulnerability score to obtain impact 
# 5. calculate total impact before and after expansion 
    # to obtain values of increases in impacts 

# ---------1. calculate total area of farms by climate ------
farm_area <- new_farms %>%
  mutate(lat=st_coordinates(.)[, 2]) %>%
  as.tibble() %>%
  mutate(climate=case_when(lat>33 ~ "temperate",
                           lat< -33 ~ "temperate",
                           TRUE ~ "tropical")) %>%
  group_by(climate,species_group) %>%
  summarize(nb_farms=n(), farmed_tons=sum(farm_prod,na.rm=T)) %>%
  
    # yield values are in tons / ha / year
  left_join(farm_yields,by=c("species_group"="category")) %>%
  mutate(area_ha_median=farmed_tons/median,
         area_ha_q25=farmed_tons/q75,
         area_ha_q75=farmed_tons/q25)

# farm_area$area_ha_median > farm_area$area_ha_q25 TRUE
# farm_area$area_ha_median < farm_area$area_ha_q75 TRUE

# --------- 2. calculate impacted area --------------------
habitat_exposure_median <- farm_habitat %>%
  left_join(farm_area %>% dplyr::select(climate, species_group, area_ha_median, area_ha_q25, area_ha_q75),
            by=c("climate","species_group")) %>%
  left_join(tonnage_per_farms %>% dplyr::select(species_group,area_impact_ratio)) %>%
  mutate(across(3:22, ~ .x * area_ha_median *area_impact_ratio)) %>%
  group_by(species_group) %>%
  summarize(across(where(is.numeric), ~ sum(.x,na.rm=T))) %>%
  #dplyr::select(-total_area_km2) %>%
  ungroup()

habitat_exposure_q25 <- farm_habitat %>%
  left_join(farm_area %>% dplyr::select(climate, species_group, area_ha_q25, area_ha_q75),
            by=c("climate","species_group")) %>%
  left_join(tonnage_per_farms %>% dplyr::select(species_group,area_impact_ratio)) %>%
  mutate(across(3:22, ~ .x * area_ha_q25*area_impact_ratio)) %>%
  group_by(species_group) %>%
  summarize(across(where(is.numeric), ~ sum(.x,na.rm=T))) %>%
  #dplyr::select(-total_area_km2) %>%
  ungroup()

habitat_exposure_q75 <- farm_habitat %>%
  left_join(farm_area %>% dplyr::select(climate, species_group,  area_ha_q25, area_ha_q75),
            by=c("climate","species_group")) %>%
  left_join(tonnage_per_farms %>% dplyr::select(species_group,area_impact_ratio)) %>%
  mutate(across(3:22, ~ .x * area_ha_q75*area_impact_ratio)) %>%
  group_by(species_group) %>%
  summarize(across(where(is.numeric), ~ sum(.x,na.rm=T))) %>%
  #dplyr::select(-total_area_km2) %>%
  ungroup()

# habitat_exposure_q25 < habitat_exposure_mean TRUE

# --------- 2. calculate impact to habitats  --------------------

habitat_impact_median <- mariculture_vuln %>%
  # makes sure that the order of tables we are multiplying is the same
  left_join(habitat_exposure_median, 
            by=c("species_group"),suffix = c("_vuln","_exp")) %>%
  # multiply vulnerability scores with habitat exposure
  mutate(across(ends_with("_vuln"),
                ~ .x * get(sub("_vuln","_exp",cur_column())),
                .names="{sub('_vuln','_impact',.col)}"))

habitat_impact_q25 <- mariculture_vuln %>%
  # makes sure that the order of tables we are multiplying is the same
  left_join(habitat_exposure_q25, 
            by=c("species_group"),suffix = c("_vuln","_exp")) %>%
  # multiply vulnerability scores with habitat exposure
  mutate(across(ends_with("_vuln"),
                ~ .x * get(sub("_vuln","_exp",cur_column())),
                .names="{sub('_vuln','_impact',.col)}"))

habitat_impact_q75 <- mariculture_vuln %>%
  # makes sure that the order of tables we are multiplying is the same
  left_join(habitat_exposure_q75, 
            by=c("species_group"),suffix = c("_vuln","_exp")) %>%
  # multiply vulnerability scores with habitat exposure
  mutate(across(ends_with("_vuln"),
                ~ .x * get(sub("_vuln","_exp",cur_column())),
                .names="{sub('_vuln','_impact',.col)}"))

#### 1.2. Graph representations ####
levels_mariculture <- c("Tunas","Marine fishes","Salmonids",
                        "Bivalves", "Crustaceans","Shrimps")

levels_habitat <- c("pelagic","pelagic deep","shallow soft","soft shelf","hard shelf","soft slope","hard slope","susp feeder reef","soft deep","hard deep","rocky reef",      
                        "rocky intertidal","intertidal mud","beach","coral","seamounts",     
                        "kelp forest","seagrass","salt marsh","mangroves")

#-------- data prep -----------------

habitat_impact_low <- habitat_impact_q25 %>%
  dplyr::select(species_group,ends_with("impact")) %>%
  rename_with(~ sub("_impact", "", .x), ends_with("_impact")) %>%
  pivot_longer(-species_group,
               names_to = "habitat",
               values_to = "score") %>%
  group_by(habitat) %>%
  mutate(total_impact_hab=sum(score,na.rm=T)) %>%
  ungroup()

habitat_impact_high <- habitat_impact_q75 %>%
  dplyr::select(species_group,ends_with("impact")) %>%
  rename_with(~ sub("_impact", "", .x), ends_with("_impact")) %>%
  pivot_longer(-species_group,
               names_to = "habitat",
               values_to = "score") %>%
  group_by(habitat) %>%
  mutate(total_impact_hab=sum(score,na.rm=T)) %>%
  ungroup()

habitat_impact_graph <- habitat_impact_median %>%
  dplyr::select(species_group,ends_with("impact")) %>%
  rename_with(~ sub("_impact", "", .x), ends_with("_impact")) %>%
  pivot_longer(-species_group,
               names_to = "habitat",
               values_to = "score") %>%
  group_by(habitat) %>%
  mutate(total_impact_hab=sum(score,na.rm=T))%>%
  ungroup() %>%
  left_join(habitat_impact_high %>%
              rename(score_high=score, score_hab_high=total_impact_hab),
            by=c("species_group","habitat")) %>%
  left_join(habitat_impact_low %>%
              rename(score_low=score, score_hab_low=total_impact_hab),
            by=c("species_group","habitat"))%>%
    mutate(habitat=gsub("_", " ", habitat),
           habitat=factor(habitat,levels=levels_habitat),
           species_group=factor(species_group,levels=levels_mariculture)) %>%
  group_by(species_group) %>%
  mutate(score_sp_low=sum(score_low), score_sp_high=sum(score_high)) %>%
  ungroup()

#write.csv(heatmap_impact_increase,"/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/aqua_habitat_dest_summary_15Jan26.csv")

habitat_impact_graph_summary <- habitat_impact_graph %>%
  group_by(species_group) %>%
  summarize(score_median=sum(score,na.rm=T),
            score_high=sum(score_high,na.rm=T),
            score_low=sum(score_low,na.rm=T)) %>%
  mutate(tot_score_high=sum(score_high,na.rm=T),
         tot_score_low=sum(score_low,na.rm=T))

## ---------- heatmap ----------------
ggplot(habitat_impact_graph, aes(x = species_group, y = habitat, fill = sqrt(score))) +
  geom_tile(color = "white") +
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(x = "pressure", y = "habitat",fill = "impacts increase") +
  scale_x_discrete(position = "top")


## --------- stack barplot by habitat -----------
mariculture_habitats <- ggplot(habitat_impact_graph, aes(x = score/1000, y = habitat, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1,width=0.7) +
  geom_errorbar(aes(xmax = score_hab_low/1000, xmin = score_hab_high/1000,y=habitat),
                width=0.1,linewidth = 0.3)+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_minimal() +
  coord_trans(x = "sqrt")+
  labs(x = "habitat impact score", y = "",fill = "mariculture category") 

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_habitats.png", 
       plot = mariculture_habitats,
       width = 5, height = 5, units = "in", dpi = 300)


## --------- stack barplot by species group -----------
ggplot(habitat_impact_graph, aes(x = score/1000, y = species_group, fill = habitat)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1,width=0.6) +
  geom_errorbar(aes(xmax = score_sp_low/1000, xmin = score_sp_high/1000),
                width=0.1,linewidth = 0.3)+
  scale_fill_viridis_d()+                      
  theme_minimal() +
  coord_trans(x = "sqrt")+
  labs(x = "habitat impact score", y = "",fill = "habitat") 


## --------- single summary stacked barplot -----------
mariculture_habitat_stacked <- ggplot(habitat_impact_graph_summary, aes(y = 1, x = score_median/1000, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1,orientation = "y") +
  geom_errorbar(aes(xmax = tot_score_low/1000, xmin = tot_score_high/1000),
                width=0.1,linewidth = 0.3)+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  #coord_flip()+
  coord_trans(x = "sqrt")+
  labs(y = "habitat impact score", x = "",fill = "mariculture category") 

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_habitat_stacked.png", 
       plot = mariculture_habitat_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)





#### 2. Nutrient pollution ####
## STEPS
# 2.1.1. Compute N and P excess in each cell for each mariculture category
# 2.1.2. Sum values of N and P across raster layers
        # & normalize by 99.9th percentile
# 2.1.3. Multiply by habitat layer presence and sensitivity 
'5 Feb 2026 update: only N is used to compute nutrient pollution'

# Plots 
#### 2.1. Exposure levels ####
#### 2.1.1. Rasters of farm nbs per mariculture category ####

## SALMONS
salmon_raster_final <- farm_locations %>%
  filter(species_group=="Salmonidae fish") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

salmon_raster_increase <- farm_locations %>%
  filter(species_group=="Salmonidae fish") %>%
  filter(data_source=="this_study") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

salmon_raster_before <- farm_locations %>%
  filter(species_group=="Salmonidae fish") %>%
  filter(data_source=="Clawson et al., 2022") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

salmon_raster <- c(salmon_raster_before,salmon_raster_increase,salmon_raster_final)
names(salmon_raster) <- c("before","increase","final")

salmon_prod_raster <- salmon_raster * tonnage_per_farms$avg_tonnes_per_farm[tonnage_per_farms$species_group=="Salmonidae fish"]
salmon_P_raster <- salmon_prod_raster * nutrient_per_farms$P_prod[nutrient_per_farms$species_group=="Salmonidae fish"]
salmon_N_raster <- salmon_prod_raster * nutrient_per_farms$N_prod[nutrient_per_farms$species_group=="Salmonidae fish"]

## TUNAS
tuna_raster_before <- farm_locations %>%
  filter(species_group=="Bluefin tuna") %>%
  filter(data_source=="Clawson et al., 2022") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

tuna_raster_increase <- farm_locations %>%
  filter(species_group=="Bluefin tuna") %>%
  filter(data_source=="this_study") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

tuna_raster_final <- farm_locations %>%
  filter(species_group=="Bluefin tuna") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

tuna_raster <- c(tuna_raster_before,tuna_raster_increase,tuna_raster_final)
names(tuna_raster) <- c("before","increase","final")

tuna_prod_raster <- tuna_raster * tonnage_per_farms$avg_tonnes_per_farm[tonnage_per_farms$species_group=="Bluefin tuna"]
tuna_P_raster <- tuna_prod_raster * nutrient_per_farms$P_prod[nutrient_per_farms$species_group=="Bluefin tuna"]
tuna_N_raster <- tuna_prod_raster * nutrient_per_farms$N_prod[nutrient_per_farms$species_group=="Bluefin tuna"]

## SHRIMP
shrimp_raster_before <- farm_locations %>%
  filter(species_group=="Shrimps and prawns") %>%
  filter(data_source=="Clawson et al., 2022") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

shrimp_raster_increase <- farm_locations %>%
  filter(species_group=="Shrimps and prawns") %>%
  filter(data_source=="this_study") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

shrimp_raster_final <- farm_locations %>%
  filter(species_group=="Shrimps and prawns") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

shrimp_raster <- c(shrimp_raster_before,shrimp_raster_increase,shrimp_raster_final)
names(shrimp_raster) <- c("before","increase","final")

shrimp_prod_raster <- shrimp_raster * tonnage_per_farms$avg_tonnes_per_farm[tonnage_per_farms$species_group=="Shrimps and prawns"]
shrimp_P_raster <- shrimp_prod_raster * nutrient_per_farms$P_prod[nutrient_per_farms$species_group=="Shrimps and prawns"]
shrimp_N_raster <- shrimp_prod_raster * nutrient_per_farms$N_prod[nutrient_per_farms$species_group=="Shrimps and prawns"]

## CRUSTACEANS
crustacean_raster_before <- farm_locations %>%
  filter(species_group=="Non-shrimp crustaceans") %>%
  filter(data_source=="Clawson et al., 2022") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

crustacean_raster_increase <- farm_locations %>%
  filter(species_group=="Non-shrimp crustaceans") %>%
  filter(data_source=="this_study") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

crustacean_raster_final <- farm_locations %>%
  filter(species_group=="Non-shrimp crustaceans") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

crustacean_raster <- c(crustacean_raster_before,crustacean_raster_increase,crustacean_raster_final)
names(crustacean_raster) <- c("before","increase","final")

crustacean_prod_raster <- crustacean_raster * tonnage_per_farms$avg_tonnes_per_farm[tonnage_per_farms$species_group=="Non-shrimp crustaceans"]
crustacean_P_raster <- crustacean_prod_raster * nutrient_per_farms$P_prod[nutrient_per_farms$species_group=="Non-shrimp crustaceans"]
crustacean_N_raster <- crustacean_prod_raster * nutrient_per_farms$N_prod[nutrient_per_farms$species_group=="Non-shrimp crustaceans"]

## BIVALVE
bivalve_raster <- farm_locations %>%
  filter(species_group=="Unfed or algae fed bivalve molluscs") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0


## FISH
fish_farms <- farm_locations %>%
  filter(species_group=="General marine fish") %>%
  mutate(region=case_when(continent %in% c("Oceania","Africa","Americas") ~ "global",
                          TRUE ~ continent)) %>%
  left_join(nutrient_per_farms, by=c("species_group","region")) %>%
  mutate(P_excess=P_prod*tonnes_per_farm,
         N_excess=N_prod*tonnes_per_farm)


fish_raster_before <- fish_farms %>%
  filter(data_source=="Clawson et al., 2022") %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field=c("P_excess","N_excess"), fun="sum",
            background=0) #cells with no points get a 0

fish_raster_increase <- fish_farms %>%
  filter(data_source=="this_study") %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field=c("P_excess","N_excess"), fun="sum",
            background=0) #cells with no points get a 0

fish_raster_final <- fish_farms %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field=c("P_excess","N_excess"), fun="sum",
            background=0) #cells with no points get a 0


fish_P_raster <- c(fish_raster_before[["P_excess_sum"]] ,fish_raster_increase[["P_excess_sum"]] ,fish_raster_final[["P_excess_sum"]])
names(fish_P_raster) <- c("before","increase","final")

fish_N_raster <- c(fish_raster_before[["N_excess_sum"]] ,fish_raster_increase[["N_excess_sum"]] ,fish_raster_final[["N_excess_sum"]])
names(fish_N_raster) <- c("before","increase","final")

#### 2.1.2. Total N and P exposure values ####
## PHOSPHORUS
total_P_raster <- fish_P_raster + crustacean_P_raster + shrimp_P_raster + tuna_P_raster + salmon_P_raster
  # 99.9th quantile value
exp_P_threshold <- quantile(total_P_raster[["before"]][total_P_raster[["before"]] > 0] , probs = 0.999, na.rm = TRUE)
  #normalize by 99.9th quantile value
exp_P_raster <- total_P_raster/exp_P_threshold
exp_P_raster[exp_P_raster > 1] <- 1

## NITRATES
total_N_raster <- fish_N_raster + crustacean_N_raster + shrimp_N_raster + tuna_N_raster + salmon_N_raster
exp_N_threshold <- quantile(total_N_raster[["before"]][total_N_raster[["before"]] > 0] , probs = 0.999, na.rm = TRUE)
  #normalize by 99.9th quantile value
exp_N_raster <- total_N_raster/exp_N_threshold
exp_N_raster[exp_N_raster > 1] <- 1

## PHOSPHORUS + NITRATES
total_nutrient_raster <- total_N_raster + total_P_raster
exp_nutrient_threshold <- quantile(total_nutrient_raster[["before"]][total_nutrient_raster[["before"]] > 0] , probs = 0.999, na.rm = TRUE)
#normalize by 99.9th quantile value
exp_nutrient_raster <- total_nutrient_raster/exp_nutrient_threshold
exp_nutrient_raster[exp_nutrient_raster > 1] <- 1

## PHOSPHORUS + NITRATES PER MARICULTURE CATEGORY
nutrient_raster_increase_categories <- c(fish_N_raster[["increase"]]+fish_P_raster[["increase"]],
                                      crustacean_N_raster[["increase"]]+crustacean_P_raster[["increase"]],
                                      shrimp_N_raster[["increase"]]+shrimp_P_raster[["increase"]],
                                      tuna_N_raster[["increase"]]+tuna_P_raster[["increase"]],
                                      salmon_P_raster[["increase"]]+salmon_N_raster[["increase"]])
exp_nutrient_categories <- nutrient_raster_increase_categories / exp_nutrient_threshold 
names(exp_nutrient_categories) <- c("General marine fish","Non-shrimp crustaceans","Shrimps and prawns","Bluefin tuna","Salmonidae fish")

#### 2.2. Impact ####
#### 2.2.1. Impact across mariculture categories - WRITTEN ####
# table to store impact scores (summed across all pixels)
nutrient_impact_before_matrix <- habitat_vuln[1,] %>%
  mutate(across(-1, ~ NA))

nutrient_impact_increase_matrix <- habitat_vuln[1,] %>%
  mutate(across(-1, ~ NA))

nutrient_impact_final_matrix <- habitat_vuln[1,] %>%
  mutate(across(-1, ~ NA))

for(i in 2:ncol(habitat_vuln)){
  # loop over habitats
  this_habitat <- colnames(habitat_vuln)[i]
  this_vuln <- as.numeric(habitat_vuln[habitat_vuln$pressure=="nutrients",i]) # vulnerability of habitat i to organic pollution
    # if the habitat has 0 vulnerability to the pressure, can skip that combination
    if (this_vuln==0) {next}
    this_habitat_raster <- habitat_rasters[[this_habitat]]
    this_nutrient_impact_raster <- exp_nutrient_raster * this_habitat_raster * this_vuln
    saveRDS(this_nutrient_impact_raster, 
            paste("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/nutrient_pollution/impact_nutrient_final_",
                  "_",this_habitat,"_20Jan26.rds",sep=""))
    nutrient_impact_before_matrix[1,i] <- global(this_nutrient_impact_raster[["before"]], "sum", na.rm = TRUE)
    nutrient_impact_increase_matrix[1,i] <- global(this_nutrient_impact_raster[["increase"]], "sum", na.rm = TRUE)
    nutrient_impact_final_matrix[1,i] <- global(this_nutrient_impact_raster[["final"]], "sum", na.rm = TRUE)
}

write.csv(nutrient_impact_before_matrix, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/nutrient_pollution/nutrient_impact_before_matrix.csv")
write.csv(nutrient_impact_increase_matrix, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/nutrient_pollution/nutrient_impact_increase_matrix.csv")
write.csv(nutrient_impact_final_matrix, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/nutrient_pollution/nutrient_impact_final_matrix.csv")



#### 2.2.2. Impact per mariculture categories ####
nutrient_impact_increase_categories <- mariculture_vuln %>%
  mutate(across(-1, ~ NA))

for(i in 2:ncol(habitat_vuln)){
  # loop over habitats
  this_habitat <- colnames(habitat_vuln)[i]
  this_vuln <- as.numeric(habitat_vuln[habitat_vuln$pressure=="nutrients",i]) # vulnerability of habitat i to organic pollution
  # if the habitat has 0 vulnerability to the pressure, can skip that combination
  if (this_vuln==0) {next}
  
  for (k in 1:5){
    this_mariculture <- as.character(mariculture_vuln[k,1])
  this_habitat_raster <- habitat_rasters[[this_habitat]]
  this_exposure <- exp_nutrient_categories[[k]]
  this_nutrient_impact_raster <- this_exposure * this_habitat_raster * this_vuln
  nutrient_impact_increase_categories[k,i] <- global(this_nutrient_impact_raster, "sum", na.rm = TRUE)
  }
}  

#### 2.3. Figures ####
levels_habitat <- rev(c("pelagic","pelagic_deep","shallow_soft","soft_shelf","soft_slope","susp_feeder_reef","soft_deep","rocky_reef",      
                        "kelp_forest","hard_shelf","hard_slope","rocky_intertidal","intertidal_mud","beach","coral","seamounts",     
                        "seagrass","salt_marsh","hard_deep","mangroves"))

#### 2.3.1. Impacts across mariculture categories ####
nutrient_impact_before <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/nutrient_pollution/nutrient_impact_before_matrix.csv",
                                  row.names = 1) %>%
  pivot_longer(-pressure, names_to = "habitat", values_to = "score") %>%
  mutate(habitat=factor(habitat,levels=levels_habitat))

nutrient_impact_increase <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/nutrient_pollution/nutrient_impact_increase_matrix.csv",
                                   row.names = 1) %>%
  pivot_longer(-pressure, names_to = "habitat", values_to = "score") %>%
  mutate(habitat=factor(habitat,levels=levels_habitat))

nutrient_impact_final <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/nutrient_pollution/nutrient_impact_final_matrix.csv",
                                  row.names = 1) %>%
  pivot_longer(-pressure, names_to = "habitat", values_to = "score") %>%
  mutate(habitat=factor(habitat,levels=levels_habitat))

### STACK BARPLOT
mariculture_cat <-  c("#ffffcc","#ffeda0","#feb24c","#fd8d3c","#f03b20","#bd0026")
# before
ggplot(nutrient_impact_before, aes(x = score, y = habitat, fill = pressure)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  scale_fill_viridis_d() +
  theme_minimal() +
  labs(x = "final impacts", y = "",fill = "") 

# increase
ggplot(nutrient_impact_increase, aes(x = score, y = habitat, fill = pressure)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  scale_fill_viridis_d() +
  theme_minimal() +
  labs(x = "final impacts", y = "",fill = "") 

# before + increase
ggplot() +
  geom_bar(nutrient_impact_final,mapping=aes(x = score, y = habitat, fill = pressure),
           position="stack",stat="identity",fill="#fd8d3c",color="black",linewidth=0.1) +
  geom_bar(nutrient_impact_before,mapping=aes(x = score, y = habitat, fill = pressure),
           position="stack",stat="identity",fill="#ffeda0",color="black",linewidth=0.1) +
  theme_minimal() +
  labs(x = "final impacts", y = "",fill = "") 

# final
ggplot(nutrient_impact_final, aes(x = score, y = habitat, fill = pressure)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  scale_fill_viridis_d() +
  theme_minimal() +
  labs(x = "final impacts", y = "",fill = "") 



#### 2.3.2. Impacts per mariculture categories ####
mariculture_cat <-  c("#ffffcc","#ffeda0","#feb24c","#fd8d3c","#f03b20","#bd0026")
levels_pressure <- c("Bluefin tuna","General marine fish","Salmonidae fish",
                     "Unfed or algae fed bivalve molluscs", "Non-shrimp crustaceans","Shrimps and prawns")

nutrient_impact_increase_categories_fig <- nutrient_impact_increase_categories %>%
  pivot_longer(-species_group, names_to = "habitat", values_to = "score") %>%
  mutate(habitat=factor(habitat,levels=levels_habitat),
         species_group=factor(species_group,levels=levels_pressure))

ggplot(nutrient_impact_increase_categories_fig , aes(x = sqrt(score*100), y = habitat, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  scale_fill_manual(values=mariculture_cat)+
  theme_minimal() +
  labs(x = "increase in impacts (sqrt-transformed)", y = "",fill = "")

nutrient_impact_increase_summary <- nutrient_impact_increase_categories_fig %>%
  group_by(species_group) %>%
  summarize(score=sum(score,na.rm=T))

ggplot(nutrient_impact_increase_summary , aes(x = 1, y = sqrt(score*100), fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1) +
  scale_fill_manual(values=mariculture_cat)+
  theme_classic() +
  coord_flip() +
  labs(y = "changes in impacts (sqrt-transformed)", x = "",fill = "")


