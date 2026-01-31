library(data.table)
library(janitor)
library(tidyverse)
library(raster)
library(RColorBrewer)
library(furrr)
library(rnaturalearth)

#### 0. Downloads ####
world_shp <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf") %>%
  sf::st_transform(crs = gp_proj4) #reproject 

bbox_proj <- rnaturalearth::ne_download(scale = 50, type = "wgs84_bounding_box",
                                       category = "physical", returnclass = "sf") %>%
  sf::st_transform(crs = crs_proj) 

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
tonnage_per_farms <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/Aquaculture_Clawson_22/tonnage_per_farm_category.csv") 

nutrient_per_farms <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/mariculture_nutrients.csv",
                               skip=1) 

farm_locations <- 
  readRDS("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/all_farms_1_16Dec25.rds")  %>%
  # add continent info
  mutate(continent = countrycode(sourcevar = iso3c, origin = "iso3c", destination = "continent"))

farm_habitat <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/mariculture_habitat.csv",
                         skip=1) 

mariculture_vuln <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/mariculture_vuln.csv",
                             skip=1) 

habitat_vuln <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/habitat_vuln.csv")%>%
  # rescale from 0 to 4 to 0 to 1
  mutate(across(where(is.numeric), ~ . / 4))

seafood_emission <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/seafood_emissions.csv")


#### 1. Habitat disturbance ####
#### 1.1. Computing impacts scores ####
#### STEPS
# 1. assign tropical vs. temperate climate to each farm point
# 2. calculate total area impacted by each farm 
# 3. assign habitats to each farm category x climate
# 4. multiply by vulnerability score to obtain impact 
# 5. calculate total impact before and after expansion 
    # to obtain values of increases in impacts 

# 1. assign tropical vs. temperate climate to each farm point
farm_area <- farm_locations %>%
  mutate(lat=st_coordinates(.)[, 2]) %>%
  as.tibble() %>%
  mutate(climate=case_when(lat>33 ~ "temperate",
                           lat< -33 ~ "temperate",
                           TRUE ~ "tropical")) %>%
  group_by(climate,data_source,species_group) %>%
  summarize(nb_farms=n()) %>%
  # 2. calculate total area impacted by each farm 
  left_join(tonnage_per_farms,by=c("species_group")) %>%
  mutate(total_area_km2=nb_farms*avg_area_km2)

# 3. multiply habitat allocation (0 to 1) by total farm area 
habitat_exposure <- farm_habitat %>%
  left_join(farm_area %>% dplyr::select(climate, data_source, species_group, total_area_km2),
            by=c("climate","species_group")) %>%
  mutate(across(3:22, ~ .x * total_area_km2)) %>%
  group_by(data_source,species_group)%>%
  summarize(across(where(is.numeric), ~ sum(.x))) %>%
  dplyr::select(-total_area_km2) %>%
  ungroup()

# 3.1. Before expansion exposure
habitat_exposure_before <- habitat_exposure %>%
  filter(data_source=="Clawson et al., 2022")

# 3.2. After expansion exposure
habitat_exposure_after <- habitat_exposure %>%
  group_by(species_group) %>%
  summarize(across(where(is.numeric), ~ sum(.x))) %>%
  ungroup()

# 3.3. Increase in exposure
habitat_exposure_increase <- habitat_exposure %>%
  filter(data_source=="this_study")

# 4. Multiply by vulnerability scores to obtain impact matrix

# 4.1. Habitat impact before
impact_habitat_before <- mariculture_vuln %>%
  # makes sure that the order of tables we are multiplying is the same
  left_join(habitat_exposure_before, 
             by=c("species_group"),suffix = c("_vuln","_exp")) %>%
  # multiply vulnerability scores with habitat exposure
  mutate(across(ends_with("_vuln"),
    ~ .x * get(sub("_vuln","_exp",cur_column())),
    .names="{sub('_vuln','_impact',.col)}"))

# 4.2. Habitat impact after
impact_habitat_after <- mariculture_vuln %>%
  # makes sure that the order of tables we are multiplying is the same
  left_join(habitat_exposure_after, 
            by=c("species_group"),suffix = c("_vuln","_exp")) %>%
  # multiply vulnerability scores with habitat exposure
  mutate(across(ends_with("_vuln"),
                ~ .x * get(sub("_vuln","_exp",cur_column())),
                .names="{sub('_vuln','_impact',.col)}"))

# 4.3. Habitat impact increase
impact_habitat_increase <- mariculture_vuln %>%
  # makes sure that the order of tables we are multiplying is the same
  left_join(habitat_exposure_increase, 
            by=c("species_group"),suffix = c("_vuln","_exp")) %>%
  # multiply vulnerability scores with habitat exposure
  mutate(across(ends_with("_vuln"),
                ~ .x * get(sub("_vuln","_exp",cur_column())),
                .names="{sub('_vuln','_impact',.col)}"))


#### 1.2. Graph representations ####
levels_mariculture <- c("Bluefin tuna","General marine fish","Salmonidae fish",
                        "Unfed or algae fed bivalve molluscs", "Non-shrimp crustaceans","Shrimps and prawns")

levels_habitat <- c("pelagic_deep","seamounts","hard_deep","soft_deep","hard_slope","soft_slope",      
                    "coral","beach","hard_shelf","soft_shelf","rocky_reef","kelp_forest",     
                    "susp_feeder_reef","shallow_soft","seagrass","rocky_intertidal","pelagic","salt_marsh",    
                    "intertidal_mud","mangroves")

#### 1.2.1. Increases in impacts ####
heatmap_impact_increase <- impact_habitat_increase %>%
  dplyr::select(species_group,ends_with("impact")) %>%
  rename_with(~ sub("_impact", "", .x), ends_with("_impact")) %>%
  pivot_longer(-species_group,
               names_to = "habitat",
               values_to = "score") %>%
  mutate(score = ifelse(score == 0, NA, score)) %>%
  group_by(habitat) %>%
  mutate(total_impact_hab=sum(score,na.rm=T))%>%
  ungroup() %>%
  arrange(desc(total_impact_hab)) %>%
  mutate(habitat=factor(habitat,levels=levels_habitat),
         species_group=factor(species_group,levels=levels_mariculture))

write.csv(heatmap_impact_increase,"/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/aqua_habitat_dest_summary_15Jan26.csv")

graph_impact_increase_summary <- heatmap_impact_increase %>%
  group_by(species_group) %>%
  summarize(score=sum(score,na.rm=T))%>%
  arrange(desc(score))

### HEATMAP
ggplot(heatmap_impact_increase, aes(x = species_group, y = habitat, fill = score)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(x = "pressure", y = "habitat",fill = "impacts increase") +
  scale_x_discrete(position = "top")

### STACK BARPLOT
ggplot(heatmap_impact_increase, aes(x = score, y = habitat, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1) +
  scale_fill_viridis_d() +
  theme_minimal() +
  labs(x = "increase in impacts", y = "",fill = "mariculture category") 

ggplot(graph_impact_increase_summary, aes(x = 1, y = score, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1) +
  scale_fill_viridis_d() +
  theme_classic() +
  coord_flip()

#### 1.2.2. Total impacts ####
heatmap_impact_total <- impact_habitat_after %>%
  pivot_longer(-species_group,
               names_to = "habitat",
               values_to = "score") %>%
  mutate(score = ifelse(score == 0, NA, score)) %>%
  group_by(habitat) %>%
  mutate(total_impact_hab=sum(score,na.rm=T))%>%
  ungroup() %>%
  arrange(desc(total_impact_hab)) %>%
  mutate(habitat=factor(habitat,levels=levels_habitat),
      species_group=factor(species_group,levels=levels_mariculture)) 

graph_impact_total_summary <- heatmap_impact_total %>%
  group_by(species_group) %>%
  summarize(score=sum(score,na.rm=T))

### HEATMAP
ggplot(heatmap_impact_total, aes(x = species_group, y = habitat, fill = score)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(x = "pressure", y = "habitat",fill = "impacts increase") +
  scale_x_discrete(position = "top")

### STACK BARPLOT
ggplot(heatmap_impact_total, aes(x = score, y = habitat, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1) +
  scale_fill_viridis_d() +
  theme_minimal() +
  labs(x = "total impacts after", y = "",fill = "mariculture category") 

ggplot(graph_impact_total_summary, aes(x = 1, y = score, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1) +
  scale_fill_viridis_d() +
  theme_classic() +
  coord_flip()




#### 1.2.3. Initial impacts ####
heatmap_impact_before <- impact_habitat_before %>%
  pivot_longer(-species_group,
               names_to = "habitat",
               values_to = "score") %>%
  mutate(score = ifelse(score == 0, NA, score)) %>%
  group_by(habitat) %>%
  mutate(total_impact_hab=sum(score,na.rm=T))%>%
  ungroup() %>%
  arrange(desc(total_impact_hab)) %>%
  mutate(habitat=factor(habitat,levels=levels_habitat),
         species_group=factor(species_group,levels=levels_mariculture)) 

graph_impact_before_summary <- heatmap_impact_before %>%
  group_by(species_group) %>%
  summarize(score=sum(score,na.rm=T))

### HEATMAP
ggplot(heatmap_impact_total, aes(x = species_group, y = habitat, fill = score)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(x = "pressure", y = "habitat",fill = "impacts increase") +
  scale_x_discrete(position = "top")

### STACK BARPLOT
ggplot(heatmap_impact_before, aes(x = score, y = habitat, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1) +
  scale_fill_viridis_d() +
  theme_minimal() +
  labs(x = "current impacts", y = "",fill = "mariculture category") 

ggplot(graph_impact_before_summary, aes(x = 1, y = score, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1) +
  scale_fill_viridis_d() +
  theme_classic() +
  coord_flip()




#### 2. Nutrient pollution ####
## STEPS
# 2.1.1. Compute N and P excess in each cell for each mariculture category
# 2.1.2. Sum values of N and P across raster layers
        # & normalize by 99.9th percentile
# 2.1.3. Multiply by habitat layer presence and sensitivity 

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
#### 2.2. Impact across mariculture categories ####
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



#### 2.2. Impact per mariculture categories ####
nutrient_impact_increase_categories <- mariculture_vuln%>%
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

#### 3. Carbon emissions ####
N20_emissions <- 0.791 # kg CO2 eq / kg live fish

aqua_emissions <- seafood_emission %>%
  filter(! System %in% c("Raceway","Recirculating tanks")) %>%
  mutate(GHG_midpoint=(GHG_Low+GHG_High)/2) %>%
  group_by(`Common Name`,species_group) %>%
  summarize(GHG_avg=mean(GHG_midpoint)) %>%
  group_by(species_group) %>%
  summarize(GHG_avg=mean(GHG_avg)) %>%
  # non-shrimp crustaceans are assigned the same value as shrimps 
  bind_rows(tibble(species_group = "Non-shrimp crustaceans", GHG_avg = 4.35)) %>%
  #ungroup() %>%
  # add nitrification-related emissions
  mutate(tot_GHG_avg=GHG_avg+as.numeric(N20_emissions))

aqua_infarm_emissions <- seafood_emission %>%
  filter(! System %in% c("Raceway","Recirculating tanks")) %>%
  mutate(GHG_midpoint=(GHG_Low+GHG_High)/2*`% Energy`/100) %>%
  group_by(`Common Name`,species_group) %>%
  summarize(GHG_avg=mean(GHG_midpoint)) %>%
  group_by(species_group) %>%
  summarize(GHG_avg=mean(GHG_avg))

levels_mariculture <- c("Bluefin tuna","General marine fish","Salmonidae fish",
                        "Unfed or algae fed bivalve molluscs", "Non-shrimp crustaceans","Shrimps and prawns")

increased_emissions_aqua <- farm_locations %>%
  as.tibble() %>%
  filter(data_source=="this_study") %>%
  group_by(species_group) %>%
  summarize(nb_farms=n()) %>%
  left_join(tonnage_per_farms,by=c("species_group")) %>%
  mutate(total_tonnage=nb_farms*avg_tonnes_per_farm) %>%
  left_join(aqua_emissions,by=c("species_group")) %>%
  # tonnage * 1000 (kg) * (kg CO2 / kg fish produced)
  mutate(tot_GHG_kg=total_tonnage*tot_GHG_avg*1000,
         tot_GHG_Mtonne=tot_GHG_kg/10^9,
         species_group=factor(species_group,levels=levels_mariculture))
  

#### 3.2. GHG figure ####

mariculture_cat <-  c("#ffffcc","#ffeda0","#feb24c","#fd8d3c","#f03b20","#bd0026")

ggplot(increased_emissions_aqua , aes(x = 1, y = tot_GHG_Mtonne, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  coord_flip() +
  scale_fill_manual(values=mariculture_cat)+
  theme_minimal() +
  labs(x = "increase in impacts (sqrt-transformed)", y = "",fill = "")

