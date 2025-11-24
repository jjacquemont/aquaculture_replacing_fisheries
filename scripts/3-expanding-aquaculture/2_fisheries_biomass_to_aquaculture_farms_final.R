#### load libraries and data ####
#------------------------------------------------------------------------------#
library(sf)
library(spatialEco)
library(tidyverse)
library(raster)
library(rgeos)
library(rmapshaper)
library(mapview)
library(here)

select <- dplyr::select


# load in crs, coastlines, eez, masks, country shapes, ports, depth, and rasters
source("src/template_raster.R")
source("src/general_fxns.R")

gadm_diss <- st_read("/home/shares/food-systems/Global_datasets/World_map/World_ISO_dissolve.shp")
gadm_full <- st_read("/home/shares/food-systems/Global_datasets/World_map/gadm36.shp")
land_mask <- raster("/home/shares/food-systems/Food_footprint/_raw_data/Aquaculture_locations/global_maps/land_mask.tif")
eez_mask <- raster("/home/shares/food-systems/Food_footprint/_raw_data/Aquaculture_locations/global_maps/eez_mask.tif")
eez_sf <- st_read("/home/shares/food-systems/Global_datasets/EEZ/eez_v10.shp")
coastline <- readRDS("/home/shares/food-systems/Food_footprint/_raw_data/Aquaculture_locations/global_maps/outline.rds")


blank_raster <- food_raster
blank_raster[] <- 1

the_crs <- crs(fake_raster, asText = TRUE)

# consider removing "L" HARB_SIZE_ points
ports_raw <- st_read("/home/shares/clean-seafood/raw_data/ports_data/Commercial_ports.shp") %>% 
  st_transform(the_crs)

# read in the aquaculture farms from Gage's work (both real and modeled)
original_farms <- read_csv("/home/shares/food-systems/Food_footprint/all_food_systems/dataprep/aquaculture/marine/all_marine_aquaculture_farms_sources_final.csv")
old_farms <- readRDS("/home/shares/aquaculture/ARF/aquaculture_farms_raw/all_modeled_marine_farms.rds")


tonnage_to_map <- read_csv("data/generated-data/aquaculture-mapping/aquaculture_mapping_biomass_totals.csv") %>% 
  filter(ISO3 != "CHA") %>%  #### FIX CHANNEL ISLAND 
  filter(ISO3 != "IMN") %>%  #### FIX ISLE OF MAN
  filter(ISO3 != "TKL") %>%  #### FIX TOKELAU
  rename(species_group = mapping_cat) %>% 
  mutate(species_group = case_when(species_group=="Marine fishes" ~ "General marine fish",
                                   species_group=="Tunas" ~ "Bluefin tuna",
                                   species_group=="Crustaceans" ~ "Non-shrimp crustaceans",
                                   species_group=="Bivalves" ~ "Unfed or algae fed bivalve molluscs",
                                   species_group=="Shrimps" ~ "Shrimps and prawns",
                                   species_group=="Salmonids"  ~ "Salmonidae fish"
                                   ))

tonnage_per_farms <- original_farms %>% 
  select(iso3c, country, species_group, tonnes_per_farm) %>% 
  #filter(source != "modeled") %>% # remove modeled farms
  group_by(species_group) %>% 
  summarize(avg_tonnes_per_farm = mean(tonnes_per_farm))


#### add in land mask and arctic mask ####
#------------------------------------------------------------------------------#
inverted_land <- land_mask
inverted_land[is.na(inverted_land[])] <- .5
inverted_land[inverted_land[]==1] <- NA
inverted_land[inverted_land[]==.5] <- 1



# create arctic raster 
arctic_raster <- raster("/home/shares/food-systems/Aquaculture_mapping/latitude_abs.tif")
crs(arctic_raster) <- crs(fake_raster)
m <- c(-1000, -66, 1, 1000, 66, 1,  -66, 66, NA)
rclmat <- matrix(m, ncol=3, byrow=TRUE)
arctic_raster <- reclassify(arctic_raster, c(66,Inf, NA, 0,66,1))

arctic_fixed <- resample(arctic_raster, blank_raster, method = "ngb")

arctic_fixed <- inverted_land + arctic_fixed
arctic_fixed[arctic_fixed[]==2] <- 1



#check each country has data for each replacement target and create 0s for those where not TRUE
targets_by_country <- tonnage_to_map %>% 
  group_by(ISO3, country_name) %>% 
  reframe(n_targets = unique(prop_target)) %>% 
  group_by(ISO3, country_name) %>% 
  reframe(n_rows = n()) %>% 
  filter(n_rows!=10) #slovenia has only 8 - adjust 'tonnage_to_map' for slovenia to have 0s


tonnage_to_map <- bind_rows(tonnage_to_map, 
                            tibble(ISO3 = "SVN", 
                                   country_name = "Slovenia", 
                                   species_group = "General marine fish", 
                                   prop_target = c(0.1, 0.2), 
                                   lost_catch_totals = 0))




#### Run the loop ####
#------------------------------------------------------------------------------#

#turn off spherical geometry
sf_use_s2(FALSE)

for (i in 115:length(unique(tonnage_to_map$ISO3))) {
  
  ## 1.a get country shape file
  this_iso3 <- unique(tonnage_to_map$ISO3)[i]
  
  set.seed(001)
  
  
  this_country <- gadm_full %>% 
    filter(GID_0 == this_iso3) %>% 
    group_by(GID_0) %>% 
    st_union() %>% # union all touching polygons
    sf::st_as_sf() %>%
    ungroup()
  #select(GID_0) %>% 
 
  
  ## 1.b get eez
  this_eez <- eez_sf %>% 
    filter(ISO_Ter1 == this_iso3) %>% 
    group_by(ISO_Ter1)%>% 
    st_union() %>% 
    sf::st_as_sf() %>% 
    ungroup() 
  
  ## 1.c both country and eez
  this_area <- this_country %>% 
    bind_rows(this_eez)
  
  ## 1.d get bounding box
  this_bbox <- st_bbox(this_area)
  
  ## 1.e filter for ports and coast line of this country
  this_coast <- this_country %>%
    st_union() %>% # union all touching polygons
    sf::st_as_sf() %>%
    st_cast("MULTILINESTRING") # Cast to a multilinestring
  
  
  this_simplified_coast <- this_coast %>% 
    ms_simplify()
  
  
  #this_coast <- st_crop(coastline, this_bbox)
  these_ports <- st_crop(ports_raw, this_bbox) # could be filtered by eez
  
  ## 1.f crop down the rasters
  this_raster_area <- crop(fake_raster, this_eez)
  this_eez_mask <- crop(fake_raster, this_eez) 
  
  # 2 Calculate the dist to shore, port, and pull depth
  
  ## 2.a prep the coasts, ports, and eez to spatial points 
  this_raster_points <- as(this_eez_mask, "SpatialPoints")
  
  dis_to_port_rast <- distanceFromPoints(this_raster_area, these_ports) # check units 
  port_test_rast <- dis_to_port_rast
  port_test_rast[port_test_rast >35000 ] <- NA # this is the cut off of distance to port
  suitability_rast <- port_test_rast+arctic_fixed
  
  
  this_coast_meters <- st_transform(this_simplified_coast, crs = "+proj=moll") %>% ## transform to a crs that can buffer in meters 
    st_buffer(dist = 200) %>% # buffer in meters km 
    st_cast("MULTILINESTRING") %>% 
    st_transform(crs = crs(the_crs)) %>%  # 
    st_difference(this_country) %>% 
    mutate(info = "names")
  
  this_cell_polygons <- rasterToPolygons(suitability_rast)%>% 
    st_as_sf() %>% 
    st_union()%>% 
    sf::st_as_sf()
  
  this_suitable_coast <- st_intersection(this_coast_meters, this_cell_polygons) %>% 
    st_collection_extract("LINESTRING") %>% 
    as_Spatial()
  
  
  #### making points for each prop target ####
  #------------------------------------------------------------------------------#
  
  
  for (j in 1:length(unique(tonnage_to_map$prop_target))) {
    
    
    this_prop_target <- unique(tonnage_to_map$prop_target)[j]
    
    this_prop_target_char <- this_prop_target*100
    print(this_prop_target)
    
    these_tonnes <- tonnage_to_map %>%
      filter(prop_target == this_prop_target &
               ISO3 == this_iso3) %>% 
      left_join(tonnage_per_farms, by= "species_group") %>% 
      group_by(ISO3, country_name) %>% 
      nest() %>% 
      mutate(production_transferred_to_aquaculture = map(data, assign_non_farmed_species_biomass)) %>% 
      unnest(c(data, production_transferred_to_aquaculture)) %>% 
      mutate(number_farms = ceiling(production_transferred_to_aquaculture/avg_tonnes_per_farm)) %>% 
      drop_na(number_farms)
    
    
    this_farm_number <- sum(these_tonnes$number_farms)
    
    print(this_farm_number)
    
    if (this_farm_number == 0) next
    ####
    
    this_type_vector <- these_tonnes %>%
      group_by(species_group) %>% 
      expand(types = seq(1:number_farms)) %>%
      pull(species_group) %>% 
      sample()
    
    this_farm_points <- sp::spsample(this_suitable_coast, n=(this_farm_number+1)*100, type = "random") %>% 
      sf::st_as_sf() %>% 
      sample_n(this_farm_number) %>% 
      mutate(
        iso3 = this_iso3,
        type = this_type_vector
      )
    
    if (nrow(this_farm_points) != this_farm_number) break
    
    write_rds(this_farm_points, paste0("/home/shares/aquaculture/ARF/aquaculture_farms_raw/temp_data/aqua_farms_", this_prop_target_char,"/",this_iso3,   ".rds"))
    
    
  }
  
  print(paste0(this_iso3, " has been saved"))
  
}




#rename files to include replacement percentages for binding later

file_dirs <- list.dirs("/home/shares/aquaculture/ARF/aquaculture_farms_raw/temp_data")
file_dirs <- file_dirs[-1]

file_names <- file_dirs %>% map(list.files)


for(i in 1:length(file_dirs)){
  
  this_replacement <- parse_number(file_dirs[i])
  
  these_files <- file_names[[i]]
  
  for(j in 1:length(these_files)){
      
    this_file <- these_files[j]
    
    if(!grepl("[[:digit:]]", this_file)){
    
    file.rename(from = paste0(file_dirs[i],"/", this_file), 
                                      to = sprintf(paste0(file_dirs[i],"/",tools::file_path_sans_ext(this_file),"_%s.rds"), this_replacement))
    }
  }
}
    

# bind the replacement files by replacement target and country

all_results_dir <- file.path("/home/shares/aquaculture/ARF/aquaculture_farms_raw/temp_data")#files directory

results_files <- dir(dir(file.path(all_results_dir), full.names = TRUE), full.names = TRUE) #get all files


all_farms <- 
  bind_rows(
  
  replacement <-
    map_df(results_files, ~readRDS(.x) %>% 
             mutate(replacement = str_match(.x, "aqua_farms_(.*?)/")[,2])) %>% 
    rename(iso3c = iso3,
           species_group = type) %>% 
    mutate(data_type = "modeled locations",
           country = countrycode::countrycode(iso3c, origin = "iso3c", destination = "country.name", warn=TRUE),
           replacement = replacement %>% as.double) %>% 
    left_join(tonnage_per_farms %>% rename(tonnes_per_farm = avg_tonnes_per_farm), by="species_group"),
  
  original <- 
    original_farms %>% 
    mutate(replacement = 0) %>% 
    select(-c(data_type_2, details, data_source, data_year)) %>% 
    st_as_sf(coords = c("X", "Y"))
) %>% 
  select(iso3c, country, species_group, tonnes_per_farm, replacement, data_type, geometry) %>% 
  arrange(country, replacement)
  


saveRDS(object = all_farms, 
        file = here("data/generated-data/aquaculture-mapping/farms_for_original_and_all_replacement_targets.rds"))

saveRDS(object = all_farms, 
        file = file.path("/home/shares/aquaculture/ARF/aquaculture_farms_raw/farms_for_original_and_all_replacement_targets.rds"))





#### ADD in tonnages ####
#------------------------------------------------------------------------------#

farm_numbers <- all_farms %>% 
  st_set_geometry(NULL) %>% 
  group_by(iso3c, species_group) %>% 
  summarize(number_of_farms = n())



fao <- read_csv("data/fao_aquaculture_clean.csv") %>% 
  dplyr::select(country, iso3c) %>% 
  distinct()


total_tonnages <- read_csv("marine/STEP1_species_groups/int/tonnes_per_country_group.csv") %>% 
  left_join(fao) %>%
  mutate(type = case_when(
    aq_group == "salmonids" ~ "salmon",
    aq_group == "bivalves" ~ "bivalve",
    aq_group == "shrimps_prawns" ~ "shrimp",
    
    aq_group == "marine_fish_general" ~ "marine_fish_general",
    aq_group == "crustaceans" ~ "crustaceans",
    aq_group == "tuna" ~ "tuna"
    
  )) %>% 
  dplyr::select(-aq_group) %>% 
  left_join(farm_numbers) %>% 
  left_join(n_placed_known) %>% 
  mutate(tonnage_per_farm = total_tonnes/number_of_farms)


#### Rasterize ####
#------------------------------------------------------------------------------#


read_csv("marine/STEP1_species_groups/int/tonnes_per_country_group.csv")

rasterized_tonnage <- rasterize(all_farms, 
                                blank_raster, 
                                field = "avg_tonnes_per_farm", 
                                fun = sum)



