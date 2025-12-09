#### 0. load libraries and data ####
library(sf)
library(terra)
library(spatialEco)
library(tidyverse)
library(raster)
#library(rgeos)
library(rmapshaper)
library(mapview)

# load in crs, coastlines, eez, masks, country shapes, ports, depth, and rasters
source("/home/jacquemont/AquacultureToSaveTheWorld/src/template_raster.R")
source('/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/disaggregation_Casey/common_fxns.R')

# load in crs
the_crs <- crs(fake_raster, asText = TRUE)
blank_raster <- food_raster
blank_raster[] <- 1

# load in coastlines, eez, country shapes, ports, depth
gadm_diss <- st_read("/home/shares/food-systems/Global_datasets/World_map/World_ISO_dissolve.shp") #countries boundary (land)
gadm_full <- st_read("/home/shares/food-systems/Global_datasets/World_map/gadm36.shp")
land_mask <- raster("/home/shares/food-systems/Food_footprint/_raw_data/Aquaculture_locations/global_maps/land_mask.tif")
eez_mask <- raster("/home/shares/food-systems/Food_footprint/_raw_data/Aquaculture_locations/global_maps/eez_mask.tif")
eez_sf <- st_read("/home/shares/food-systems/Global_datasets/EEZ/eez_v10.shp")
coastline <- readRDS("/home/shares/food-systems/Food_footprint/_raw_data/Aquaculture_locations/global_maps/outline.rds")

# consider removing "L" HARB_SIZE_ points
ports_raw <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/world_port_index/UpdatedPub150.csv") %>% 
  janitor::clean_names() %>%
  select(oid, main_port_name, harbor_size, harbor_use,longitude,latitude) %>%
  filter(!harbor_use=="Military") %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = the_crs)

# read in the aquaculture farms from Gage's work (both real and modeled)
original_farms <- read_csv("/home/shares/food-systems/Food_footprint/all_food_systems/dataprep/aquaculture/marine/all_marine_aquaculture_farms_sources_final.csv")
tonnage_per_farms <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/Aquaculture_Clawson_22/tonnage_per_farm_category.csv") 

# read in files written in the previous analysis step with catches to be replaced
tonnage_to_map <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/farm_categories_1.csv") %>% 
  mutate(species_group = case_when(mapping_cat=="Marine fishes" ~ "General marine fish",
                                   mapping_cat=="Tunas" ~ "Bluefin tuna",
                                   mapping_cat=="Crustaceans" ~ "Non-shrimp crustaceans",
                                   mapping_cat=="Bivalves" ~ "Unfed or algae fed bivalve molluscs",
                                   mapping_cat=="Shrimps" ~ "Shrimps and prawns",
                                   mapping_cat=="Salmonids"  ~ "Salmonidae fish")) %>%
  # add correspondence between country names and country ISO coded
  left_join(read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/country_codes/watson_country_to_code.csv") %>%
              group_by(watson_name) %>%  slice(1) %>%  ungroup() %>% dplyr::select(watson_name, GFW_country_code,group_with), # keep the first country code when multiple present
            by=c("fao_name"="watson_name")) %>%
  rename(iso3c=GFW_country_code) %>%
  mutate(iso3c=case_when(!is.na(group_with)~group_with, # groups some territories with their country (e.g., Channel Islands)
                         TRUE ~ iso3c)) %>%
  group_by(iso3c, species_group, mapping_cat,target_level) %>%
  summarize(catch_drop=sum(catch_drop)) %>%
  filter(iso3c!="UNKNOWN") # removes 671 tons of farmable catch

# test correspondence with iso codes from the Clawson 2022 aquaculture dataset
  # East Timor is not present in the Clawson dataset, excludes 9 tons of dropped catch
unique(tonnage_to_map$iso3c)[which(!(unique(tonnage_to_map$iso3c) %in% unique(gadm_full$GID_0)))]

tonnage_to_map <-tonnage_to_map  %>%
  filter(iso3c!="TMP")

## add in land mask and arctic mask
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
#targets_by_country <- tonnage_to_map %>% 
 # group_by(fao_name) %>% 
  #reframe(n_targets = unique(prop_target)) %>% 
  #group_by(ISO3, country_name) %>% 
  #reframe(n_rows = n()) %>% 
  #filter(n_rows!=10) #slovenia has only 8 - adjust 'tonnage_to_map' for slovenia to have 0s


#tonnage_to_map <- bind_rows(tonnage_to_map, 
 #                           tibble(ISO3 = "SVN", 
  #                                 country_name = "Slovenia", 
   #                                species_group = "General marine fish", 
    #                               prop_target = c(0.1, 0.2), 
     #                              lost_catch_totals = 0))




#### Run the loop ####
#------------------------------------------------------------------------------#

#turn off spherical geometry
sf_use_s2(FALSE)

# for (i in 115:length(unique(tonnage_to_map$fao_name))) {
for (i in 142:length(unique(tonnage_to_map$iso3c))) {
  this_iso3 <- unique(tonnage_to_map$iso3c)[i]
  #set.seed(001)
  
  ## 1.a get country shape file
  this_country <- gadm_full %>% 
    filter(GID_0 == this_iso3) %>% 
    group_by(GID_0) %>% 
    st_union() %>% # union all touching polygons
    sf::st_as_sf() %>%
    ungroup()
  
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
  
  # 2 Calculate the dist to shore and port
  ## 2.a filter suitable coastal area for aquaculture: < 200 m from shore 
  coastal_dist_suitability <- this_country %>%
    st_union() %>%
    sf::st_as_sf() %>%
    st_cast("MULTILINESTRING") %>% 
    ms_simplify() %>%
    st_transform(this_simplified_coast, crs = "+proj=moll") %>% ## transform to a crs that can buffer in meters 
    st_buffer(dist = 200) %>% # buffer in meters
    st_cast("MULTILINESTRING") %>% 
    st_transform(crs = crs(the_crs)) %>%
    st_difference(this_country) %>% 
    mutate(info = "names")
  
  ## 2.b. filter distance from ports + arctic crop out
  this_raster_area <- crop(fake_raster, this_eez)
  these_ports <- st_crop(ports_raw, this_bbox) 
  
  dis_to_port_rast <- distanceFromPoints(this_raster_area, these_ports) # distance are in meters
  dis_to_port_rast[dis_to_port_rast >35000 ] <- NA # cut off distance to port: < 35km
  
  port_dist_suitability <- (dis_to_port_rast+arctic_fixed) %>% # filters distance to port + outside of arctic
    raster::rasterToPolygons() %>% 
    st_as_sf() %>% 
    st_union()%>% 
    sf::st_as_sf()
  
  ## 2.b. filter distance from ports + arctic crop out
  # suitable coast = < 35km from ports, outside arctic, and within 200 m from coast 
  this_suitable_coast <- st_intersection(coastal_dist_suitability, port_dist_suitability) %>% 
    st_collection_extract("LINESTRING") %>% 
    as_Spatial()

#}
  
  ## making points for each prop target

  #for (j in 1:length(unique(tonnage_to_map$prop_target))) {
    
    #this_prop_target <- unique(tonnage_to_map$prop_target)[j]
  this_prop_target <- 1
    
    these_tonnes <- tonnage_to_map %>%
      filter(target_level == this_prop_target &
               iso3c == this_iso3) %>% 
      left_join(tonnage_per_farms, by= "species_group") %>% 
      #group_by(iso3c, fao_name) %>% 
      #nest() %>% 
      #mutate(production_transferred_to_aquaculture = map(data, assign_non_farmed_species_biomass)) %>% 
      #unnest(c(data, production_transferred_to_aquaculture)) %>% 
      mutate(number_farms = case_when(catch_drop>=1 ~ ceiling(catch_drop/avg_tonnes_per_farm), #rounds to upper integer
                                      catch_drop/avg_tonnes_per_farm<1 ~0 )) %>% 
      drop_na(number_farms)
    
    this_farm_number <- sum(these_tonnes$number_farms)
    
    print(paste("total additional farms for",these_tonnes$iso3c[1], "is", this_farm_number))
    
    if (this_farm_number == 0) next
    ####
    
    ## creates a vector of strings with the farm categories, with as many repetition
      # of each category as number of farms for that category
    this_farm_category_vector <- these_tonnes %>%
      filter(number_farms!=0)%>%
      group_by(species_group) %>% 
      expand(types = seq(1:number_farms)) %>%
      pull(species_group) %>% 
      sample()
    
    ## create (n+1)*100 points in the suitable coast area and samples farm locations among these
    this_farm_points <- sp::spsample(this_suitable_coast, n=(this_farm_number+1)*100, type = "random") %>% 
      sf::st_as_sf() %>% 
      sample_n(this_farm_number) %>% 
      mutate(iso3 = this_iso3,
        type = this_farm_category_vector,
        target_level=this_prop_target)
    
    if (nrow(this_farm_points) != this_farm_number) break
    
    write_rds(this_farm_points, paste0("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/modelled_farms/new_farms",
                                       this_prop_target, this_iso3,   ".rds"))
    
 # }
  
  print(paste0(this_iso3, " has been saved"))
  
}


# bind the replacement files by replacement target and country

results_files <- dir(file.path("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/modelled_farms/"),
                     full.names = TRUE) #get all files

all_farms <- bind_rows(
  replacement <-as.data.frame(map_df(results_files, ~readRDS(.x))) %>% 
    rename(iso3c = iso3,
           species_group = type) %>% 
    mutate(data_type = "modeled locations (this study)",
           data_source="this_study") %>% 
    left_join(tonnage_per_farms %>% rename(tonnes_per_farm = avg_tonnes_per_farm),
              by="species_group"),
  
  original <-as.data.frame(original_farms) %>% 
    mutate(target_level = 0,
           data_type=case_when(data_type=="known locations" ~ "known locations (Clawson et al., 2022)",
                               data_type=="modeled locations, known number of farms" ~ "modelled locations (Clawson et al., 2022)",
                               TRUE ~ data_type),
           data_source="Clawson et al., 2022") %>% 
    dplyr::select(-c(data_type_2, details, data_year)) %>% 
    st_as_sf(coords = c("X", "Y"), crs = 4326) %>% 
    dplyr::select(iso3c, species_group, target_level, data_type, data_source,tonnes_per_farm, geometry)) %>% 
    arrange(iso3c, target_level)

## global map
ggplot()+
  geom_sf(data=st_as_sf(all_farms), aes(color=data_source,alpha=data_source),size=0.5)+
  scale_color_manual(values=c("gold","#00A9FF"))+
  scale_alpha_manual(values = c(1,0.4))+
  geom_sf(data=st_as_sf(gadm_diss))+
  #scale_fill_continuous()+
  coord_sf(expand=TRUE)+
  theme_classic()

## Japan
#japan_map <- st_crop(gadm_diss,st_bbox(all_farms %>% filter(iso3c=="JPN"))) 

ggplot()+
  geom_sf(data=st_as_sf(all_farms %>% filter(iso3c=="JPN")),
          aes(color=data_source,alpha=data_source),size=2)+
  scale_color_manual(values=c("gold","#00A9FF"))+
  scale_alpha_manual(values = c(1,0.4))+
  #geom_sf(data=st_as_sf(japan_map))+
  geom_sf(data=st_as_sf(gadm_full%>% filter(GID_0=="JPN")))+
  #scale_fill_continuous()+
  #coord_sf(expand=TRUE)+
  theme_classic()

## France
#japan_map <- st_crop(gadm_diss,st_bbox(all_farms %>% filter(iso3c=="JPN"))) 

ggplot()+
  geom_sf(data=st_as_sf(all_farms %>% filter(iso3c=="FRA")),
          aes(color=data_source,alpha=data_source),size=2)+
  scale_color_manual(values=c("gold","#00A9FF"))+
  scale_alpha_manual(values = c(1,0.4))+
  #geom_sf(data=st_as_sf(japan_map))+
  geom_sf(data=st_as_sf(gadm_full%>% filter(GID_0=="FRA")))+
  #scale_fill_continuous()+
  #coord_sf(expand=TRUE)+
  theme_classic()

## Mexico
#japan_map <- st_crop(gadm_diss,st_bbox(all_farms %>% filter(iso3c=="JPN"))) 

ggplot()+
  geom_sf(data=st_as_sf(all_farms %>% filter(iso3c=="MEX")),
          aes(color=data_source,alpha=data_source),size=2)+
  scale_color_manual(values=c("gold","#00A9FF"))+
  scale_alpha_manual(values = c(1,0.4))+
  #geom_sf(data=st_as_sf(japan_map))+
  geom_sf(data=st_as_sf(gadm_full%>% filter(GID_0=="MEX")))+
  #scale_fill_continuous()+
  #coord_sf(expand=TRUE)+
  theme_classic()

saveRDS(object = all_farms, "home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/all_farms_1_8Dec25.rds")



#### Spatial representation of aquaculture tonnage

rasterized_tonnage <- terra::rasterize(st_as_sf(all_farms), blank_raster, field = "tonnes_per_farm", 
                                fun = sum)
plot(log(rasterized_tonnage))


#### Summary stats on added farms ####

## Existing and additional farms per country
all_farms_tots <- all_farms %>%
  group_by(iso3c,data_source) %>%
  summarize(nb_farms=n()) %>%
  group_by(iso3c) %>%
  mutate(tot_farms=sum(nb_farms)) %>%
  ungroup() %>%
  arrange(desc(tot_farms)) %>%
  mutate(iso3c=factor(iso3c,levels=rev(unique(iso3c))),
         data_source=factor(data_source,levels=rev(c("Clawson et al., 2022","this_study"))))

ggplot(all_farms_tots[1:80,]) +
  geom_bar(position="stack",stat="identity",
           aes(x=iso3c,y=nb_farms,fill=data_source), color="black",linewidth=0.4) +
  scale_fill_manual(values=c("gold","#00A9FF"))+
  theme_classic()+
  coord_flip()

## Existing and additional farms globally 
ggplot(all_farms_tots,aes(x=1,y=nb_farms,fill=data_source, label=iso3c)) +
  geom_bar(position="stack",stat="identity",
            color="black",linewidth=0.3) +
  scale_fill_manual(values=c("gold","#00A9FF"))+
  #geom_text(data = all_farms_tot %>% filter(tot_farms > 5000),
   #         #aes(x = 1, y = tot_prod/1000000, label = Country),
    #        position=position_stack(vjust=0.5),
     #       stat="identity") +
  theme_classic()+
  coord_flip()

all_farms_tots %>%
  group_by(data_source) %>%
  summarize(tot_farms=sum(nb_farms)) 






