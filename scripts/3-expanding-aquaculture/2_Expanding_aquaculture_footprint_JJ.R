#### 0. load libraries and data ####
library(sf)
library(terra)
library(spatialEco)
library(tidyverse)
library(raster)
#library(rgeos)
library(rmapshaper)
library(mapview)
library(rnaturalearth)
library(countrycode)

# load in crs, coastlines, eez, masks, country shapes, ports, depth, and rasters
source("/home/jacquemont/AquacultureToSaveTheWorld/src/template_raster.R")
source('/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/disaggregation_Casey/common_fxns.R')

# load in crs
the_crs <- crs(fake_raster, asText = TRUE)
blank_raster <- food_raster
blank_raster[] <- 1

# load in coastlines, eez, country shapes, ports, depth
gadm_diss <- vect("/home/shares/food-systems/Global_datasets/World_map/World_ISO_dissolve.shp") #countries boundary (land)
gadm_full <- vect("/home/shares/food-systems/Global_datasets/World_map/gadm36.shp")
land_mask <- raster("/home/shares/food-systems/Food_footprint/_raw_data/Aquaculture_locations/global_maps/land_mask.tif")
eez_mask <- rast("/home/shares/food-systems/Food_footprint/_raw_data/Aquaculture_locations/global_maps/eez_mask.tif")
eez_sf <- st_read("/home/shares/food-systems/Global_datasets/EEZ/eez_v10.shp")
coastline_length <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/EEZ/coastline_length.csv")%>%
  mutate(iso3c=countrycode(country,
                           origin = "country.name",
                           destination = "iso3c"))

ports_raw <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/world_port_index/UpdatedPub150.csv") %>% 
  janitor::clean_names() %>%
  select(oid, main_port_name, harbor_size, harbor_use,longitude,latitude) %>%
  filter(!harbor_use=="Military") %>%
  filter(!harbor_size=="L") %>%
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



#turn off spherical geometry
sf_use_s2(FALSE)

latitudes <- init(eez_mask,"y") # eez raster with latitude values 
## salmon constraint
mask_salmons <- (latitudes < -40 | latitudes > 40)
latitude_salmons <- mask(latitudes, mask_salmons, maskvalues = FALSE) %>%
  as.polygons()
  
## shrimp constraint
mask_shrimps <- (latitudes > -35 & latitudes < 35)
latitude_shrimps <- mask(latitudes, mask_shrimps, maskvalues = FALSE) %>%
  as.polygons()

## arctic constraint
mask_arctic <- (latitudes > -60 & latitudes < 66)
latitude_arctic <- mask(latitudes, mask_arctic, maskvalues = FALSE) %>%
  as.polygons()

## 200 m buffer
countries <- vect(ne_countries(scale = "medium", returnclass = "sf"))

#coastal_distance_moll <- project(countries,"+proj=moll") %>%
 # buffer(200)

# keep track of farms that cannot be assigned because lack of suitable areas
impossible_farms <- tibble(country=c(), species_group=c(), nb_farms=c()) 


#### 1. Farm allocations ####
#### 1.1 Loop ####
for (i in 152:length(unique(tonnage_to_map$iso3c))) {
  this_impossible_farms <- NULL
  this_iso3 <- unique(tonnage_to_map$iso3c)[i]
  #set.seed(001)
  this_iso3 <- "USA"
  print(this_iso3)
  
  ## 1.a get country shape file
  this_coastline <- gadm_full[gadm_full$GID_0 == this_iso3, ] %>% 
    aggregate(by="GID_0", dissolve=TRUE) %>%
    st_as_sf() %>%
    st_cast("MULTILINESTRING") %>%
    ms_simplify(keep=0.05) %>%
    st_transform("+proj=moll")
  
  ## 1.b get eez
  this_eez <- eez_sf %>% 
    filter(ISO_Ter1 == this_iso3) %>% 
    group_by(ISO_Ter1)%>% 
    st_union() %>% 
    sf::st_as_sf() %>% 
    ungroup() %>%
    st_transform(the_crs)
  
  this_eez_ext <- ext(this_eez) # extent of the eez
  this_eez_rast <-rast(ext = this_eez_ext, resolution = res(blank_raster),crs = the_crs)
  #this_bbox_moll <- project(this_bbox, "+proj=moll")
  
  #this_eez_rast <- rasterize(this_eez,eez_mask) 

  
  
  # 2 Calculate the dist to shore and port
  ## 2.a filter suitable coastal area for aquaculture: < 200 m from shore 
  #this_coastline <- as.lines(this_country) 
  coastal_distance <- vect(this_coastline) %>%
    buffer(200) %>%
    project(the_crs)
  
  ## 2.b. filter distance from ports
  these_ports <- vect(ports_raw)[this_eez_ext,] 
  
  if (nrow(these_ports)>0) {
  dis_to_port <- buffer(these_ports, width = 35000)
  
  ## 2.c. filter distance from ports + arctic crop out
  # suitable coast = < 35km from ports, outside arctic, and within 200 m from coast 
  this_suitable_coast <- intersect(dis_to_port, coastal_distance) %>%
    intersect(latitude_arctic)%>%
    aggregate() %>%
    st_as_sf() %>% ms_simplify(0.1) %>% vect()
  }
  
  if (nrow(these_ports)==0){
    print(paste("no port detected for country", this_iso3))
    this_suitable_coast <- intersect(coastal_distance, latitude_arctic) %>%
      aggregate()%>%
      st_as_sf() %>% ms_simplify(0.1) %>% vect()
  }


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
      filter(number_farms!=0)
    
    this_farm_number <- sum(these_tonnes$number_farms)
    
    print(paste("total additional farms for",these_tonnes$iso3c[1], "is", this_farm_number))
    
    if (this_farm_number == 0) next
    
    salmon_points <- NULL
    if ("Salmonidae fish" %in% these_tonnes$species_group){
      
      salmon_farms <- these_tonnes %>%
        filter(species_group=="Salmonidae fish") %>%
        pull(number_farms)
      
      suitable_salmon_coast <- intersect(this_suitable_coast, latitude_salmons) %>%
        aggregate() %>%
        st_as_sf() %>%
        ms_simplify(0.1)
      
      if(nrow(suitable_salmon_coast)==0){
        this_impossible_farms <- rbind(this_impossible_farms,
                                       data.frame(country = this_iso3,
                                                  species_group = "Salmonidae fish",
                                                  nb_farms = salmon_farms))
      }
      
      else{
  salmon_points <- sp::spsample(as_Spatial(suitable_salmon_coast),
                                    n=salmon_farms, type = "random") %>% 
        sf::st_as_sf() %>%
        mutate(iso3 = this_iso3,
               type = "Salmonidae fish",
               target_level=this_prop_target) %>%
        select(geometry,iso3,type, target_level)
      }
    }
    
    shrimp_points <- NULL
    if ("Shrimps and prawns" %in% these_tonnes$species_group){
      shrimp_farms <- these_tonnes %>%
        filter(species_group=="Shrimps and prawns") %>%
        pull(number_farms)
      
      #coastal_distance_shrimp <- project(this_coastline,"+proj=moll") %>%
        #buffer(10)
      #coastal_distance_shrimp <- project(coastal_distance_shrimp, the_crs)
      
      suitable_shrimp_coast <- intersect(this_suitable_coast, latitude_shrimps) %>%
        aggregate() %>%
        st_as_sf() %>%
        ms_simplify(0.1)
      
      if(nrow(suitable_shrimp_coast)==0){
        this_impossible_farms <- rbind(this_impossible_farms,
                                       data.frame(country = this_iso3,
                                         species_group = "Shrimps and prawns",
                                         nb_farms = shrimp_farms))
      
        
        
      }
      
      else{
      #shrimp_points <- terra::spatSample(suitable_shrimp_coast,
                                 #        size = shrimp_farms*10, method = "random") %>%
        #sf::st_as_sf() %>% 
        #sample_n(shrimp_farms) %>%
        #mutate(iso3 = this_iso3,
              # type = "Shrimps and prawns",
              # target_level=this_prop_target) %>%
       # select(geometry,iso3,type, target_level)
      
      shrimp_points <- sp::spsample(as_Spatial(st_as_sf(suitable_shrimp_coast)), n=shrimp_farms, type = "random") %>% 
        sf::st_as_sf() %>%
        mutate(iso3 = this_iso3,
               type = "Shrimps and prawns",
               target_level=this_prop_target) %>%
        select(geometry,iso3,type, target_level)
      }
    }
    
    other_farm_points <- NULL
    other_farms <- these_tonnes %>%
      filter(species_group %in% c("General marine fish", "Non-shrimp crustaceans",
      "Unfed or algae fed bivalve molluscs","Bluefin tuna"))
    nb_other_farms <- sum(other_farms$number_farms)
    
    if (nb_other_farms>0){
      ## creates a vector of strings with the farm categories, with as many repetition
      # of each category as number of farms for that category
      other_farm_category_vector <- other_farms %>%
        filter(number_farms!=0) %>%
        group_by(species_group) %>% 
        expand(types = seq(1:number_farms)) %>%
        pull(species_group) %>% 
        sample()
      
      other_farm_points <- sp::spsample(as_Spatial(st_as_sf(this_suitable_coast)),
                                        n=nb_other_farms, type = "random") %>% 
        sf::st_as_sf() %>%
        mutate(iso3 = this_iso3,
               type = other_farm_category_vector,
               target_level=this_prop_target) %>%
        select(geometry,iso3,type, target_level)
    }
    
    ## bind everything together
    this_farm_points <- rbind(other_farm_points,shrimp_points,
                              salmon_points)
    
    
    if ((nrow(this_farm_points)+sum(this_impossible_farms$nb_farms)) != this_farm_number){
      print(paste("not the right nb of farms for",this_iso3))
     break }
      
    write_rds(this_farm_points, paste0("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/modelled_farms/new_farms",
                                       this_prop_target, this_iso3,   ".rds"))
    
 # }
  
  print(paste0(this_iso3, " has been saved"))
  impossible_farms <- rbind(impossible_farms,this_impossible_farms)
  
}

#### 1.2 Bind all countries files and save master file ####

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
  arrange(iso3c, target_level) %>%
  st_as_sf()

#saveRDS(object = all_farms, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/all_farms_1_16Dec25.rds")


#### 2. Spatial representation of farm locations ####
all_farms <- readRDS("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/all_farms_1_16Dec25.rds") %>%
  as.data.frame()


## global map
ggplot()+
  geom_sf(data=all_farms, aes(color=data_source,alpha=data_source),size=0.5)+
  scale_color_manual(values=c("gold","#00A9FF"))+
  scale_alpha_manual(values = c(1,0.4))+
  geom_sf(data=st_as_sf(gadm_diss))+
  #scale_fill_continuous()+
  coord_sf(expand=TRUE)+
  theme_classic()

## Japan
#japan_map <- st_crop(gadm_diss,st_bbox(all_farms %>% filter(iso3c=="JPN"))) 

ggplot()+
  geom_sf(data=all_farms %>% filter(iso3c=="JPN"),
          aes(color=data_source,alpha=data_source),size=2)+
  scale_color_manual(values=c("gold","#00A9FF"))+
  scale_alpha_manual(values = c(1,0.4))+
  #geom_sf(data=st_as_sf(japan_map))+
  geom_sf(data=(st_as_sf(gadm_full) %>% filter(GID_0=="JPN")))+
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


rasterized_tonnage <- terra::rasterize(st_as_sf(all_farms), blank_raster, field = "tonnes_per_farm", 
                                fun = sum)
plot(log(rasterized_tonnage))



#### 3. Summary stats on added farms ####
all_farms <- readRDS("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/all_farms_1_16Dec25.rds") %>%
  as.data.frame()

#### 3.1. Barplot: increases per countries and globally ####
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
  theme_classic()+
  coord_flip()

all_farms_tots %>%
  group_by(data_source) %>%
  summarize(tot_farms=sum(nb_farms)) 




#### 3.2. Assign category to countries based on % increase and eez total area ####
#turn off spherical geometry
sf_use_s2(FALSE)

## 2D color palette ##
#### 4.1. 2D Color gradient ####
library(RColorBrewer)
library(scales)

rightGradient  <- c("#FDE725FF", "#35B779FF", "#31688EFF", "#440154FF")
twoDpalette <- c(alpha(rightGradient, 0.1),alpha(rightGradient, 0.5),rightGradient) 
twoDindex <- matrix(1:12,ncol=4,byrow=T)
show_col(twoDpalette,label=FALSE)

farm_areas <- all_farms %>%
  group_by(iso3c,species_group,data_source) %>%
  summarize(nb_farms=n()) %>%
  left_join(tonnage_per_farms %>% dplyr::select(species_group,avg_area_km2),
            by="species_group") %>%
  mutate(farm_area=nb_farms*avg_area_km2) %>%
  group_by(iso3c,data_source) %>%
  summarize(nb_farms=sum(nb_farms),farm_area=sum(farm_area)) %>%
  mutate(data_source=case_when(data_source=="Clawson et al., 2022" ~ "original",
                               data_source=="this_study" ~ "new")) %>%
  pivot_wider(names_from = data_source, values_from = c(farm_area,nb_farms)) %>%
 left_join(eez_sf %>% dplyr::select(GeoName,ISO_Ter1,Area_km2) %>%
              ms_simplify(0.001) %>%
              st_make_valid() %>%
              group_by(ISO_Ter1) %>%
              summarise(geometry = st_union(geometry),
                        area_eez_km2=sum(Area_km2),
                        .groups = "drop"),
            by=c("iso3c"="ISO_Ter1")) %>%
  left_join(coastline_length,by="iso3c") %>%
  mutate(nb_farms_original=case_when(is.na(nb_farms_original) ~ 1, TRUE ~ nb_farms_original),
         nb_farms_new=case_when(is.na(nb_farms_new) ~ 0,TRUE ~ nb_farms_new),
         farm_area_original=case_when(is.na(farm_area_original) ~ 1, TRUE ~ farm_area_original),
         farm_area_new=case_when(is.na(farm_area_new) ~ 0,TRUE ~ farm_area_new),
         tot_farms=nb_farms_original+ nb_farms_new,
         tot_area_farm=farm_area_original + farm_area_new,
         prop_eez_farmed=tot_area_farm/area_eez_km2*100,
         coastal_area_km2=coastline_km*1,
         prop_coast_farmed=tot_area_farm/coastal_area_km2*100,
         farm_increase=(tot_farms-nb_farms_original)/nb_farms_original*100,
         farm_increase_cat=case_when(farm_increase<10 ~ 1,
                                     farm_increase<50 ~ 2,
                                     farm_increase<=100 ~ 3,
                                     farm_increase>100 ~ 4),
       #  farm_increase_cat=factor(farm_increase_cat,levels=c("0-10 %","10-50 %",
        #                                                     "50-100 %",">100 %")),
         prop_coast_cat=case_when(prop_coast_farmed<5 ~1,
                                  prop_coast_farmed<=20 ~ 2,
                                  prop_coast_farmed>20 ~ 3,
                                  TRUE ~ 1),
         color=twoDindex[prop_coast_cat,farm_increase_cat],
       color=factor(color,levels=c(1:12))) %>%
  st_as_sf() 


ggplot()+
  geom_sf(data=farm_areas, aes(fill=color),size=0.5)+
  scale_fill_manual(values=twoDpalette)+
  #scale_alpha_manual(values = c("0.1"=0.2, "0.3"=0.5,"1"= 1))
  #scale_fill_viridis_d(begin = 1, end = 0)+
  theme_classic()

ggplot()+
  geom_sf(data=farm_areas, aes(fill=prop_coast_farmed),size=0.5)+
  scale_fill_viridis()+
  theme_classic()
