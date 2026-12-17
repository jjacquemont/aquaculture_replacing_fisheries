# LEGACY stacked-plot workflow, kept so the previous total-pressure figures can be reproduced.
# The R1 per-tonne scripts are the parent files in fishing_impacts/. Do not write this output into pressure_per_tonne_R1.csv.

' 
* 10 March 26 version and files: added normaliztion of fishing pressure by NPP
* 2 April 26 version and files: 
  - updated to correct disaggregation file and divided catches by 3
  to reflect avg for a year over 3 years of data 
  - added uncertainty based on habitat vulnerability scores 

* 3rd April 26 version and files:
- restructured the drop catch data frame to have info on species group

* 15 April 26 version:
- multiply impact scores by 10 to reflect that each cell is 10km2
(done right before making figures);
- divide impact scores by 5 to account for the fact that we are adding 5 
distinct types of fishing pressures, but in the end we want it to be bounded 
between 0 and 1'

library(data.table)
library(janitor)
library(tidyverse)
library(raster)
library(RColorBrewer)
library(furrr)
library(rnaturalearth)
library(terra)

#### 0. Downloads ####
#------------ 0.1. catch data ---------
w_country <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_country.csv") %>% 
  janitor::clean_names() 

w_gear <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_gear.csv") %>% 
  janitor::clean_names() 

coord_reallocation <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/fishing_reallocated_GFW_0.5_Nov26_R1.csv") %>% 
  distinct(lon_centre.x,lat_centre,new_lat,new_lon,cell)

cell_id_w <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv") %>%
  janitor::clean_names()

# correspondence between fished species and mariculture categories
species_to_cat <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/fished_sp_to_mariculture_cat_30March26.csv")

# list of farmed species = species dropped 
farmed_spp <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/farmed_sp_2April26.csv")

# list of forage species
forage_spp <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/forage_spp_2April26.csv")

catch_disag_df <- read_csv("/home/shares/aquaculture/ARF/jacquemont_2025/generated_data/catches_disaggregated_Oct27_25.csv") %>%
  filter(reported_ind!=0) %>%
  # from cell id to coordinates
  left_join(cell_id_w,by=c("loiczid"="cell")) %>% 
  left_join(w_country,by=c("c_number"="cnumber")) %>% 
  # from original to reallocated coordinates
  left_join(coord_reallocation, by=c("lat_centre","lon_centre"="lon_centre.x"))%>% 
  
  # modify species name mismatch
  mutate(species_name=str_replace_all(species_name, "_", " "),
         genus = sub(" .*", "", species_name),
  # divide by 3 to get average values over 3 years of data.
         reported_ind=reported_ind/3)  %>%
  mutate(species_name=case_when(species_name=="pagrus auratus"~"chrysophrys auratus",
                                species_name=="thyrsites atun"~"leionura atun",
                                TRUE ~ species_name)) %>%
  
  # group by seafood category, gear, and location
  group_by(new_lat,new_lon,f_gear_code,species_name,fao_name,genus) %>%
  summarize(catch_ind=sum(reported_ind))
# sum(catch_disag_df$catch_ind) 70,558,708

catch_disag_vect <- vect(catch_disag_df %>% distinct(new_lon,new_lat), geom = c("new_lon", "new_lat"), crs = "EPSG:4326")

# ---------- dataset with amount of catch drop per cell, gear type, and species -----------
catch_drop_species <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/spatial_catch_drop_1_30March26.csv") %>%
  
  # need to join with original catch dataset to get values on species again
  left_join(catch_disag_df, by=c("new_lat","new_lon","fao_name","f_gear_code")) %>%
  
  # remove forage species which are never dropped 
  filter(!species_name %in% forage_spp$species) %>%
  #filter(!genus %in% forage_spp) %>%
  
  # species dropped are those that are farmed and those that are in fully dropped cells
  mutate(sp_catch_drop=case_when(species_name %in% farmed_spp$scientific_name~catch_ind,
                                 prop_drop_final==1 ~ catch_ind,
                                 TRUE~0)) %>%
  
  # join with seafood category values
  left_join(species_to_cat, by="species_name")%>%
  filter(!is.na(mapping_cat)) %>% # remove lines for which species are not dropped 
  group_by(mapping_cat,new_lat,new_lon,f_gear_code) %>%
  summarize(catch_drop_final=sum(sp_catch_drop,na.rm=T))
  
# sum(catch_drop_species$catch_drop_final) # 9,793,514 OK!!

# ----------------- catch drop per seafood group ---------------------
species_to_cat <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/fished_sp_to_mariculture_cat_30March26.csv")

'file with values of dropped catch per species and gear type produced in "2-fishery-reduction" '
seafood_drop <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/farm_categories_6May26.csv") %>%
  group_by(mapping_cat) %>%
  summarize(catch_drop=sum(tot_drop))

sum(seafood_drop$catch_drop) #9,933,475
  
##----------------- 0.2. habitat layers -----------------------------
habitat_rasters <- dir("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/marine_habitats/",
                     full.names = TRUE, pattern = "\\.tif$",) %>%
  setNames(tools::file_path_sans_ext(basename(.))) %>%
  lapply(rast)

crs_habitat <- crs(habitat_rasters$beach)
res_habitat <- res(habitat_rasters$beach) # resolution: 10000x10000
ext_habitat <- ext(habitat_rasters$beach)
raster_template_habitat <- rast(xmin=ext(habitat_rasters$beach)[1],xmax=ext(habitat_rasters$beach)[2],
                        ymin=ext(habitat_rasters$beach)[3],ymax=ext(habitat_rasters$beach)[4],
                        resolution=res_habitat,crs=crs_habitat)

#summary(habitat_rasters$beach) # values 0 to 1

##------------------------ 0.3. NPP data -----------------------------------
npp <- rast("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/NPP/annual_mean_npp_2015_gf.tif")
crs(npp)
res(npp) # resolution: 8350x10300
ext(npp)

## Extract NPP values to match and assign to matching catch data cells
npp_reproj <- project(npp, crs(catch_disag_vect))

npp_table <- extract(npp_reproj, catch_disag_vect,xy=TRUE) %>%
  dplyr::select(-ID) %>%
  rename(npp=focal_mean) %>%
  mutate(new_lat=as.numeric(round(y,1)),new_lon=as.numeric(round(x,1))) %>%
  distinct(new_lat,new_lon,npp)

## ------------------------- 0.4 vulnerability scores -------------------------
habitat_vuln_med <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/habitat_vuln.csv") %>%
  # select fishing pressures
  filter(pressure %in% c("dem_dest","dem_nd_hb","dem_nd_lb","pel_hb","pel_lb")) %>%
  # rescale from 0 to 4 to 0 to 1
  mutate(across(where(is.numeric), ~ . / 4))

habitat_vuln_high <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/habitat_vuln.csv") %>%
  # select fishing pressures
  filter(pressure %in% c("dem_dest","dem_nd_hb","dem_nd_lb","pel_hb","pel_lb")) %>%
  # rescale from 0 to 4 to 0 to 1 and increase by 0.1,
  mutate(across(where(is.numeric), ~ . / 4 + 0.1))

habitat_vuln_low <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/habitat_vuln.csv") %>%
  # select fishing pressures
  filter(pressure %in% c("dem_dest","dem_nd_hb","dem_nd_lb","pel_hb","pel_lb")) %>%
  # rescale from 0 to 4 to 0 to 1 and decrease by 0.1, except when the value is already 0
  mutate(across(where(is.numeric), ~ ifelse(. < 0.4, 0, . / 4 - 0.1)))



#### 1. 99.9 th exposure threshold -- ALL SAVED ####
#### 1.1. demersal destructive ####
fishing_threshold_99 <- tibble(geartype=c(),threshold=c())

# f_gear_code = 6 : bottom trawl
# f_gear_code = 5 : dredges
raster_template_fishing <- rast(xmin=-180,xmax=180,ymin=-90,ymax=90,
                                resolution=0.5,crs="EPSG:4326")

pressure_drop <- tibble(pressure=as.character(),decrease=as.numeric())

# --------------- initial fishing pressure ------------------------
d_dem <- catch_disag_df %>%
  filter(f_gear_code %in% 5:6) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(catch_ind)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>% mutate(lon_centre=lon_centre+0.25,
                                 lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  
  # normalize catch by ocean area
  mutate(catch_init_norm=catch_ind/ocean_areasqkm) %>%
  
  # normalize catch by npp
  mutate(catch_init_norm=catch_init_norm/npp)

## compute 99.9th threshold
d_dem_threshold <- quantile(d_dem$catch_init_norm, 0.999, na.rm=TRUE) # 11.73
d_dem_threshold 
fishing_threshold_99 <- rbind(fishing_threshold_99, tibble(geartype="d_dem",threshold=d_dem_threshold))

## normalize fishing pressure using threshold
d_dem <- d_dem %>%
  mutate(pressure_init=catch_init_norm/d_dem_threshold)

## vectorize
d_dem_vect <-vect(d_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")

## rasterize
d_dem_rast_init <- rasterize(d_dem_vect, raster_template_fishing, field = "pressure_init") %>%
  project(crs_habitat) %>%
  resample(raster_template_habitat, method = "bilinear")


# --------------- drop in fishing pressure ------------------------
drop_d_dem <- catch_drop_species %>%
  filter(f_gear_code %in% 5:6) %>%
  group_by(new_lat,new_lon,mapping_cat) %>%
  summarize(catch_drop=sum(catch_drop_final,na.rm=T)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>% mutate(lon_centre=lon_centre+0.25,
                                 lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  
  # normalize by cell area, npp, threshold
  mutate(catch_drop_norm=catch_drop/ocean_areasqkm) %>%
  # normalize catch by npp
  mutate(catch_drop_norm=catch_drop_norm/npp) %>%
  mutate(pressure_drop=catch_drop_norm/d_dem_threshold)

#----------------- raster for each seafood group --------------
d_dem_rast_drop_list <- vector("list", length(unique(drop_d_dem$mapping_cat)))
names(d_dem_rast_drop_list) <- unique(drop_d_dem$mapping_cat)

for (k in unique(drop_d_dem$mapping_cat)) {
  this_seafood <- drop_d_dem  %>% 
    filter(mapping_cat==k)
  this_seafood_vect <-vect(this_seafood, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
  this_seafood_rast <- rasterize(this_seafood_vect, raster_template_fishing, field = "pressure_drop") %>%
    project(crs_habitat) %>%
    resample(raster_template_habitat, method = "bilinear")
  d_dem_rast_drop_list[[k]] <- this_seafood_rast
}

d_dem_rast_drop <- rast(d_dem_rast_drop_list)
names(d_dem_rast_drop) <- unique(drop_d_dem$mapping_cat)

## drop in pressure:
prop_drop_d_dem <-  sum(drop_d_dem$pressure_drop,na.rm=T)/sum(d_dem$pressure_init,na.rm=T)*100 # 11.2 % drop 
prop_drop_d_dem 
pressure_drop <- bind_rows(pressure_drop,tibble(pressure="destruct. dem.",decrease=prop_drop_d_dem))

#saveRDS(d_dem_rast_init, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/d_dem_rast_init_npp_3April26.rds")
#writeRaster(d_dem_rast_drop, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/d_dem_rast_drop_npp_3April26.tif",overwrite = TRUE)

#### 1.2. demersal non-destructive high bycatch ####
# fgeartype = 4: traps
# fgeartype = 9: beach seines, boat seines
# fgeartype = 11: gillnets, driftnets 

# --------------- initial fishing pressure ------------------------
ndhb_dem <- catch_disag_df %>%
  filter(f_gear_code %in% c(4,9,11)) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(catch_ind)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>% mutate(lon_centre=lon_centre+0.25,
                                 lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  
  # normalize catch by ocean area
  mutate(catch_init_norm=catch_ind/ocean_areasqkm) %>%
  
  # normalize catch by npp
  mutate(catch_init_norm=catch_init_norm/npp)

## Compute 99.9th threshold
ndhb_dem_threshold <- quantile(ndhb_dem$catch_init_norm, 0.999, na.rm=TRUE) # 6.7
ndhb_dem_threshold 
fishing_threshold_99 <- rbind(fishing_threshold_99, tibble(geartype="ndhb_dem",threshold=ndhb_dem_threshold))

ndhb_dem <- ndhb_dem %>%
  mutate(pressure_init=catch_init_norm/ndhb_dem_threshold)
  
# vectorize
ndhb_vect <-vect(ndhb_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")

# rasterize
ndhb_rast_init <- rasterize(ndhb_vect, raster_template_fishing, field = "pressure_init") %>%
  project(crs_habitat) %>%
  resample(raster_template_habitat, method = "bilinear")

# --------------- drop in fishing pressure ------------------------
drop_ndhb<- catch_drop_species %>%
  filter(f_gear_code %in% c(4,9,11)) %>%
  group_by(new_lat,new_lon,mapping_cat) %>%
  summarize(catch_drop=sum(catch_drop_final,na.rm=T)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>% mutate(lon_centre=lon_centre+0.25,
                                 lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  
  # normalize by cell area, npp, threshold
  mutate(catch_drop_norm=catch_drop/ocean_areasqkm) %>%
  # normalize catch by npp
  mutate(catch_drop_norm=catch_drop_norm/npp) %>%
  mutate(pressure_drop=catch_drop_norm/nd_hb_dem_threshold)


#----------------- raster for each seafood group --------------
ndhb_rast_drop_list <- vector("list", length(unique(drop_ndhb$mapping_cat)))
names(ndhb_rast_drop_list) <- unique(drop_ndhb$mapping_cat)

for (k in unique(drop_ndhb$mapping_cat)) {
  this_seafood <- drop_ndhb  %>% 
    filter(mapping_cat==k)
  this_seafood_vect <-vect(this_seafood, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
  this_seafood_rast <- rasterize(this_seafood_vect, raster_template_fishing, field = "pressure_drop") %>%
    project(crs_habitat) %>%
    resample(raster_template_habitat, method = "bilinear")
  ndhb_rast_drop_list[[k]] <- this_seafood_rast
}

ndhb_rast_drop <- rast(ndhb_rast_drop_list)
names(ndhb_rast_drop) <- unique(drop_ndhb$mapping_cat)

## drop in pressure:
prop_drop_ndhb_dem <-  sum(drop_ndhb$pressure_drop,na.rm=T)/sum(ndhb_dem$pressure_init,na.rm=T)*100 # 18.3 % drop 
prop_drop_ndhb_dem 
pressure_drop <- bind_rows(pressure_drop,tibble(pressure="destruct. dem.",decrease=prop_drop_ndhb_dem))
#saveRDS(ndhb_rast_init, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/ndhb_rast_init_npp_3April26.rds")
#writeRaster(ndhb_rast_drop, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/ndhb_dem_rast_drop_npp_3April26.tif",overwrite = TRUE)

#### 1.3. demersal non-destructive low bycatch ####
# --------------- initial fishing pressure ------------------------
## fgearcode = 1: highly targeted (diving/hand grabbed/harpoon/spears);

ndlb_dem <-catch_disag_df %>%
  filter(f_gear_code == 1) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(catch_ind)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>% mutate(lon_centre=lon_centre+0.25,
                                 lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  
  # normalize catch by ocean area
  mutate(catch_init_norm=catch_ind/ocean_areasqkm) %>%
  
  # normalize catch by npp
  mutate(catch_init_norm=catch_init_norm/npp)

## normalize by 99.9th threshold
ndlb_dem_threshold <- quantile(ndlb_dem$catch_init_norm, 0.999, na.rm=TRUE) # 0.73
ndlb_dem_threshold 
fishing_threshold_99 <- rbind(fishing_threshold_99, tibble(geartype="ndlb_dem",threshold=ndlb_dem_threshold))

ndlb_dem <- ndlb_dem %>%
  mutate(pressure_init=catch_init_norm/ndlb_dem_threshold)

## vectorize
ndlb_dem_vect <-vect(ndlb_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")

## rasterize
ndlb_rast_init <- rasterize(ndlb_dem_vect, raster_template_fishing, field = "pressure_init") %>%
  project(crs_habitat) %>%
  resample(raster_template_habitat, method = "bilinear")


# --------------- drop in fishing pressure ------------------------
drop_ndlb_dem <- catch_drop_species %>%
  filter(f_gear_code == 1) %>%
  group_by(new_lat,new_lon,mapping_cat) %>%
  summarize(catch_drop=sum(catch_drop_final,na.rm=T)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>% mutate(lon_centre=lon_centre+0.25,
                                 lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  
  # normalize by cell area, npp, threshold
  mutate(catch_drop_norm=catch_drop/ocean_areasqkm) %>%
  # normalize catch by npp
  mutate(catch_drop_norm=catch_drop_norm/npp) %>%
  mutate(pressure_drop=catch_drop_norm/ndlb_dem_threshold)

# -------------- raster for each seafood group -------------
ndlb_rast_drop_list <- vector("list", length(unique(drop_ndlb_dem$mapping_cat)))
names(ndlb_rast_drop_list) <- unique(drop_ndlb_dem$mapping_cat)

for (k in unique(drop_ndlb_dem$mapping_cat)) {
  this_seafood <- drop_ndlb_dem  %>% 
    filter(mapping_cat==k)
  this_seafood_vect <-vect(this_seafood, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
  this_seafood_rast <- rasterize(this_seafood_vect, raster_template_fishing, field = "pressure_drop") %>%
    project(crs_habitat) %>%
    resample(raster_template_habitat, method = "bilinear")
  ndlb_rast_drop_list[[k]] <- this_seafood_rast
}

# transform list of rasters into a single multi-layer raster
ndlb_rast_drop <- rast(ndlb_rast_drop_list)
names(ndlb_rast_drop) <- unique(drop_ndlb_dem$mapping_cat)

## drop in pressure:
prop_drop_ndlb_dem <-  sum(drop_ndlb_dem$pressure_drop,na.rm=T)/sum(ndlb_dem$pressure_init,na.rm=T)*100 # 18.5 % drop 
prop_drop_ndlb_dem 
pressure_drop <- bind_rows(pressure_drop,tibble(pressure="destruct. dem.",decrease=prop_drop_ndlb_dem))

#saveRDS(ndlb_rast_init, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/ndlb_dem_rast_init_npp_3April26.rds")
#writeRaster(ndlb_rast_drop, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/ndlb_dem_rast_drop_npp_3April26.tif",overwrite = TRUE)

#### 1.1.4. pelagic low bycatch ####
# fgeartype = 2: hook and line, trolling lines (non tuna), squid jiggers
# fgeartype = 10: purse seines & lampara nets
# fgeartype = 12: tuna pole and line
# fgeartype = 14: tuna purse seines

# --------------- initial fishing pressure -----------------
lb_pel <- catch_disag_df %>%
  filter(f_gear_code %in% c(2,10,12,14)) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(catch_ind)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>% mutate(lon_centre=lon_centre+0.25,
                                 lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  
  # normalize catch by ocean area
  mutate(catch_init_norm=catch_ind/ocean_areasqkm) %>%
  
  # normalize catch by npp
  mutate(catch_init_norm=catch_init_norm/npp)

## normalize by 99.9th threshold
lb_pel_threshold <- quantile(lb_pel$catch_init_norm, 0.999, na.rm=TRUE) # 6.4
lb_pel_threshold 
fishing_threshold_99 <- rbind(fishing_threshold_99, tibble(geartype="lb_pel",threshold=lb_pel_threshold))

lb_pel <- lb_pel %>%
  mutate(pressure_init=catch_init_norm/lb_pel_threshold)

## vectorize
lb_pel_vect <-vect(lb_pel, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")

## rasterize
lb_pel_rast_init <- rasterize(lb_pel_vect, raster_template_fishing, field = "pressure_init") %>%
  project(crs_habitat) %>%
  resample(raster_template_habitat, method = "bilinear")


# --------------- drop in fishing pressure ------------------------
drop_lb_pel <- catch_drop_species %>%
  filter(f_gear_code %in% c(2,10,12,14)) %>%
  group_by(new_lat,new_lon,mapping_cat) %>%
  summarize(catch_drop=sum(catch_drop_final,na.rm=T)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>% mutate(lon_centre=lon_centre+0.25,
                                 lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  
  # normalize by cell area, npp, threshold
  mutate(catch_drop_norm=catch_drop/ocean_areasqkm) %>%
  # normalize catch by npp
  mutate(catch_drop_norm=catch_drop_norm/npp) %>%
  mutate(pressure_drop=catch_drop_norm/lb_pel_threshold)

# -------------- raster for each seafood group -------------
lb_pel_rast_drop_list <- vector("list", length(unique(drop_lb_pel$mapping_cat)))
names(lb_pel_rast_drop_list) <- unique(drop_lb_pel$mapping_cat)

for (k in unique(drop_lb_pel$mapping_cat)) {
  this_seafood <- drop_lb_pel  %>% 
    filter(mapping_cat==k)
  this_seafood_vect <-vect(this_seafood, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
  this_seafood_rast <- rasterize(this_seafood_vect, raster_template_fishing, field = "pressure_drop") %>%
    project(crs_habitat) %>%
    resample(raster_template_habitat, method = "bilinear")
  lb_pel_rast_drop_list[[k]] <- this_seafood_rast
}

# transform list of rasters into a single multi-layer raster
lb_pel_rast_drop <- rast(lb_pel_rast_drop_list)
names(lb_pel_rast_drop) <- unique(drop_lb_pel$mapping_cat)


## drop in pressure:
prop_drop_lb_pel<-  sum(drop_lb_pel$pressure_drop,na.rm=T)/sum(lb_pel$pressure_init,na.rm=T)*100 # 13.8 % drop 
prop_drop_lb_pel
pressure_drop <- bind_rows(pressure_drop,tibble(pressure="destruct. dem.",decrease=prop_drop_lb_pel))

#saveRDS(lb_pel_rast_init, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/lb_pel_rast_init_npp_3April26.rds")
#writeRaster(lb_pel_rast_drop, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/lb_pel_rast_drop_npp_3April26.tif",overwrite = TRUE)

#### 1.1.5. pelagic high bycatch ####
# --------------- initial fishing pressure -----------------
# fgeartype = 3: non-tuna long line
# fgeartype = 8: midwater otter trawls
# fgeartype = 13: tuna long-line

hb_pel <- catch_disag_df %>%
  filter(f_gear_code %in% c(3,8,13)) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(catch_ind)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>% mutate(lon_centre=lon_centre+0.25,
                                 lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  
  # normalize catch by ocean area
  mutate(catch_init_norm=catch_ind/ocean_areasqkm) %>%
  
  # normalize catch by npp
  mutate(catch_init_norm=catch_init_norm/npp)

## normalize by 99.9th threshold
hb_pel_threshold <- quantile(hb_pel$catch_init_norm, 0.999, na.rm=TRUE) # 4.8
hb_pel_threshold 
fishing_threshold_99 <- rbind(fishing_threshold_99, tibble(geartype="hb_pel",threshold=hb_pel_threshold))

hb_pel <- hb_pel %>%
  mutate(pressure_init=catch_init_norm/hb_pel_threshold)

## vectorize
hb_pel_vect <-vect(hb_pel, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")

## rasterize
hb_pel_rast_init <- rasterize(hb_pel_vect, raster_template_fishing, field = "pressure_init") %>%
  project(crs_habitat) %>%
  resample(raster_template_habitat, method = "bilinear")


# --------------- drop in fishing pressure ------------------------
drop_hb_pel <- catch_drop_species %>%
  filter(f_gear_code %in% c(3,8,13)) %>%
  group_by(new_lat,new_lon,mapping_cat) %>%
  summarize(catch_drop=sum(catch_drop_final,na.rm=T)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>% mutate(lon_centre=lon_centre+0.25,
                                 lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  
  # normalize by cell area, npp, threshold
  mutate(catch_drop_norm=catch_drop/ocean_areasqkm) %>%
  # normalize catch by npp
  mutate(catch_drop_norm=catch_drop_norm/npp) %>%
  mutate(pressure_drop=catch_drop_norm/hb_pel_threshold)

# -------------- raster for each seafood group -------------
hb_pel_rast_drop_list <- vector("list", length(unique(drop_hb_pel$mapping_cat)))
names(hb_pel_rast_drop_list) <- unique(drop_hb_pel$mapping_cat)

for (k in unique(drop_hb_pel$mapping_cat)) {
  this_seafood <- drop_hb_pel  %>% 
    filter(mapping_cat==k)
  this_seafood_vect <-vect(this_seafood, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
  this_seafood_rast <- rasterize(this_seafood_vect, raster_template_fishing, field = "pressure_drop") %>%
    project(crs_habitat) %>%
    resample(raster_template_habitat, method = "bilinear")
  hb_pel_rast_drop_list[[k]] <- this_seafood_rast
}

# transform list of rasters into a single multi-layer raster
hb_pel_rast_drop <- rast(hb_pel_rast_drop_list)
names(hb_pel_rast_drop) <- unique(drop_hb_pel$mapping_cat)

## drop in pressure:
prop_drop_hb_pel<-  sum(drop_hb_pel$pressure_drop,na.rm=T)/sum(hb_pel$pressure_init,na.rm=T)*100 # 9.7 % drop 
prop_drop_hb_pel
pressure_drop <- bind_rows(pressure_drop,tibble(pressure="destruct. dem.",decrease=prop_drop_hb_pel))

# -------- saving all files -----------
#saveRDS(hb_pel_rast_init, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/hb_pel_rast_init_npp_3April26.rds")
#writeRaster(hb_pel_rast_drop, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/hb_pel_rast_drop_npp_3April26.tif",overwrite = TRUE)

#write.csv(pressure_drop,"/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/fishery_exposure_drop_2April26.csv")

#write.csv(fishing_threshold_99,"/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/fishing_threshold_99_9April26.csv")

#### 1.1.6. Summary graph of decrease in exposure ####
pressure_drop_npp <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/fishery_exposure_drop_2April26.csv")

ggplot(data=pressure_drop_npp, aes(x=pressure,y=decrease))+
  geom_bar(stat="identity",width=0.6)+
  coord_flip()+
  theme_classic()+
  labs(x="",y="pressure decrease (%) from dropping farmed catches (npp) norm")



#### 2. Overlap of fishing with habitats ####
#### 2.0. Test with "hard slopes" and "pelagic high by-catch ####
hard_slopes_rast <- habitat_rasters$`hard-slope`
plot(hard_slopes_rast)

hard_slopes_vuln <- habitat_vuln %>%
  dplyr::select(pressure,hard_slope)

### hard slopes x pelagic high by-catch
hard_slopes_hb_pel <- hard_slopes_rast * exp_hb_pel_rast 
plot(hard_slopes_hb_pel)

vuln_hard_slopes_hb_pel <- hard_slopes_vuln$hard_slope[hard_slopes_vuln$pressure=="pel_hb"]
hard_slopes_hb_pel_vuln <- hard_slopes_rast * exp_hb_pel_rast*vuln_hard_slopes_hb_pel


#### 2.1. Initial pressure ####
init_exp_rasters <- list.files("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/",
  pattern = "rast_drop_npp_3April26.tif", full.names = TRUE)

# table to store initial vulnerability scores (summed across all pixels)
vuln_matrix_drop <- vector("list", length(init_exp_rasters))
names(vuln_matrix_drop) <- names(init_exp_rasters[[1]])

# loop over habitats
for(i in 2:ncol(habitat_vuln)){
  vuln_matrix <- habitat_vuln %>% mutate(across(-1, ~ NA))
  this_habitat <- colnames(habitat_vuln)[i]
  
  for (k in 1:nrow(habitat_vuln)){
# loop over pressures
    this_pressure <- as.character(habitat_vuln[k,1])
    this_vuln <- as.numeric(habitat_vuln[k,i]) # vulnerability of habitat i for habitat k
    # if the habitat has 0 vulnerability to the pressure, can skip that combination
    if (this_vuln==0)
      {next}
    this_exposure_raster <- rast(init_exp_rasters[[k]])
    this_habitat_raster <- habitat_rasters[[this_habitat]]
    this_vulnerability_raster <- this_exposure_raster * this_habitat_raster * this_vuln
    saveRDS(this_vulnerability_raster, 
            paste("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/impact_init_",
                  this_pressure,"_",this_habitat,"14Jan26.rds",sep=""))
    vuln_init_matrix[k,i] <- global(this_vulnerability_raster, "sum", na.rm = TRUE)
  }
}

#write.csv(vuln_init_matrix, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/vuln_init_matrix_npp_10March26.csv")

#### figures ####
levels_habitat <- c("mangroves","salt.marsh","coral.reef","seagrass","d.h.bottom","beach","inttidalmud",    
                    "seamounts","rky.intidal","hard.shelf","hard.slope","rocky.reef","kelp","d.s.benthic", 
                    "suspension.reef","s.t.s.bottom","soft.slope","soft.shelf","deep.waters","surface.waters")

vuln_init_matrix <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/vuln_init_matrix_14Jan26.csv", row.names = 1)
vuln_init_matrix_npp <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/vuln_init_matrix_npp_10March26.csv", row.names = 1)

init_vuln_scores <- vuln_init_matrix_npp %>%
  pivot_longer(-pressure,
    names_to = "habitat",
    values_to = "score") %>%
  mutate(score = ifelse(score == 0, NA, score)) %>%
  group_by(habitat) %>%
  mutate(total_impact_hab=sum(score,na.rm=T))%>%
  ungroup() %>%
  arrange(desc(total_impact_hab)) %>%
  mutate(habitat=factor(habitat,levels=levels_habitat))

init_vuln_scores_summary <- init_vuln_scores %>%
  group_by(pressure) %>%
  summarize(score=sum(score,na.rm=T))%>%
  arrange(desc(score))

#### heatmap
ggplot(init_vuln_scores, aes(x = pressure, y = habitat, fill = score)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(x = "pressure", y = "habitat",fill = "initial impacts") +
  scale_x_discrete(position = "top")

### STACK BARPLOT
ggplot(init_vuln_scores, aes(x = score, y = habitat, fill = pressure)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1) +
  scale_fill_viridis_d() +
  theme_minimal() +
  labs(x = "initial impacts", y = "",fill = "fishing category") 

ggplot(init_vuln_scores_summary , aes(x = 1, y = score, fill = pressure)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1) +
  scale_fill_viridis_d() +
  theme_classic() +
  coord_flip() +
  labs(y = "decrease in impacts", x = "",fill = "")

#### 2.2. Habitat disruption impacts ####
# --------------- median vulnerability scores ------------------
drop_exp_rasters <- list.files("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/",
                                                   pattern = "drop_npp_3April26.tif", full.names = TRUE)

impact_fishing_med <- tibble(gear_type=c(),habitat=c(),seafood=c(),impact_score=c())

for(i in 2:ncol(habitat_vuln_med)){
  this_habitat <- colnames(habitat_vuln_med)[i]
  
  for (k in 1:nrow(habitat_vuln_med)){
    this_pressure <- as.character(habitat_vuln_med[k,1])
    this_vuln <- as.numeric(habitat_vuln_med[k,i])
    # if the habitat has 0 vulnerability to the pressure, can skip that combination
    
    if (this_vuln==0){next}
    
    # multi-layer raster with one layer per seafood group
    this_pressure_raster <- rast(drop_exp_rasters[[k]])
    this_habitat_raster <- habitat_rasters[[this_habitat]]
    this_vulnerability_raster <- this_pressure_raster * this_habitat_raster * this_vuln
    
    # loop over seafood groups
    for (j in names(this_vulnerability_raster)){
      this_seafood <- j
      this_seafood_raster <- this_vulnerability_raster[[j]]
      tot_impact <- global(this_seafood_raster, "sum", na.rm = TRUE)[1,1]
      impact_fishing_med <- rbind(impact_fishing_med,
                              tibble(gear_type=this_pressure,
                                     habitat=this_habitat,
                                     seafood=this_seafood,
                                     impact_score=tot_impact))
    }
  }
}
impact_fishing_med <- bind_rows(impact_fishing$impact_score)
sum(impact_fishing$impact_score,na.rm=T) # 6335
#write.csv(impact_fishing, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_impact_drop_med_3April26.csv")


# --------------- low vulnerability scores ------------------
impact_fishing_low <- tibble(gear_type=c(),habitat=c(),seafood=c(),impact_score=c())
impact_list <- list()
counter <- 1
  
for (k in 1:nrow(habitat_vuln_low)){
  ## loop over fishing pressure
  this_pressure <- as.character(habitat_vuln_low[k,1])
  this_pressure_raster <- rast(drop_exp_rasters[[k]]) # multi-layer raster with one layer per seafood group
  
  for(i in 2:ncol(habitat_vuln_low)){
    ## loop over habitats
    this_habitat <- colnames(habitat_vuln_low)[i]
    this_vuln <- as.numeric(habitat_vuln_low[k,i])
    
    # if the habitat has 0 vulnerability to the pressure, can skip that combination
    if (this_vuln==0){next}
    this_habitat_raster <- habitat_rasters[[this_habitat]]
    this_vulnerability_raster <- this_pressure_raster * this_habitat_raster * this_vuln
    
    # loop over seafood groups
    for (j in names(this_vulnerability_raster)){
      this_seafood <- j
      this_seafood_raster <- this_vulnerability_raster[[j]]
      tot_impact <- global(this_seafood_raster, "sum", na.rm = TRUE)[1,1]
      impact_list[[counter]] <- tibble(gear_type = this_pressure, habitat = this_habitat,
                                       seafood = j, impact_score = tot_impact)
      counter <- counter + 1
    }
  }
}

impact_fishing_low <- bind_rows(impact_list)
sum(impact_fishing_low$impact_score,na.rm=T) # 4903

#write.csv(impact_fishing_low, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_impact_drop_low_3April26.csv")


# --------------- high vulnerability scores --------------------
# table to store vulnerability drop (summed across all pixels)
impact_fishing_high <- tibble(gear_type=c(),habitat=c(),seafood=c(),impact_score=c())
impact_list <- list()
counter <- 1

for (k in 1:nrow(habitat_vuln_high)){
  ## loop over fishing pressure
  this_pressure <- as.character(habitat_vuln_high[k,1])
  this_pressure_raster <- rast(drop_exp_rasters[[k]]) # multi-layer raster with one layer per seafood group
  
  for(i in 2:ncol(habitat_vuln_high)){
    ## loop over habitats
    this_habitat <- colnames(habitat_vuln_high)[i]
    this_vuln <- as.numeric(habitat_vuln_high[k,i])
    
    # if the habitat has 0 vulnerability to the pressure, can skip that combination
    if (this_vuln==0){next}
    this_habitat_raster <- habitat_rasters[[this_habitat]]
    this_vulnerability_raster <- this_pressure_raster * this_habitat_raster * this_vuln
    
    # loop over seafood groups
    for (j in names(this_vulnerability_raster)){
      this_seafood <- j
      this_seafood_raster <- this_vulnerability_raster[[j]]
      tot_impact <- global(this_seafood_raster, "sum", na.rm = TRUE)[1,1]
      impact_list[[counter]] <- tibble(gear_type = this_pressure, habitat = this_habitat,
                                       seafood = j, impact_score = tot_impact)
      counter <- counter + 1
    }
  }
}

impact_fishing_high <- bind_rows(impact_list)
sum(impact_fishing_high$impact_score,na.rm=T) # 8294

#write.csv(impact_fishing_high, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_impact_drop_high_3April26.csv")



#### 3 - figures ####
impact_habitat_med <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_impact_drop_med_3April26.csv") %>%
  dplyr::select(-1)
impact_habitat_low <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_impact_drop_low_3April26.csv")%>%
  dplyr::select(-1)
impact_habitat_high <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_impact_drop_high_3April26.csv")%>%
  dplyr::select(-1)

levels_habitat <- rev(c("mangroves", "salt-marsh", "coral-reef", "seagrass", "d-h-bottom", "beach",
                    "inttidalmud", "seamounts", "rky-intidal", "hard-shelf", "hard-slope",
                    "rocky-reef", "kelp", "d-s-benthic", "suspension-reef", "s-t-s-bottom",
                    "soft-slope", "soft-shelf", "deep-waters", "surface-waters"))

levels_mariculture <- c("Tunas","Marine fishes","Salmonids",
                        "Bivalves", "Crustaceans","Shrimps")



impact_habitat_graph <- impact_habitat_high %>%
  rename(impact_score_high=impact_score) %>%
  left_join(impact_habitat_med  %>% rename(impact_score_med=impact_score),
            by=c("seafood","habitat","gear_type"))%>%
  left_join(impact_habitat_low  %>% rename(impact_score_low=impact_score),
            by=c("seafood","habitat","gear_type"))%>%
  # replace NAs by 0
  # multiply by 10 because each cell is 10 km2
  # divide by 5 to reflect that we are adding impacts from 5 types of fishing activities,
      # but total fishing impact should be bounded between 0 and 1. 
  mutate(across(c(impact_score_med, impact_score_high, impact_score_low),
    ~ replace_na(.x, 0) * 10 / 5)) %>%
  mutate(seafood=factor(seafood,levels=levels_mariculture),
         habitat=factor(habitat,levels=levels_habitat)) %>%
  
  # impact score by seafood group
  group_by(seafood) %>%
  mutate(impact_score_seafood_med=sum(impact_score_med,na.rm=T),
            impact_score_seafood_high=sum(impact_score_high,na.rm=T),
            impact_score_seafood_low=sum(impact_score_low,na.rm=T))%>%
  ungroup() %>%
  arrange(desc(impact_score_med))


##----------------- stack barplot by habitat, gear type fill --------------

ggplot(impact_habitat_graph, aes(x = impact_score_med, y = habitat, fill = gear_type)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  scale_fill_viridis_d() +
  theme_minimal() +
  labs(x = "decrease in impacts", y = "",fill = "fishing category") 

ggplot(drop_vuln_scores_summary , aes(x = 1, y = score, fill = pressure)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  scale_fill_manual(values=fishery_cat)+
  theme_classic() +
  coord_flip() +
  labs(y = "decrease in impacts", x = "",fill = "")

##----------------- barplot total habitat disruption, seafood fill --------------
## data prep
impact_habitat_seafood <- impact_habitat_graph %>%
  group_by(seafood,habitat) %>%
  summarize(impact_med=sum(impact_score_med),
            impact_low=sum(impact_score_low),
            impact_high=sum(impact_score_high)) %>%
  
  # calculate incertitude for each habitat
  group_by(habitat) %>%
  mutate(error_high=sum(impact_high),
         error_low=sum(impact_med)-sum(impact_low)) %>%
  ungroup()

impact_habitat_seafood_summary <- impact_habitat_seafood  %>%
  group_by(seafood) %>%
  summarize(impact_med=sum(impact_med),
            impact_low=sum(impact_low),
            impact_high=sum(impact_high)) %>%
  
  # calculate total incertitude
  mutate(error_low=sum(impact_low),
         error_high=sum(impact_high))

## barplot
fisheries_habitat <- ggplot(impact_habitat_seafood, aes(x = impact_med, y = habitat, fill = seafood)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.9) +
  geom_errorbar(aes(xmax = error_high, xmin=error_low),width=0.1)+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_minimal() +
  coord_trans(x = "sqrt")+
  labs(x = "habitat disruption impacts", y = "",fill = "fishing category")+
  theme(theme(text = element_text(family = "Arial"))) 

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/fisheries_habitats_15April25.png", 
       plot = fisheries_habitat,
       width = 5, height = 5, units = "in", dpi = 300)

## summary barplot
fisheries_habitat_summary <- ggplot(impact_habitat_seafood_summary , aes(y = 1, x = impact_med, fill = seafood)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,orientation = "y") +
  geom_errorbar(aes(xmax = error_high, xmin=error_low),width=0.1)+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  theme(axis.line.x = element_blank(),
        theme(text = element_text(family = "Arial"))) +
  coord_trans(x = "sqrt")+
  labs(x = "habitat disruption impacts", x = "",fill = "")

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/fisheries_habitat_summary_15April26.png", 
       plot = fisheries_habitat_summary,
       width = 5.5, height = 1, units = "in", dpi = 300)

##----------------- barplot habitat disruption per tonne seafood production --------------
## data prep
levels_habitat <- rev(c("mangroves", "salt-marsh", "coral-reef", "seagrass", "d-h-bottom", "beach",
                        "inttidalmud", "seamounts", "rky-intidal", "hard-shelf", "hard-slope",
                        "rocky-reef", "kelp", "d-s-benthic", "suspension-reef", "s-t-s-bottom",
                        "soft-slope", "soft-shelf", "deep-waters", "surface-waters"))

levels_mariculture <- c("Tunas","Marine fishes","Salmonids",
                        "Bivalves", "Crustaceans","Shrimps")


impact_pert_seafood <- impact_habitat_seafood %>%
  left_join(seafood_drop,by=c("seafood"="mapping_cat")) %>%
  mutate(across(where(is.numeric) & !all_of("catch_drop"), ~ .x / catch_drop,
                .names = "{.col}_pert"),
        seafood=factor(seafood,levels=levels_mariculture)) %>%
  group_by(habitat) %>%
  mutate(error_high_pert=sum(impact_high_pert,na.rm=T),
         error_low_pert=sum(impact_low_pert,na.rm=T)) %>%
  ungroup()
         

impact_pert_seafood_summary <- impact_pert_seafood  %>%
  group_by(seafood) %>%
  summarize(impact_med_pert=sum(impact_med_pert,na.rm=T),
            impact_low_pert=sum(impact_low_pert,na.rm=T),
            impact_high_pert=sum(impact_high_pert,na.rm=T)) %>%
  mutate(error_low_pert=sum(impact_low_pert),
         error_high_pert=sum(impact_high_pert))

## barplot
# km2 to ha
fig5A_fisheries <- ggplot(impact_pert_seafood, aes(x = impact_med_pert*100, # km2 to ha
                                                          y = habitat, fill = seafood)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  geom_errorbar(aes(xmax = error_high_pert, xmin=error_low_pert),width=0.1)+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  theme(axis.line.x = element_blank(),
        theme(text = element_text(family = "Arial"))) +
  scale_x_reverse()+
  scale_y_discrete(position="right")+
  #coord_trans(x = "sqrt")+
  labs(x = "habitat disruption (ha eq)", y = "",fill = "fishing category") 
fig5A_fisheries

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/fig5A_fisheries.png", 
       plot = fig5A_fisheries,
       width = 5, height = 5, units = "in", dpi = 300)

## summary barplot
fisheries_pert_habitat_summary <- ggplot(impact_pert_seafood_summary , aes(y = 1, x = impact_med_pert, fill = seafood)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,orientation = "y") +
  geom_errorbar(aes(xmax = error_high_pert, xmin=error_low_pert),width=0.1)+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  theme(axis.line.x = element_blank(),
        theme(text = element_text(family = "Arial"))) +
  scale_x_reverse(breaks=c(0,0.005,0.01))+
  #coord_trans(x = "sqrt")+
  labs(x = "habitat disruption (km2 eq)", y = "",fill = "") 


ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/fisheries_pert_habitat_summary_16April26.png", 
       plot = fisheries_pert_habitat_summary,
       width = 5.5, height = 1, units = "in", dpi = 300)

##----------------- stack barplot by seafood, habitat fill --------------
## data prep
impact_habitat_seafood <- impact_habitat_graph %>%
  group_by(seafood,habitat) %>%
  summarize(impact_med=sum(impact_score_med),
            impact_low=sum(impact_score_low),
            impact_high=sum(impact_score_high)) %>%
  group_by(seafood) %>%
  mutate(error_high=sum(impact_high),
         error_low=sum(impact_med)-sum(impact_low)) %>%
  ungroup()


## barplot
ggplot(impact_habitat_seafood, aes(x = impact_med, y = seafood, fill = habitat)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1,width=0.7) +
  geom_errorbar(aes(xmax = error_high, xmin=error_low),width=0.1)+
  scale_fill_viridis_d()+
  theme_minimal() +
  coord_trans(x = "sqrt")+
  labs(x = "decrease in impacts", y = "",fill = "fishing category") 

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/fisheries_habitats.png", 
       plot = fisheries_habitat,
       width = 5, height = 5, units = "in", dpi = 300)

## summary barplot
fisheries_habitat_summary <- ggplot(impact_habitat_seafood_summary , aes(y = 1, x = impact_med, fill = seafood)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1,orientation = "y") +
  geom_errorbar(aes(xmax = impact_high, xmin=impact_low),width=0.1)+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  coord_trans(x = "sqrt")+
  labs(x = "decrease in impacts", x = "",fill = "")

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/fisheries_habitat_summary_3April26.png", 
       plot = fisheries_habitat_summary,
       width = 5.5, height = 1, units = "in", dpi = 300)



#### 4. Save in master file of pressures ####

## by seafood group
summary_pressures <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv")

summary_habitat_fishing <- summary_pressures %>%
  filter(pressure=="habitat") %>%
  mutate(production="fishing") %>%
  left_join(impact_habitat_seafood_summary,by="seafood") %>%
  mutate(mid=impact_med,upper=impact_high,lower=impact_low) %>%
  dplyr::select(pressure,seafood,production,mid,upper,lower)

summary_pressures <- rbind(summary_pressures,summary_habitat_fishing)

write_csv(summary_pressures,"/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv")

## by seafood group and habitats

write_csv(impact_habitat_seafood %>%
            mutate(pressure="habitat",production="fishing") %>%
            dplyr::select(pressure,seafood,production,habitat,
                          mid=impact_med,upper=impact_high,lower=impact_low),
          "/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures_habitats.csv")

