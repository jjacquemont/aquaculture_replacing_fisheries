' 
* 10 March 26 version and files: added normaliztion of fishing pressure by NPP
* 2 April 26 version and files: 
  - updated to correct disaggregation file and divided catches by 3
  to reflect avg for a year over 3 years of data 
  - added uncertainty based on habitat vulnerability scores '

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

coord_reallocation <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/fishing_w_reallocated_Gage_GFW_0.5_Nov10_25.csv") %>% 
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

catch_drop <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/spatial_catch_drop_1_30March26.csv")
sum(catch_drop$catch_drop_final)

# ------ dataset with amount of catch drop per species, gear type, and cell ---------
catch_drop_species <- catch_drop %>%
  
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
  mutate(new_lat=as.numeric(round(y,1)),new_lon=as.numeric(round(x,1)))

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

#### 1. Physical habitat disturbance ####
### STEPS: 
  # 1.1. Calculating relative max values for fishing disturbance = 99.9th percentile
    #  and scaling relative decrease in benthic disturbance exposure in each raster cell
    # scaled 0 to 1 with 1 = 99.9 th percentile
  # 1.2. Overlapping habitat rasters with exposure raster and 
    # and calculating impact score = vulnerability x exposure


## ----------------- 1.0. data prep -----------------------
catch_drop_cells <- catch_drop %>%
  group_by(new_lat,new_lon,f_gear_code)%>%
  summarize(catch_drop=sum(catch_drop_final))


raster_template_fishing <- rast(xmin=-180,xmax=180,ymin=-90,ymax=90,
                                resolution=0.5,crs="EPSG:4326")

pressure_drop <- tibble(pressure=as.character(),decrease=as.numeric())

#### 1.1. 99.9 th exposure threshold -- ALL SAVED ####
#### 1.1.1. demersal destructive ####
# f_gear_code = 6 : bottom trawl
# f_gear_code = 5 : dredges

exp_d_dem <- catch_disag_df %>%
  filter(f_gear_code %in% 5:6) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(catch_ind)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>%
              mutate(lon_centre=lon_centre+0.25,
                     lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  
  # join to data on catch drop
  left_join(catch_drop %>%
              filter(f_gear_code %in% 5:6)%>%
              group_by(new_lat,new_lon) %>%
              summarize(catch_drop=sum(catch_drop_final)),
                        by=c("new_lon","new_lat")) %>%
  # (when no cells correspondence in the catch drop table, means 0 catch drop)
  # normalize catch by ocean area
  mutate(catch_init_norm=catch_ind/ocean_areasqkm,
         # (when no cells correspondence in the catch drop table, means 0 catch drop)
         catch_drop_norm=case_when(is.na(catch_drop)~0,
                              TRUE ~ catch_drop/ocean_areasqkm)) %>%
  # normalize catch by npp
  mutate(catch_init_norm=catch_init_norm/npp,
         catch_drop_norm=catch_drop_norm/npp)


## Compute 99.9th threshold
d_dem_threshold <- quantile(exp_d_dem$catch_init_norm, 0.999, na.rm=TRUE) # 11.73

## calculate relative pressure by normalizing catch values with threshold value 
exp_d_dem <-exp_d_dem %>%
  mutate(catch_init_pressure=catch_init_norm/d_dem_threshold,
         catch_drop_pressure=catch_drop_norm/d_dem_threshold) %>%
  # max value of exposure decrease should be 1 
  # (a few values > 1 when catch drops > 99.9th of fishing exposure in cells)
  mutate(catch_init_pressure=case_when(catch_init_pressure>1~1,
                            TRUE ~ catch_init_pressure),
         catch_drop_pressure=case_when(catch_drop_pressure>1~1,
                            TRUE ~ catch_drop_pressure))

d_dem_vect <-vect(exp_d_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")

d_dem_rast_drop <- rasterize(d_dem_vect, raster_template_fishing, field = "catch_drop_pressure") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear")

d_dem_rast_init <- rasterize(d_dem_vect, raster_template_fishing, field = "catch_init_pressure") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

## drop in pressure:
prop_drop_d_dem <-  sum(exp_d_dem$catch_drop_pressure,na.rm=T)/sum(exp_d_dem$catch_init_pressure,na.rm=T)*100 # 12.7% drop 
pressure_drop <- bind_rows(pressure_drop,tibble(pressure="destruct. dem.",decrease=prop_drop_d_dem))

#saveRDS(d_dem_rast_init, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/d_dem_rast_init_npp_2April26.rds")
#saveRDS(d_dem_rast_drop, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/d_dem_rast_drop_npp_2April26.rds")

#### 1.1.2. demersal non-destructive high bycatch ####
# fgeartype = 4: traps
# fgeartype = 9: beach seines, boat seines
# fgeartype = 11: gillnets, driftnets 

exp_nd_hb_dem <- catch_disag_df %>%
  filter(f_gear_code %in% c(4,9,11)) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(catch_ind)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>%
              mutate(lon_centre=lon_centre+0.25,
                     lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  # join to data on catch drop
  left_join(catch_drop %>%
              filter(f_gear_code %in% c(4,9,11))%>%
              group_by(new_lat,new_lon) %>%
              summarize(catch_drop=sum(catch_drop_final)),
            by=c("new_lon","new_lat")) %>%
  # (when no cells correspondence in the catch drop table, means 0 catch drop)
  # normalize catch by ocean area
  mutate(catch_init_norm=catch_ind/ocean_areasqkm,
         # (when no cells correspondence in the catch drop table, means 0 catch drop)
         catch_drop_norm=case_when(is.na(catch_drop)~0,
                                   TRUE ~ catch_drop/ocean_areasqkm)) %>%
  # normalize catch by npp
  mutate(catch_init_norm=catch_init_norm/npp,
         catch_drop_norm=catch_drop_norm/npp)


## Compute 99.9th threshold
nd_hb_threshold <- quantile(exp_nd_hb_dem$catch_init_norm, 0.999, na.rm=TRUE) # 6.7
nd_hb_threshold

## calculate relative pressure by normalizing catch values with threshold value 
exp_nd_hb_dem <-exp_nd_hb_dem %>%
  mutate(catch_init_pressure=catch_init_norm/nd_hb_threshold,
         catch_drop_pressure=catch_drop_norm/nd_hb_threshold) %>%
  # max value of exposure decrease should be 1 
  # (a few values > 1 when catch drops > 99.9th of fishing exposure in cells)
  mutate(catch_init_pressure=case_when(catch_init_pressure>1~1,
                                       TRUE ~ catch_init_pressure),
         catch_drop_pressure=case_when(catch_drop_pressure>1~1,
                                       TRUE ~ catch_drop_pressure))

nd_hb_dem_vect <-vect(exp_nd_hb_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")

nd_hb_dem_rast_drop <- rasterize(nd_hb_dem_vect, raster_template_fishing, field = "catch_drop_pressure") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear")

nd_hb_dem_rast_init <- rasterize(nd_hb_dem_vect, raster_template_fishing, field = "catch_init_pressure") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

## drop in pressure:
prop_drop_nd_hb_dem <-  sum(exp_nd_hb_dem$catch_drop_pressure,na.rm=T)/sum(exp_nd_hb_dem$catch_init_pressure,na.rm=T)*100 # 21.1% drop 
prop_drop_nd_hb_dem
pressure_drop <- bind_rows(pressure_drop,tibble(pressure="non-destruct. dem. high by-catch", decrease=prop_drop_nd_hb_dem))

#saveRDS(nd_hb_dem_rast_init, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/nd_hb_dem_rast_init_npp_2April26.rds")
#saveRDS(nd_hb_dem_rast_drop, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/nd_hb_dem_rast_drop_npp_2April26.rds")

#### 1.1.3. demersal non-destructive low bycatch ####
## fgearcode = 1: highly targeted (diving/hand grabbed/harpoon/spears);

exp_ndlb_dem <-catch_disag_df %>%
  filter(f_gear_code == 1) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(catch_ind)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>%
              mutate(lon_centre=lon_centre+0.25,
                     lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  # join to data on catch drop
  left_join(catch_drop %>%
              filter(f_gear_code == 1)%>%
              group_by(new_lat,new_lon) %>%
              summarize(catch_drop=sum(catch_drop_final)),
            by=c("new_lon","new_lat")) %>%
  # (when no cells correspondence in the catch drop table, means 0 catch drop)
  # normalize catch by ocean area
  mutate(catch_init_norm=catch_ind/ocean_areasqkm,
         # (when no cells correspondence in the catch drop table, means 0 catch drop)
         catch_drop_norm=case_when(is.na(catch_drop)~0,
                                   TRUE ~ catch_drop/ocean_areasqkm)) %>%
  # normalize catch by npp
  mutate(catch_init_norm=catch_init_norm/npp,
         catch_drop_norm=catch_drop_norm/npp)


## Compute 99.9th threshold
ndlb_threshold <- quantile(exp_ndlb_dem$catch_init_norm, 0.999, na.rm=TRUE) # 0.7
ndlb_threshold

## calculate relative pressure by normalizing catch values with threshold value 
exp_ndlb_dem <-exp_ndlb_dem %>%
  mutate(catch_init_pressure=catch_init_norm/ndlb_threshold,
         catch_drop_pressure=catch_drop_norm/ndlb_threshold) %>%
  # max value of exposure decrease should be 1 
  # (a few values > 1 when catch drops > 99.9th of fishing exposure in cells)
  mutate(catch_init_pressure=case_when(catch_init_pressure>1~1,
                                       TRUE ~ catch_init_pressure),
         catch_drop_pressure=case_when(catch_drop_pressure>1~1,
                                       TRUE ~ catch_drop_pressure))

ndlb_vect <-vect(exp_ndlb_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")

ndlb_rast_drop <- rasterize(ndlb_vect, raster_template_fishing, field = "catch_drop_pressure") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear")

ndlb_rast_init <- rasterize(ndlb_vect, raster_template_fishing, field = "catch_init_pressure") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

## drop in pressure:
prop_drop_ndlb <-  sum(exp_ndlb_dem$catch_drop_pressure,na.rm=T)/sum(exp_ndlb_dem$catch_init_pressure,na.rm=T)*100 # 21.4% drop 
prop_drop_ndlb
pressure_drop <- bind_rows(pressure_drop,tibble(pressure="non-destruct. dem. low by-catch", decrease=prop_drop_ndlb))

#saveRDS(ndlb_rast_init, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/ndlb_dem_rast_init_npp_2April26.rds")
#saveRDS(ndlb_rast_drop, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/ndlb_dem_rast_drop_npp_2April26.rds")

#### 1.1.4. pelagic low bycatch ####
# fgeartype = 2: hook and line, trolling lines (non tuna), squid jiggers
# fgeartype = 10: purse seines & lampara nets
# fgeartype = 12: tuna pole and line
# fgeartype = 14: tuna purse seines

exp_lb_pel <- catch_disag_df %>%
  filter(f_gear_code %in% c(2,10,12,14)) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(catch_ind)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>%
              mutate(lon_centre=lon_centre+0.25,
                     lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  
  # join to data on catch drop
  left_join(catch_drop %>%
              filter(f_gear_code %in% c(2,10,12,14))%>%
              group_by(new_lat,new_lon) %>%
              summarize(catch_drop=sum(catch_drop_final)),
            by=c("new_lon","new_lat")) %>%
  # (when no cells correspondence in the catch drop table, means 0 catch drop)
  # normalize catch by ocean area
  mutate(catch_init_norm=catch_ind/ocean_areasqkm,
         # (when no cells correspondence in the catch drop table, means 0 catch drop)
         catch_drop_norm=case_when(is.na(catch_drop)~0,
                                   TRUE ~ catch_drop/ocean_areasqkm)) %>%
  # normalize catch by npp
  mutate(catch_init_norm=catch_init_norm/npp,
         catch_drop_norm=catch_drop_norm/npp)


## Compute 99.9th threshold
lb_pel_threshold <- quantile(exp_lb_pel$catch_init_norm, 0.999, na.rm=TRUE) # 6.4
lb_pel_threshold

## calculate relative pressure by normalizing catch values with threshold value 
exp_lb_pel <- exp_lb_pel %>%
  mutate(catch_init_pressure=catch_init_norm/lb_pel_threshold,
         catch_drop_pressure=catch_drop_norm/lb_pel_threshold) %>%
  # max value of exposure decrease should be 1 
  # (a few values > 1 when catch drops > 99.9th of fishing exposure in cells)
  mutate(catch_init_pressure=case_when(catch_init_pressure>1~1,
                                       TRUE ~ catch_init_pressure),
         catch_drop_pressure=case_when(catch_drop_pressure>1~1,
                                       TRUE ~ catch_drop_pressure))

lb_pel_vect <-vect(exp_lb_pel, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")

lb_pel_rast_drop <- rasterize(lb_pel_vect, raster_template_fishing, field = "catch_drop_pressure") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear")

lb_pel_rast_init <- rasterize(lb_pel_vect, raster_template_fishing, field = "catch_init_pressure") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

## drop in pressure:
prop_drop_lb_pel <-  sum(exp_lb_pel$catch_drop_pressure,na.rm=T)/sum(exp_lb_pel$catch_init_pressure,na.rm=T)*100 # 15.6 % drop 
prop_drop_lb_pel
pressure_drop <- bind_rows(pressure_drop,tibble(pressure="pel. low by-catch", decrease=prop_drop_lb_pel))

#saveRDS(lb_pel_rast_init, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/lb_pel_rast_init_npp_2April26.rds")
#saveRDS(lb_pel_rast_drop, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/lb_pel_rast_drop_npp_2April26.rds")

#### 1.1.5. pelagic high bycatch ####
# fgeartype = 3: non-tuna long line
# fgeartype = 8: midwater otter trawls
# fgeartype = 13: tuna long-line

exp_hb_pel <- catch_disag_df %>%
  filter(f_gear_code %in% c(3,8,13)) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(catch_ind)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>%
              mutate(lon_centre=lon_centre+0.25,
                     lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  # join to data on catch drop
  left_join(catch_drop %>%
              filter(f_gear_code %in% c(3,8,13))%>%
              group_by(new_lat,new_lon) %>%
              summarize(catch_drop=sum(catch_drop_final)),
            by=c("new_lon","new_lat")) %>%
  # (when no cells correspondence in the catch drop table, means 0 catch drop)
  # normalize catch by ocean area
  mutate(catch_init_norm=catch_ind/ocean_areasqkm,
         # (when no cells correspondence in the catch drop table, means 0 catch drop)
         catch_drop_norm=case_when(is.na(catch_drop)~0,
                                   TRUE ~ catch_drop/ocean_areasqkm)) %>%
  # normalize catch by npp
  mutate(catch_init_norm=catch_init_norm/npp,
         catch_drop_norm=catch_drop_norm/npp)


## Compute 99.9th threshold
hb_pel_threshold <- quantile(exp_hb_pel$catch_init_norm, 0.999, na.rm=TRUE) # 7.6
hb_pel_threshold

## calculate relative pressure by normalizing catch values with threshold value 
exp_hb_pel <- exp_hb_pel %>%
  mutate(catch_init_pressure=catch_init_norm/hb_pel_threshold,
         catch_drop_pressure=catch_drop_norm/hb_pel_threshold) %>%
  # max value of exposure decrease should be 1 
  # (a few values > 1 when catch drops > 99.9th of fishing exposure in cells)
  mutate(catch_init_pressure=case_when(catch_init_pressure>1~1,
                                       TRUE ~ catch_init_pressure),
         catch_drop_pressure=case_when(catch_drop_pressure>1~1,
                                       TRUE ~ catch_drop_pressure))

hb_pel_vect <-vect(exp_hb_pel, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")

hb_pel_rast_drop <- rasterize(hb_pel_vect, raster_template_fishing, field = "catch_drop_pressure") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear")

hb_pel_rast_init <- rasterize(hb_pel_vect, raster_template_fishing, field = "catch_init_pressure") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

## drop in pressure:
prop_drop_hb_pel <-  sum(exp_hb_pel$catch_drop_pressure,na.rm=T)/sum(exp_hb_pel$catch_init_pressure,na.rm=T)*100 # 10.1% drop 
prop_drop_hb_pel
pressure_drop <- bind_rows(pressure_drop,tibble(pressure="pel. high by-catch", decrease=prop_drop_hb_pel))

#saveRDS(hb_pel_rast_init, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/hb_pel_rast_init_npp_2April26.rds")
#saveRDS(hb_pel_rast_drop, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/hb_pel_rast_drop_npp_2April26.rds")

#write.csv(pressure_drop,"/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/fishery_exposure_drop_2April26.csv")



#### 1.1.6. Summary graph of decrease in exposure ####
pressure_drop_npp <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/fishery_exposure_drop_2April26.csv")

ggplot(data=pressure_drop_npp, aes(x=pressure,y=decrease))+
  geom_bar(stat="identity",width=0.6)+
  coord_flip()+
  theme_classic()+
  labs(x="",y="pressure decrease (%) from dropping farmed catches (npp) norm")



#### 2. Overlap with habitat rasters ####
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


#### 2.1. Initial impact scores : loop over all habitats and fishing ####
init_exp_rasters <- list.files("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/",
  pattern = "rast_init_npp", full.names = TRUE)

# table to store initial vulnerability scores (summed across all pixels)
vuln_init_matrix <- habitat_vuln %>%
  mutate(across(-1, ~ NA))


for(i in 2:ncol(habitat_vuln)){
  # loop over habitats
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

#### 2.2. Drop in pressure: loop over all habitats and fishing ####
# --------------- median vulnerability scores ------------------
drop_exp_rasters <- list.files("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/",
                                                   pattern = "drop_npp_2April26", full.names = TRUE)

# table to store vulnerability drop (summed across all pixels)
vuln_drop_matrix <- habitat_vuln_med %>%
  mutate(across(-1, ~ NA))

for(i in 2:ncol(habitat_vuln)){
  this_habitat <- colnames(habitat_vuln_med)[i]
  for (k in 1:nrow(habitat_vuln)){
    this_pressure <- as.character(habitat_vuln_med[k,1])
    this_vuln <- as.numeric(habitat_vuln_med[k,i])
    # if the habitat has 0 vulnerability to the pressure, can skip that combination
    
    if (this_vuln==0){next}
    
    this_pressure_raster <- rast(drop_exp_rasters[[k]])
    this_habitat_raster <- habitat_rasters[[this_habitat]]
    this_vulnerability_raster <- this_pressure_raster * this_habitat_raster * this_vuln
    vuln_drop_matrix[k,i] <- global(this_vulnerability_raster, "sum", na.rm = TRUE)
    saveRDS(this_vulnerability_raster, 
            paste("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/impact_drop_",
                  this_pressure,"_",this_habitat,"14Jan26.rds",sep=""))
  }
}

#write.csv(vuln_drop_matrix, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/vuln_drop_matrix_2April26.csv")


# --------------- low vulnerability scores ------------------
# table to store vulnerability drop (summed across all pixels)
vuln_drop_matrix_low <- habitat_vuln_low %>%
  mutate(across(-1, ~ NA))

for(i in 2:ncol(habitat_vuln)){
  this_habitat <- colnames(habitat_vuln_low)[i]
  for (k in 1:nrow(habitat_vuln)){
    this_pressure <- as.character(habitat_vuln_low[k,1])
    this_vuln <- as.numeric(habitat_vuln_low[k,i])
    # if the habitat has 0 vulnerability to the pressure, can skip that combination
    
    if (this_vuln==0){next}
    
    this_pressure_raster <- rast(drop_exp_rasters[[k]])
    this_habitat_raster <- habitat_rasters[[this_habitat]]
    this_vulnerability_raster <- this_pressure_raster * this_habitat_raster * this_vuln
    vuln_drop_matrix[k,i] <- global(this_vulnerability_raster, "sum", na.rm = TRUE)
    saveRDS(this_vulnerability_raster, 
            paste("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/impact_drop_",
                  this_pressure,"_",this_habitat,"14Jan26.rds",sep=""))
  }
}

#write.csv(vuln_drop_matrix_low, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/vuln_drop_matrix_low_2April26.csv")


# --------------- high vulnerability scores --------------------
# table to store vulnerability drop (summed across all pixels)
vuln_drop_matrix_high <- habitat_vuln_high %>%
  mutate(across(-1, ~ NA))

for(i in 2:ncol(habitat_vuln)){
  this_habitat <- colnames(habitat_vuln_high)[i]
  for (k in 1:nrow(habitat_vuln)){
    this_pressure <- as.character(habitat_vuln_high[k,1])
    this_vuln <- as.numeric(habitat_vuln_high[k,i])
    # if the habitat has 0 vulnerability to the pressure, can skip that combination
    
    if (this_vuln==0){next}
    
    this_pressure_raster <- rast(drop_exp_rasters[[k]])
    this_habitat_raster <- habitat_rasters[[this_habitat]]
    this_vulnerability_raster <- this_pressure_raster * this_habitat_raster * this_vuln
    vuln_drop_matrix[k,i] <- global(this_vulnerability_raster, "sum", na.rm = TRUE)
    saveRDS(this_vulnerability_raster, 
            paste("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/impact_drop_",
                  this_pressure,"_",this_habitat,"14Jan26.rds",sep=""))
  }
}

#write.csv(vuln_drop_matrix_high, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/vuln_drop_matrix_high_2April26.csv")


#### 3. Linking to species group ####
## 3.4. Summing catch drop per species 
'join the dataset of catch drop to the dataset of all catches using coordinates'
species_drop_1 <- catch_wo_forage %>%
  group_by(new_lat,new_lon,f_gear_code,fao_name,species_name) %>%
  summarize(tot_catch=sum(reported_ind)) %>%
  inner_join(catch_drop, by=c("new_lat","new_lon","f_gear_code","fao_name"))

'all species that can be farmed are fully dropped'
farmed_species_drop_1 <- species_drop_1 %>%
  filter(species_name %in% aqua_prod$scientific_name) %>%
  group_by(species_name,f_gear_code,fao_name) %>%
  summarize(catch_drop=sum(tot_catch))
#sum(farmed_species_drop_1$catch_drop) # 8,752,822

'for species that cannot be farmed, catch drop only in cells with full drops'
unfarmed_species_drop_1 <- species_drop_1 %>%
  filter(!species_name %in% aqua_prod$scientific_name) %>%
  filter(prop_drop_final==1) %>% # only cells with full drop also drop non-farmed species
  group_by(species_name,f_gear_code,fao_name) %>%
  summarize(catch_drop=sum(tot_catch))# 5461 spp because of disaggregation proces...
#sum(unfarmed_species_drop_1$catch_drop) # 797,203



#### 3 - figures ####

levels_habitat <- c("mangroves","salt.marsh","coral.reef","seagrass","d.h.bottom","beach","inttidalmud",    
                    "seamounts","rky.intidal","hard.shelf","hard.slope","rocky.reef","kelp","d.s.benthic", 
                    "suspension.reef","s.t.s.bottom","soft.slope","soft.shelf","deep.waters","surface.waters")

#vuln_drop_matrix <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/vuln_drop_matrix_14Jan26.csv", row.names = 1)
#vuln_drop_matrix_npp <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/vuln_drop_matrix_10March26.csv", row.names = 1)
vuln_drop_matrix_npp <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/vuln_drop_matrix_2April26.csv", row.names = 1)


drop_vuln_scores <- vuln_drop_matrix_npp %>%
  pivot_longer(-pressure,
               names_to = "habitat",
               values_to = "score") %>%
  mutate(score = ifelse(score == 0, NA, score))

#write.csv(drop_vuln_scores,"/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/fishery_habitat_dest_summary_10March26.csv")

drop_vuln_scores_summary <- drop_vuln_scores %>%
  group_by(pressure) %>%
  summarize(score=sum(score,na.rm=T))%>%
  arrange(desc(score))

#### heatmap
ggplot(drop_vuln_scores, aes(x = pressure, y = habitat, fill = score)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(x = "pressure", y = "habitat",fill = "drop in impact") +
  scale_x_discrete(position = "top")

### STACK BARPLOT
ggplot(drop_vuln_scores, aes(x = score, y = habitat, fill = pressure)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1) +
  scale_fill_viridis_d() +
  theme_minimal() +
  labs(x = "decrease in impacts", y = "",fill = "fishing category") 

ggplot(drop_vuln_scores_summary , aes(x = 1, y = score, fill = pressure)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1) +
  scale_fill_manual(values=fishery_cat)+
  theme_classic() +
  coord_flip() +
  labs(y = "decrease in impacts", x = "",fill = "")

#### figures : proportion of impact decrease ####
vuln_decrease <- drop_vuln_scores %>%
  rename("drop_score"="score") %>%
  left_join(init_vuln_scores %>% rename("init_score"="score"),by=c("pressure","habitat")) %>%
  mutate(prop_decrease=drop_score/init_score*100,
         final_impacts=init_score-drop_score) 

tot_habitat <- vuln_decrease %>%
  group_by(habitat) %>%
  summarize(drop_score=sum(drop_score,na.rm=T),
            init_score=sum(init_score,na.rm=T),
            prop_decrease=drop_score/init_score*100)%>%
  mutate(pressure="total") %>%
  dplyr::select(habitat,pressure,drop_score,init_score,prop_decrease)

tot_pressure <- vuln_decrease %>%
  group_by(pressure) %>%
  summarize(drop_score=sum(drop_score,na.rm=T),
            init_score=sum(init_score,na.rm=T),
            prop_decrease=drop_score/init_score*100)%>%
  mutate(habitat="total") %>%
  dplyr::select(habitat,pressure,drop_score,init_score,prop_decrease)

vuln_decrease <- bind_rows(vuln_decrease,tot_habitat,tot_pressure) %>%
  mutate(habitat=factor(habitat,levels=levels_habitat))

### HEATMAP
ggplot(vuln_decrease, aes(x = pressure, y = habitat, fill = prop_decrease)) +
    geom_tile(color = "white") +
    scale_fill_viridis_c() +
    theme_minimal() +
    labs(x = "pressure", y = "habitat",fill = "% decrease in impact") +
    scale_x_discrete(position = "top") +
    #scale_y_reverse() +
    geom_text(aes(label = ifelse(is.na(prop_decrease), "", round(prop_decrease, 0))),
            size = 3, color = "white") 

### STACK BARPLOT
final_vuln_scores_summary <- vuln_decrease %>%
  group_by(pressure) %>%
  summarize(score=sum(final_impacts,na.rm=T))%>%
  arrange(desc(score))

ggplot(final_vuln_scores_summary , aes(x = 1, y = score, fill = pressure)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1) +
  scale_fill_viridis_d() +
  theme_classic() +
  coord_flip() +
  labs(y = "decrease in impacts", x = "",fill = "")

#### 1.3. Data representation ####
vuln_rasters <- readRDS("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/vulnerability-rasters.rds")

#### 1.3.1. Summary values per fishing impact and habitat type ####
#### 1.3.1.1. Exploration for destructive demersal x rocky intertidal ####

## sum of the scaled decrease in pressure
global(vuln_rasters[[1]], "sum", na.rm = TRUE) # 4.63


