library(data.table)
library(janitor)
library(tidyverse)
library(raster)
library(RColorBrewer)
library(furrr)
library(rnaturalearth)

#### 0. Downloads ####
## catch data
catch_drop <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/spatial_catch_drop_1.csv")

cell_id_w <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv") %>%
  janitor::clean_names()

w_country <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_country.csv") %>% 
  janitor::clean_names() 

w_gear <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_gear.csv") %>% 
  janitor::clean_names() 

coord_reallocation <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/fishing_w_reallocated_Gage_GFW_0.5_Nov10_25.csv") %>%
  distinct(lon_centre.x,lat_centre,new_lat,new_lon,cell)

catch_disag_df <- read_csv(file.path("/home/shares/aquaculture/ARF/jacquemont_2025/generated_data/catches_disaggregated_Oct8_25.csv")) %>%
  filter(reported_ind!=0) %>%
  # from cell id to coordinates
  left_join(cell_id_w,by=c("loiczid"="cell")) %>% 
  left_join(w_country,by=c("c_number"="cnumber")) %>% 
  # from original to reallocated coordinates
  left_join(coord_reallocation, by=c("lat_centre","lon_centre"="lon_centre.x"))%>% 
  # modify species name mismatch
  mutate(species_name=case_when(species_name=="pagrus auratus"~"chrysophrys auratus",
                                species_name=="thyrsites atun"~"leionura atun",
                                TRUE ~ species_name)) %>%
  mutate(species_name=str_replace_all(species_name, "_", " "))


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

#summary(habitat_rasters$beach) # values 0 to 1

## vulnerability scores
habitat_vuln <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/habitat_vuln.csv")

#### 1. Physical habitat disturbance ####
### STEPS: 
  # 1.1. Calculating relative max values for fishing disturbance = 99.9th percentile
    #  and scaling relative decrease in benthic disturbance exposure in each raster cell
    # scaled 0 to 1 with 1 = 99.9 th percentile
  # 1.2. Overlapping habitat rasters with exposure raster and 
    # and calculating impact score = vulnerability x exposure


#### 1.0. data prep ####
catch_drop_cells <- catch_drop %>%
  group_by(new_lat,new_lon,f_gear_code)%>%
  summarize(catch_drop=sum(catch_drop_final))

raster_template_fishing <- rast(xmin=-180,xmax=180,ymin=-90,ymax=90,
                                resolution=0.5,crs="EPSG:4326")

#### 1.1. 99th exposure threshold ####
#### 1.1.1. demersal destructive ####
# f_gear_code = 6 : bottom trawl
# f_gear_code = 5 : dredges

exp_d_dem <- catch_disag_df %>%
  filter(f_gear_code %in% 5:6) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(reported_ind)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>%
              mutate(lon_centre=lon_centre+0.25,
                     lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  mutate(catch_ind_norm=catch_ind/ocean_areasqkm) %>%
  # join to data on catch drop
  left_join(catch_drop_cells %>%
              filter(f_gear_code %in% 5:6)%>%
              group_by(new_lat,new_lon) %>%
              summarize(catch_drop=sum(catch_drop)),
                        by=c("new_lon","new_lat")) %>%
  # when no cells correspondence in the catch drop table, means 0 catch drop
  mutate(catch_drop_norm=case_when(is.na(catch_drop)~0,
                              TRUE ~ catch_drop/ocean_areasqkm))

exp_d_dem_threshold <- quantile(exp_d_dem$catch_ind_norm, 0.999, na.rm=TRUE) # 52.23

## normalize catch drop by exposure threshold
exp_d_dem <-exp_d_dem %>%
  mutate(exp_decrease=catch_drop_norm/exp_d_dem_threshold) %>%
  # max value of exposure decrease should be 1 
    # (a few values > 1 when catch drops > 99.9th of fishing exposure in cells)
  mutate(exp_decrease=case_when(exp_decrease>1~1,
                                TRUE ~ exp_decrease))

## rasterize and project in ellipsoid
exp_d_dem_vect <-vect(exp_d_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
exp_d_dem_rast <- rasterize(exp_d_dem_vect, raster_template_fishing, field = "exp_decrease") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  #bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

#### 1.1.2. demersal non-destructive high bycatch ####
# fgeartype = 4: traps
# fgeartype = 9: beach seines, boat seines
# fgeartype = 11: gillnets, driftnets 

exp_ndhb_dem <- catch_disag_df %>%
  filter(f_gear_code %in% c(4,9,11)) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(reported_ind)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>%
              mutate(lon_centre=lon_centre+0.25,
                     lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  mutate(catch_ind_norm=catch_ind/ocean_areasqkm) %>%
  # join to data on catch drop
  left_join(catch_drop_cells %>%
              filter(f_gear_code %in% c(4,9,11))%>%
              group_by(new_lat,new_lon) %>%
              summarize(catch_drop=sum(catch_drop)),
            by=c("new_lon","new_lat")) %>%
  # when no cells correspondence in the catch drop table, means 0 catch drop
  mutate(catch_drop_norm=case_when(is.na(catch_drop)~0,
                                   TRUE ~ catch_drop/ocean_areasqkm))

exp_ndhb_dem_threshold <- quantile(exp_ndhb_dem$catch_ind_norm, 0.999, na.rm=TRUE) # 7.0

## normalize catch drop by exposure threshold
exp_ndhb_dem <-exp_ndhb_dem %>%
  mutate(exp_decrease=catch_drop_norm/exp_ndhb_dem_threshold) %>%
  # max value of exposure decrease should be 1 
  # (a few values > 1 when catch drops > 99.9th of fishing exposure in cells)
  mutate(exp_decrease=case_when(exp_decrease>1~1,
                                TRUE ~ exp_decrease))

## rasterize and project in ellipsoid
exp_ndhb_dem_vect <-vect(exp_ndhb_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
exp_ndhb_dem_rast <- rasterize(exp_ndhb_dem_vect, raster_template_fishing, field = "exp_decrease") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  #bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

#### 1.1.3. demersal non-destructive low bycatch ####
## fgearcode = 1: highly targeted (diving/hand grabbed/harpoon/spears);

exp_ndlb_dem <- catch_disag_df %>%
  filter(f_gear_code ==1) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(reported_ind)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>%
              mutate(lon_centre=lon_centre+0.25,
                     lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  mutate(catch_ind_norm=catch_ind/ocean_areasqkm) %>%
  # join to data on catch drop
  left_join(catch_drop_cells %>%
              filter(f_gear_code == 1)%>%
              group_by(new_lat,new_lon) %>%
              summarize(catch_drop=sum(catch_drop)),
            by=c("new_lon","new_lat")) %>%
  # when no cells correspondence in the catch drop table, means 0 catch drop
  mutate(catch_drop_norm=case_when(is.na(catch_drop)~0,
                                   TRUE ~ catch_drop/ocean_areasqkm))

exp_ndlb_dem_threshold <- quantile(exp_ndlb_dem$catch_ind_norm, 0.999, na.rm=TRUE) # 0.82

## normalize catch drop by exposure threshold
exp_ndlb_dem <-exp_ndlb_dem %>%
  mutate(exp_decrease=catch_drop_norm/exp_ndlb_dem_threshold) %>%
  # max value of exposure decrease should be 1 
  # (a few values > 1 when catch drops > 99.9th of fishing exposure in cells)
  mutate(exp_decrease=case_when(exp_decrease>1~1,
                                TRUE ~ exp_decrease))

## rasterize and project in ellipsoid
exp_ndlb_dem_vect <-vect(exp_ndlb_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
exp_ndlb_dem_rast <- rasterize(exp_ndlb_dem_vect, raster_template_fishing, field = "exp_decrease") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  #bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

#### 1.1.4. pelagic low bycatch ####
# fgeartype = 2: hook and line, trolling lines (non tuna), squid jiggers
# fgeartype = 10: purse seines & lampara nets
# fgeartype = 12: tuna pole and line
# fgeartype = 14: tuna purse seines

exp_lb_pel <- catch_disag_df %>%
  filter(f_gear_code %in% c(2,10,12,14)) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(reported_ind)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>%
              mutate(lon_centre=lon_centre+0.25,
                     lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  mutate(catch_ind_norm=catch_ind/ocean_areasqkm) %>%
  # join to data on catch drop
  left_join(catch_drop_cells %>%
              filter(f_gear_code %in% c(2,10,12,14))%>%
              group_by(new_lat,new_lon) %>%
              summarize(catch_drop=sum(catch_drop)),
            by=c("new_lon","new_lat")) %>%
  # when no cells correspondence in the catch drop table, means 0 catch drop
  mutate(catch_drop_norm=case_when(is.na(catch_drop)~0,
                                   TRUE ~ catch_drop/ocean_areasqkm))

exp_lb_pel_threshold <- quantile(exp_lb_pel$catch_ind_norm, 0.999, na.rm=TRUE) # 4.6


## normalize catch drop by exposure threshold
exp_lb_pel <-exp_lb_pel %>%
  mutate(exp_decrease=catch_drop_norm/exp_lb_pel_threshold) %>%
  # max value of exposure decrease should be 1 
  # (a few values > 1 when catch drops > 99.9th of fishing exposure in cells)
  mutate(exp_decrease=case_when(exp_decrease>1~1,
                                TRUE ~ exp_decrease))

## rasterize and project in ellipsoid
exp_lb_pel_vect <-vect(exp_lb_pel, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
exp_lb_pel_rast <- rasterize(exp_lb_pel_vect, raster_template_fishing, field = "exp_decrease") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  #bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

#### 1.1.5. pelagic high bycatch ####
# fgeartype = 8: midwater otter trawls
# fgeartype = 13: tuna long-line

exp_hb_pel <- catch_disag_df %>%
  filter(f_gear_code %in% c(8,13)) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(reported_ind)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>%
              mutate(lon_centre=lon_centre+0.25,
                     lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  mutate(catch_ind_norm=catch_ind/ocean_areasqkm) %>%
  # join to data on catch drop
  left_join(catch_drop_cells %>%
              filter(f_gear_code %in% c(8,13))%>%
              group_by(new_lat,new_lon) %>%
              summarize(catch_drop=sum(catch_drop)),
            by=c("new_lon","new_lat")) %>%
  # when no cells correspondence in the catch drop table, means 0 catch drop
  mutate(catch_drop_norm=case_when(is.na(catch_drop)~0,
                                   TRUE ~ catch_drop/ocean_areasqkm))

exp_hb_pel_threshold <- quantile(exp_hb_pel$catch_ind_norm, 0.999, na.rm=TRUE) # 5.5

## normalize catch drop by exposure threshold
exp_hb_pel <-exp_hb_pel %>%
  mutate(exp_decrease=catch_drop_norm/exp_hb_pel_threshold) %>%
  # max value of exposure decrease should be 1 
  # (a few values > 1 when catch drops > 99.9th of fishing exposure in cells)
  mutate(exp_decrease=case_when(exp_decrease>1~1,
                                TRUE ~ exp_decrease))

nrow(exp_hb_pel %>%filter(exp_decrease>0.1)) ## only 76 cells with 10% reduction in pressure exposure

## rasterize and project in ellipsoid
exp_hb_pel_vect <-vect(exp_hb_pel, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
exp_hb_pel_rast <- rasterize(exp_hb_pel_vect, raster_template_fishing, field = "exp_decrease") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  #bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

plot(exp_hb_pel_rast)

#### 1.2. Overlap with habitat rasters ####
#### 1.2.1. Test with "hard slopes" and "pelagic high by-catch ####
hard_slopes_rast <- habitat_rasters$`hard-slope`
plot(hard_slopes_rast)

hard_slopes_vuln <- habitat_vuln %>%
  dplyr::select(pressure,hard_slope)

### hard slopes x pelagic high by-catch
hard_slopes_hb_pel <- hard_slopes_rast * exp_hb_pel_rast 
plot(hard_slopes_hb_pel)

vuln_hard_slopes_hb_pel <- hard_slopes_vuln$hard_slope[hard_slopes_vuln$pressure=="pel_hb"]
hard_slopes_hb_pel_vuln <- hard_slopes_rast * exp_hb_pel_rast*vuln_hard_slopes_hb_pel



#### 2. Species vulnerability ####