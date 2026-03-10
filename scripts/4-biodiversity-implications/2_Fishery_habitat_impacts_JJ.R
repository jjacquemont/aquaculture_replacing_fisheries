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

## NPP data
npp <- dir("/home/shares/ohi/git-annex/impact_acceleration/stressors/comm_fish/int/npp_annual/",
           pattern = "tif",
           full.names = TRUE)

## habitat layers 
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

## vulnerability scores
habitat_vuln <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/habitat_vuln.csv") %>%
  # select fishing pressures
  filter(pressure %in% c("dem_dest","dem_nd_hb","dem_nd_lb","pel_hb","pel_lb")) %>%
  # rescale from 0 to 4 to 0 to 1
  mutate(across(where(is.numeric), ~ . / 4))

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

exp_drop <- tibble(pressure=as.character(),decrease=as.numeric())

#### 1.1. 99.9 th exposure threshold -- ALL SAVED ####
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

## calculate initial exposure and drop in exposure by normalizing catch values with threshold 
exp_d_dem <- exp_d_dem %>%
  mutate(exp_init=catch_ind_norm/exp_d_dem_threshold,
         exp_drop=catch_drop_norm/exp_d_dem_threshold) %>%
  # max value of exposure decrease should be 1 
  # (a few values > 1 when catch drops > 99.9th of fishing exposure in cells)
  mutate(exp_drop=case_when(exp_drop>1~1,
                                TRUE ~ exp_drop),
         exp_init=case_when(exp_init>1~1,
                            TRUE ~ exp_init))

## rasterize and project in ellipsoid
d_dem_vect_drop <-vect(exp_d_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
d_dem_rast_drop <- rasterize(d_dem_vect_drop, raster_template_fishing, field = "exp_drop") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

d_dem_vect_init <-vect(exp_d_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
d_dem_rast_init <- rasterize(d_dem_vect_init, raster_template_fishing, field = "exp_init") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

## drop in exposure:
prop_drop_d_dem <-  sum(exp_d_dem$exp_drop,na.rm=T)/sum(exp_d_dem$exp_init,na.rm=T)*100 # 12% drop 
exp_drop <- bind_rows(exp_drop,tibble(pressure="destruct. dem.",decrease=prop_drop_d_dem))

#saveRDS(d_dem_rast_init, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/d_dem_rast_init_14Jan26.rds")
#saveRDS(d_dem_rast_drop, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/d_dem_rast_drop_14Jan26.rds")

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

## calculate initial exposure and drop in exposure by normalizing catch values with threshold 
exp_ndhb_dem <- exp_ndhb_dem %>%
  mutate(exp_init=catch_ind_norm/exp_ndhb_dem_threshold,
         exp_drop=catch_drop_norm/exp_ndhb_dem_threshold) %>%
  # max value of exposure decrease should be 1 
  # (a few values > 1 when catch drops > 99.9th of fishing exposure in cells)
  mutate(exp_drop=case_when(exp_drop>1~1,
                            TRUE ~ exp_drop),
         exp_init=case_when(exp_init>1~1,
                            TRUE ~ exp_init))

## rasterize and project in ellipsoid
ndhb_dem_vect_drop <-vect(exp_ndhb_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
ndhb_dem_rast_drop <- rasterize(ndhb_dem_vect_drop, raster_template_fishing, field = "exp_drop") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

ndhb_dem_vect_init <-vect(exp_ndhb_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
ndhb_dem_rast_init <- rasterize(ndhb_dem_vect_init, raster_template_fishing, field = "exp_init") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

## drop in exposure:
prop_drop_ndhb_dem <- sum(exp_ndhb_dem$exp_drop,na.rm=T)/sum(exp_ndhb_dem$exp_init,na.rm=T)*100 # 19% drop 
exp_drop <- bind_rows(exp_drop,tibble(pressure="non-destruct. hb dem.",decrease=prop_drop_ndhb_dem))

#saveRDS(ndhb_dem_rast_init, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/ndhb_dem_rast_init_14Jan26.rds")
#saveRDS(ndhb_dem_rast_drop, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/ndhb_dem_rast_drop_14Jan26.rds")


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

exp_ndlb_dem_threshold <- quantile(exp_ndlb_dem$catch_ind_norm, 0.999, na.rm=TRUE) # 5.73

## calculate initial exposure and drop in exposure by normalizing catch values with threshold 
exp_ndlb_dem <- exp_ndlb_dem %>%
  mutate(exp_init=catch_ind_norm/exp_ndlb_dem_threshold,
         exp_drop=catch_drop_norm/exp_ndlb_dem_threshold) %>%
  # max value of exposure decrease should be 1 
  # (a few values > 1 when catch drops > 99.9th of fishing exposure in cells)
  mutate(exp_drop=case_when(exp_drop>1~1,
                            TRUE ~ exp_drop),
         exp_init=case_when(exp_init>1~1,
                            TRUE ~ exp_init))

## rasterize and project in ellipsoid
ndlb_dem_vect_drop <-vect(exp_ndlb_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
ndlb_dem_rast_drop <- rasterize(ndlb_dem_vect_drop, raster_template_fishing, field = "exp_drop") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

ndlb_dem_vect_init <-vect(exp_ndlb_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
ndlb_dem_rast_init <- rasterize(ndlb_dem_vect_init, raster_template_fishing, field = "exp_init") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

## drop in exposure:
prop_drop_ndlb_dem <- sum(exp_ndlb_dem$exp_drop,na.rm=T)/sum(exp_ndlb_dem$exp_init,na.rm=T)*100 # 33% drop 
exp_drop <- bind_rows(exp_drop,tibble(pressure="non-destruct. lb dem.",decrease=prop_drop_ndlb_dem))

#saveRDS(ndlb_dem_rast_init, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/ndlb_dem_rast_init_14Jan26.rds")
#saveRDS(ndlb_dem_rast_drop, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/ndlb_dem_rast_drop_14Jan26.rds")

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


## calculate initial exposure and drop in exposure by normalizing catch values with threshold 
exp_lb_pel <- exp_lb_pel %>%
  mutate(exp_init=catch_ind_norm/exp_lb_pel_threshold,
         exp_drop=catch_drop_norm/exp_lb_pel_threshold) %>%
  # max value of exposure decrease should be 1 
  # (a few values > 1 when catch drops > 99.9th of fishing exposure in cells)
  mutate(exp_drop=case_when(exp_drop>1~1,
                            TRUE ~ exp_drop),
         exp_init=case_when(exp_init>1~1,
                            TRUE ~ exp_init))

## rasterize and project in ellipsoid
lb_pel_vect_drop <-vect(exp_lb_pel, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
lb_pel_rast_drop <- rasterize(lb_pel_vect_drop, raster_template_fishing, field = "exp_drop") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

lb_pel_vect_init <-vect(exp_lb_pel, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
lb_pel_rast_init <- rasterize(lb_pel_vect_init, raster_template_fishing, field = "exp_init") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

## drop in exposure:
prop_drop_lb_pel <- sum(exp_lb_pel$exp_drop,na.rm=T)/sum(exp_lb_pel$exp_init,na.rm=T)*100 # 10% drop 
exp_drop <- bind_rows(exp_drop,tibble(pressure="lb pel.",decrease=prop_drop_lb_pel))

#saveRDS(lb_pel_rast_init, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/lb_pel_rast_init_14Jan26.rds")
#saveRDS(lb_pel_rast_drop, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/lb_pel_rast_drop_14Jan26.rds")

#### 1.1.5. pelagic high bycatch ####
# fgeartype = 3: non-tuna long line
# fgeartype = 8: midwater otter trawls
# fgeartype = 13: tuna long-line

exp_hb_pel <- catch_disag_df %>%
  filter(f_gear_code %in% c(3,8,13)) %>%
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

exp_hb_pel_threshold <- quantile(exp_hb_pel$catch_ind_norm, 0.999, na.rm=TRUE) # 25.6

## normalize catch drop by exposure threshold
## calculate initial exposure and drop in exposure by normalizing catch values with threshold 
exp_hb_pel <- exp_hb_pel %>%
  mutate(exp_init=catch_ind_norm/exp_hb_pel_threshold,
         exp_drop=catch_drop_norm/exp_hb_pel_threshold) %>%
  # max value of exposure decrease should be 1 
  # (a few values > 1 when catch drops > 99.9th of fishing exposure in cells)
  mutate(exp_drop=case_when(exp_drop>1~1,
                            TRUE ~ exp_drop),
         exp_init=case_when(exp_init>1~1,
                            TRUE ~ exp_init))

## rasterize and project in ellipsoid
hb_pel_vect_drop <-vect(exp_hb_pel, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
hb_pel_rast_drop <- rasterize(hb_pel_vect_drop, raster_template_fishing, field = "exp_drop") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

hb_pel_vect_init <-vect(exp_hb_pel, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
hb_pel_rast_init <- rasterize(hb_pel_vect_init, raster_template_fishing, field = "exp_init") %>%
  # from degrees to meters
  project(crs_habitat) %>%
  # adjusting resolution to habitat layer
  # bilinear: interpolation for continuous variables
  resample(raster_template_habitat, method = "bilinear") 

plot(hb_pel_rast_init)
plot(hb_pel_rast_drop)

## drop in exposure:
prop_drop_hb_pel <- sum(exp_hb_pel$exp_drop,na.rm=T)/sum(exp_hb_pel$exp_init,na.rm=T)*100 # 10% drop 
exp_drop <- bind_rows(exp_drop,tibble(pressure="hb pel.",decrease=prop_drop_hb_pel))

#saveRDS(hb_pel_rast_init, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/hb_pel_rast_init_14Jan26.rds")
#saveRDS(hb_pel_rast_drop, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/hb_pel_rast_drop_14Jan26.rds")

#write.csv(exp_drop,"/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/fishery_exposure_drop.csv")


#### 1.1.6. Summary graph of decrease in exposure ####

ggplot(data=exp_drop, aes(x=pressure,y=decrease))+
  geom_bar(stat="identity",width=0.6)+
  coord_flip()+
  theme_classic()+
  labs(x="",y="exposure decrease (%) from dropping farmed catches")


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


#### 1.2.2. Initial impact scores : loop over all habitats and fishing ####
init_exp_rasters <- list.files("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/",
  pattern = "rast_init_", full.names = TRUE)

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

#write.csv(vuln_init_matrix, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/vuln_init_matrix_14Jan26.csv")

#### figures ####
levels_habitat <- c("mangroves","salt.marsh","coral.reef","seagrass","d.h.bottom","beach","inttidalmud",    
                    "seamounts","rky.intidal","hard.shelf","hard.slope","rocky.reef","kelp","d.s.benthic", 
                    "suspension.reef","s.t.s.bottom","soft.slope","soft.shelf","deep.waters","surface.waters")

vuln_init_matrix <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/vuln_init_matrix_14Jan26.csv", row.names = 1)

init_vuln_scores <- vuln_init_matrix %>%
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

#### 1.2.3. Drop in pressure: loop over all habitats and fishing ####
drop_exp_rasters <- list.files("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/habitat_degradation_rasters/",
                                                   pattern = "_rast_drop_", full.names = TRUE)

# table to store vulnerability drop (summed across all pixels)
vuln_drop_matrix <- habitat_vuln %>%
  mutate(across(-1, ~ NA))

for(i in 2:ncol(habitat_vuln)){
  this_habitat <- colnames(habitat_vuln)[i]
  for (k in 1:nrow(habitat_vuln)){
    this_pressure <- as.character(habitat_vuln[k,1])
    this_vuln <- as.numeric(habitat_vuln[k,i])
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

#write.csv(vuln_drop_matrix, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/vuln_drop_matrix_14Jan26.csv")


#### figures ####

levels_habitat <- c("mangroves","salt.marsh","coral.reef","seagrass","d.h.bottom","beach","inttidalmud",    
                    "seamounts","rky.intidal","hard.shelf","hard.slope","rocky.reef","kelp","d.s.benthic", 
                    "suspension.reef","s.t.s.bottom","soft.slope","soft.shelf","deep.waters","surface.waters")

vuln_drop_matrix <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/vuln_drop_matrix_14Jan26.csv", row.names = 1)

drop_vuln_scores <- vuln_drop_matrix %>%
  pivot_longer(-pressure,
               names_to = "habitat",
               values_to = "score") %>%
  mutate(score = ifelse(score == 0, NA, score))%>%
  mutate(habitat=factor(habitat,levels=levels_habitat))

#write.csv(drop_vuln_scores,"/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/fishery_habitat_dest_summary_15Jan26.csv")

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


#### 2. Species vulnerability ####