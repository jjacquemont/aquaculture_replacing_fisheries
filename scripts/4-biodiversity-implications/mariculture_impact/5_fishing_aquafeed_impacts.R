## ------------ 0.1. catch data ---------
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
  group_by(new_lat,new_lon,f_gear_code,species_name,genus) %>%
  summarize(catch_ind=sum(reported_ind),discards_ind=sum(discards_ind))

catch_disag_vect <- vect(catch_disag_df %>% distinct(new_lon,new_lat), geom = c("new_lon", "new_lat"), crs = "EPSG:4326")

raster_template_fishing <- rast(xmin=-180,xmax=180,ymin=-90,ymax=90,
                                resolution=0.5,crs="EPSG:4326")

# ----------------- catch drop per seafood group ---------------------
species_to_cat <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/fished_sp_to_mariculture_cat_30March26.csv")

'file with values of dropped catch per species and gear type produced in "2-fishery-reduction" '
seafood_drop <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_gear_catch_drop_1_30March26.csv") %>%
  
  # from species to mariculture categories
  left_join(species_to_cat,by="species_name") %>%
  group_by(mapping_cat) %>%
  summarize(catch_drop=sum(catch_drop))%>%
  rename(seafood=mapping_cat,catch_drop_tonnes=catch_drop)

sum(seafood_drop$catch_drop_tonnes)

#write_csv(seafood_drop,"/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/seafood_group_drop_totals_15April25.csv")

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

fishing_threshold_99 <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/fishing_threshold_99_9April26.csv")

## -------------------------- 0.5 aquafeed requirements -----------------------------
fishmeal_df <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/aquafeed/tonnes_pelagics_by_rgn.csv")

fishmeal <- fishmeal_df %>%
  pivot_wider(names_from = c(fofm_conc,fcr_value),
              values_from = c(tonnes_pelagics,fifo)) %>%
  group_by(group,fifo_fofm_mid_fcr_mid) %>%
  summarize(tonnes_pelagics_fofm_mid_fcr_mid=sum(tonnes_pelagics_fofm_mid_fcr_mid,na.rm=T),
            tonnes_pelagics_fofm_upper_fcr_upper=sum(tonnes_pelagics_fofm_upper_fcr_upper,na.rm=T),
            tonnes_pelagics_fofm_lower_fcr_lower=sum(tonnes_pelagics_fofm_lower_fcr_lower,na.rm=T),
            catch_drop=sum(catch_drop, na.rm=T)) %>%
  ungroup() %>%
  mutate(tot_estimate_upper=sum(tonnes_pelagics_fofm_upper_fcr_upper,na.rm=T),
         tot_estimate_lower=sum(tonnes_pelagics_fofm_lower_fcr_lower,na.rm=T)) 

sum(fishmeal$tonnes_pelagics_fofm_mid_fcr_mid) / 10^6 # 19.2


# ------------- 0.6 taxonomic data -------------------
source('/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/disaggregation_Casey/common_fxns.R')
source('/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/disaggregation_Casey/stressor_fxns.R')

# table assigning the genus, family, order, class, and phylum of each WorMS species
spp_taxa <- assemble_worms(aspect = 'short') 

#------------- 0.7. total replacement by seafood group -------------
species_to_cat <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/fished_sp_to_mariculture_cat_30March26.csv")

'file with values of dropped catch per species and gear type produced in "2-fishery-reduction" '
seafood_drop<- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_gear_catch_drop_1_30March26.csv") %>%
  
  # from species to mariculture categories
  left_join(species_to_cat,by="species_name") %>%
  group_by(mapping_cat) %>%
  summarize(catch_drop=sum(catch_drop))


#------------- 1. Forage fish catches ---------------
# list of forage species
forage_spp <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/forage_spp_2April26.csv")

# ------- forage fish required to expand mariculture
forage_target_mid <- sum(fishmeal %>% pull(tonnes_pelagics_fofm_mid_fcr_mid))
forage_target_high <- sum(fishmeal %>% pull(tonnes_pelagics_fofm_upper_fcr_upper))
forage_target_low <- sum(fishmeal %>% pull(tonnes_pelagics_fofm_lower_fcr_lower))

#--------- dataset with forage catches by cell
forage_catch <- catch_disag_df %>%
  group_by(species_name) %>%
  filter(species_name %in% forage_spp$species | genus %in% forage_spp$species) %>%
  ungroup() %>%
  group_by(new_lat,new_lon,f_gear_code) %>%
  summarize(catch_ind=sum(catch_ind)) %>%
  group_by(new_lat,new_lon) %>%
  mutate(tot_forage_cell=sum(catch_ind)) %>%
  ungroup %>%
  arrange(desc(tot_forage_cell)) %>%
  mutate(cumsum_catch=cumsum(catch_ind)) 

sum(forage_catch$catch_ind) / 10^6 # 16.6 Mt OK 

' calculate impact estimate for low target because other targets exceed the 
total amount of forage fish caught, and derive mid and low estimates afterwards'
forage_catch_low <- forage_catch %>%
  filter(cumsum_catch < forage_target_low)

' the correcting factor that will need to calculate end impacts are:'
corrector_mid <- forage_target_mid/ sum(forage_catch$catch_ind) # 1.15
corrector_high <- forage_target_high/ sum(forage_catch$catch_ind) # 2.27

#------------- 2. Fishing pressures ####
#--------- demersal destructive 
d_dem_threshold <- fishing_threshold_99 %>% filter(geartype=="d_dem") %>% pull(threshold)

forage_d_dem <- forage_catch_low %>%
  filter(f_gear_code %in% 5:6) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(catch_ind,na.rm=T)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>% mutate(lon_centre=lon_centre+0.25,
                                 lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  
  # normalize by cell area, npp, threshold
  mutate(catch_norm=catch_ind/ocean_areasqkm) %>%
  # normalize catch by npp
  mutate(catch_norm=catch_norm/npp) %>%
  mutate(pressure=catch_norm/d_dem_threshold)

d_dem_vect <-vect(forage_d_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
d_dem_rast <- rasterize(d_dem_vect, raster_template_fishing, field = "pressure") %>%
  project(crs_habitat) %>%
  resample(raster_template_habitat, method = "bilinear")


#--------- demersal non-destructive high bycatch
ndhb_dem_threshold <- fishing_threshold_99 %>% filter(geartype=="ndhb_dem") %>% pull(threshold)

forage_ndhb_dem <- forage_catch_low %>%
  filter(f_gear_code %in% c(4,9,11)) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(catch_ind,na.rm=T)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>% mutate(lon_centre=lon_centre+0.25,
                                 lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  
  # normalize by cell area, npp, threshold
  mutate(catch_norm=catch_ind/ocean_areasqkm) %>%
  # normalize catch by npp
  mutate(catch_norm=catch_norm/npp) %>%
  mutate(pressure=catch_norm/ndhb_dem_threshold)

ndhb_dem_vect <-vect(forage_ndhb_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
ndhb_dem_rast <- rasterize(ndhb_dem_vect, raster_template_fishing, field = "pressure") %>%
  project(crs_habitat) %>%
  resample(raster_template_habitat, method = "bilinear")

#--------- demersal non-destructive low bycatch
ndlb_dem_threshold <- fishing_threshold_99 %>% filter(geartype=="ndlb_dem") %>% pull(threshold)

forage_ndlb_dem <- forage_catch_low %>%
  filter(f_gear_code %in% c(4,9,11)) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(catch_ind,na.rm=T)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>% mutate(lon_centre=lon_centre+0.25,
                                 lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  
  # normalize by cell area, npp, threshold
  mutate(catch_norm=catch_ind/ocean_areasqkm) %>%
  # normalize catch by npp
  mutate(catch_norm=catch_norm/npp) %>%
  mutate(pressure=catch_norm/ndlb_dem_threshold)

ndlb_dem_vect <-vect(forage_ndlb_dem, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
ndlb_dem_rast <- rasterize(ndlb_dem_vect, raster_template_fishing, field = "pressure") %>%
  project(crs_habitat) %>%
  resample(raster_template_habitat, method = "bilinear")

#--------- pelagic low bycatch
lb_pel_threshold <- fishing_threshold_99 %>% filter(geartype=="lb_pel") %>% pull(threshold)

forage_lb_pel <- forage_catch_low %>%
  filter(f_gear_code %in% c(2,10,12,14)) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(catch_ind,na.rm=T)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>% mutate(lon_centre=lon_centre+0.25,
                                 lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  
  # normalize by cell area, npp, threshold
  mutate(catch_norm=catch_ind/ocean_areasqkm) %>%
  # normalize catch by npp
  mutate(catch_norm=catch_norm/npp) %>%
  mutate(pressure=catch_norm/lb_pel_threshold)

lb_pel_vect <-vect(forage_lb_pel, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
lb_pel_rast <- rasterize(lb_pel_vect, raster_template_fishing, field = "pressure") %>%
  project(crs_habitat) %>%
  resample(raster_template_habitat, method = "bilinear")

#--------- pelagic high bycatch
hb_pel_threshold <- fishing_threshold_99 %>% filter(geartype=="hb_pel") %>% pull(threshold)

forage_hb_pel <- forage_catch_low %>%
  filter(f_gear_code %in% c(2,10,12,14)) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ind=sum(catch_ind,na.rm=T)) %>%
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>% mutate(lon_centre=lon_centre+0.25,
                                 lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%
  left_join(npp_table, by=c("new_lon","new_lat")) %>%
  
  # normalize by cell area, npp, threshold
  mutate(catch_norm=catch_ind/ocean_areasqkm) %>%
  # normalize catch by npp
  mutate(catch_norm=catch_norm/npp) %>%
  mutate(pressure=catch_norm/hb_pel_threshold)

hb_pel_vect <-vect(forage_hb_pel, geom = c("new_lon", "new_lat"), crs = "EPSG:4326")
hb_pel_rast <- rasterize(hb_pel_vect, raster_template_fishing, field = "pressure") %>%
  project(crs_habitat) %>%
  resample(raster_template_habitat, method = "bilinear")



#------------- 3. Fishing impacts - WRITTEN ####
pressure_rasters <- list(d_dem_rast,ndhb_dem_rast,ndlb_dem_rast,hb_pel_rast,lb_pel_rast)
names(pressure_rasters)=c("d_dem","dem_nd_hb", "dem_nd_lb","pel_hb", "pel_lb")

impact_fishing_forage <- tibble(gear_type=c(),habitat=c(),impact_score=c())

impact_list <- list()
idx <- 1

for(i in 2:ncol(habitat_vuln_med)){
  this_habitat <- colnames(habitat_vuln_med)[i]
  
  for (k in 1:nrow(habitat_vuln_med)){
    this_pressure <- as.character(habitat_vuln_med[k,1])
    this_vuln <- as.numeric(habitat_vuln_med[k,i])
    # if the habitat has 0 vulnerability to the pressure, can skip that combination
    
    if (this_vuln==0){next}
    
    # multi-layer raster with one layer per seafood group
    this_pressure_raster <- pressure_rasters[[k]]
    this_habitat_raster <- habitat_rasters[[this_habitat]]
    this_impact_raster <- this_pressure_raster * this_habitat_raster * this_vuln
    tot_impact <- global(this_impact_raster, "sum", na.rm = TRUE)
    
    impact_list[[idx]] <- tibble(gear_type = this_pressure, habitat = this_habitat,
      impact_score = tot_impact)
    
    idx <- idx + 1
    #impact_fishing_forage <- rbind(impact_fishing_forage,
     #                             tibble(gear_type=this_pressure,
      #                                   habitat=this_habitat,
       #                                  impact_score=tot_impact))
    }
}

impact_forage <- bind_rows(impact_list) %>%
  # multiply by 10 because each grid cell in 10km2
  # divide by 5 because each fishing gear type contributes to 1/5th of total fishing pressure
  mutate(impact_score=impact_score[,1]*10/5)

sum(impact_forage$impact_score,na.rm=T) # 31,238
#write.csv(impact_forage, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/habitat_impact_aquafeed_16April26.csv")


#------------- 4. Figure ####
levels_habitat <- rev(c("mangroves", "salt-marsh", "coral-reef", "seagrass", "d-h-bottom", "beach",
                        "inttidalmud", "seamounts", "rky-intidal", "hard-shelf", "hard-slope",
                        "rocky-reef", "kelp", "d-s-benthic", "suspension-reef", "s-t-s-bottom",
                        "soft-slope", "soft-shelf", "deep-waters", "surface-waters"))

levels_mariculture <- c("Tunas","Marine fishes","Salmonids",
                        "Bivalves", "Crustaceans","Shrimps")

fishery_cat <- c("#deebf7","#9ecae1","#807dba","#08519c","#54278f")

impact_forage <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/habitat_impact_aquafeed_16April26.csv")


impact_forage_graph <- impact_forage %>%
  mutate(habitat=factor(habitat,levels=levels_habitat)) 

impact_forage_summary <- impact_forage_graph %>%
  group_by(gear_type) %>%
  summarize(impact_score=sum(impact_score,na.rm=T))%>%
  arrange(desc(impact_score))

## ----------- figures by gear type ---------
## by habitat
ggplot(impact_forage_graph, aes(x = impact_score, y = habitat, fill = gear_type)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  scale_fill_manual(values=fishery_cat)+
  theme_minimal() +
  labs(x = "impact from aquafeed fishing", y = "",fill = "fishing category") 

## stacked
ggplot(impact_forage_summary , aes(x = 1, y = impact_score, fill = gear_type)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  scale_fill_manual(values=fishery_cat)+
  theme_classic() +
  coord_flip() +
  labs(y = "impact from aquafeed fishing", x = "",fill = "")

## ----------- by seafood group: data prep ---------
levels_mariculture <- c("By-catch","Tunas","Marine fishes","Salmonids",
                        "Bivalves", "Crustaceans","Shrimps")

seafood_forage <- fishmeal %>%
  dplyr::select(group,tonnes_pelagics_fofm_mid_fcr_mid,tonnes_pelagics_fofm_upper_fcr_upper,tonnes_pelagics_fofm_lower_fcr_lower) %>%
  
  mutate(prop_forage_mid=tonnes_pelagics_fofm_mid_fcr_mid/sum(fishmeal$tonnes_pelagics_fofm_mid_fcr_mid),
         prop_forage_high=tonnes_pelagics_fofm_upper_fcr_upper/sum(fishmeal$tonnes_pelagics_fofm_mid_fcr_mid),
         prop_forage_low=tonnes_pelagics_fofm_lower_fcr_lower/sum(fishmeal$tonnes_pelagics_fofm_mid_fcr_mid),
         
         impact_score_mid=prop_forage_mid*sum(impact_forage_summary$impact_score),
         impact_score_high=prop_forage_high*sum(impact_forage_summary$impact_score),
         impact_score_low=prop_forage_low*sum(impact_forage_summary$impact_score),
         
         estimate_high=sum(impact_score_high),
         estimate_low=sum(impact_score_low),
         
         group=factor(group,levels=levels_mariculture))


impact_forage_seafood <- impact_forage_graph %>%
  group_by(habitat) %>%
  summarize(impact_score=sum(impact_score,na.rm=T)) %>%
  cross_join(seafood_forage %>% 
               dplyr::select(group,prop_forage_mid,prop_forage_high,prop_forage_low)) %>%

   mutate(impact_score_mid=prop_forage_mid*impact_score,
         impact_score_high=prop_forage_high*impact_score,
         impact_score_low=prop_forage_low*impact_score) %>%
  
  group_by(habitat) %>%
  mutate(estimate_high=sum(impact_score_high),
         estimate_low=sum(impact_score_low)) %>%
  ungroup() %>%
  left_join(seafood_drop, by=c("group"="mapping_cat")) %>%
  mutate(across(where(is.numeric) & !all_of("catch_drop"), ~ .x / catch_drop,
                .names = "{.col}_pert")) %>%
  
  # upper and lower estimates by habitat
  group_by(habitat) %>%
  mutate(estimate_mid_hab_pert=sum(impact_score_mid_pert,na.rm=T),
         estimate_high_hab_pert=sum(impact_score_high_pert,na.rm=T),
         estimate_low_hab_pert=sum(impact_score_low_pert,na.rm=T)) %>%
  ungroup() %>%
  mutate(group=factor(group,levels=levels_mariculture))
         
         
# ----------------- by seafood group: total disruption --------------

## by habitat
ggplot(impact_forage_seafood, aes(x = impact_score_mid, y = habitat, fill =group)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.9) +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(xmax = estimate_high, xmin=estimate_low),width=0.1)+
  coord_trans(x="sqrt")+
  scale_x_continuous(breaks = c(0, 5000,10000,20000))+
  theme_minimal() +
  labs(x = "impact from aquafeed fishing", y = "",fill = "fishing category") 



## stacked
mariculture_aquafeed_fishing_summary <- ggplot(seafood_forage , aes(y = 1, x = impact_score_mid, fill = group)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,orientation = "y") +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(xmax = estimate_high, xmin=estimate_low),width=0.1)+
  theme_classic() +
  scale_x_continuous(breaks = c(0,5000,10000,20000,30000))+
  coord_trans(x="sqrt")+
  labs(x = "habitat disruption - aquafeed (km2 eq)", y = "",fill = "")

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_aquafeed_fishing_stacked_16April26.png", 
       plot = mariculture_aquafeed_fishing_summary,
       width = 5.5, height = 1, units = "in", dpi = 300)

# ----------------- by seafood group: disruption per tonne --------------

## by habitat
ggplot(impact_forage_seafood, aes(x = impact_score_mid_pert, y = habitat, fill =group)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.9) +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(xmax = estimate_high_hab_pert, xmin=estimate_low_hab_pert),width=0.1)+
  #coord_trans(x="sqrt")+
  theme_minimal() +
  labs(x = "habitat disruption from aquafeed", y = "",fill = "") 



## stacked
impact_forage_pert_seafood_summary <-impact_forage_seafood %>%
  # upper and lower estimates by species group
  group_by(group) %>%
  summarize(impact_mid_seafood_pert=sum(impact_score_mid_pert,na.rm=T),
            impact_high_seafood_pert=sum(impact_score_high_pert,na.rm=T),
            impact_low_seafood_pert=sum(impact_score_low_pert,na.rm=T)) %>%
  
  mutate(error_high_seafood_pert=sum(impact_high_seafood_pert,na.rm=T),
         error_low_seafood_pert=sum(impact_low_seafood_pert,na.rm=T))

mariculture_pert_aquafeed_habitat_stacked <- ggplot(impact_forage_pert_seafood_summary , aes(y = 1, x = impact_mid_seafood_pert, fill = group)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,orientation = "y") +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(xmax = error_high_seafood_pert, xmin=error_low_seafood_pert),width=0.1)+
  theme_classic() +
  theme(axis.line.x = element_blank(),
        theme(text = element_text(family = "Arial"))) +
  #scale_x_continuous(breaks = c(0,500,2500,5000,10000,20000))+
  labs(x = "habitat disruption- aquafeed (km2 eq)", y = "",fill = "")

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_pert_aquafeed_fishing_stacked_16April26.png", 
       plot = mariculture_pert_aquafeed_habitat_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)

#### 5. By catch  + catch totals ####
levels_taxon=c("ray-finned fishes","crustaceans & arthropods", "bivalves",
               "cephalopods", "elasmobranch","molluscs","echinoderms", "other invertebrates",
               "other")

# ------ table with total catch and by catch per cell -------
bycatch_total <- catch_disag_df %>%
  left_join(spp_taxa, by=c("species_name"="species")) %>%
  
  group_by(class,new_lat,new_lon,f_gear_code) %>%
  summarize(catch_ind=sum(catch_ind,na.rm=T),discards_ind=sum(discards_ind,na.rm=T)) %>%
  
  # group classes to taxonomic groups of interest
  mutate(taxon=case_when(
    class=="actinopterygii" ~ "ray-finned fishes",
    class %in% c("ascidiacea","maxillopoda") ~ "other invertebrates",
    class %in% c("asteroidea","echinoidea") ~ "echinoderms",
    class=="bivalvia" ~ "bivalves",
    class=="cephalopoda" ~ "cephalopods",
    class %in% c("elasmobranchii","holocephali") ~ "elasmobranch",
    class %in% c("gastropoda","holothuroidea", "myxini",
                 "polyplacophora","scaphopoda") ~ "molluscs",
    class %in% c("malacostraca","merostomata") ~ "crustaceans & arthropods",
    TRUE ~ "other")) %>%
  group_by(taxon,new_lat,new_lon,f_gear_code) %>%
  summarize(catch_ind=sum(catch_ind,na.rm=T),discards_ind=sum(discards_ind,na.rm=T)) %>%
  group_by(new_lat,new_lon,f_gear_code) %>%
  mutate(tot_catch_cell=sum(catch_ind,na.rm=T)) %>%
  ungroup()

# ------ table with relative contribution of each seafood group to FF needs -------
prop_bycatch_seafood <- fishmeal %>%
  dplyr::select(group,tonnes_pelagics_fofm_mid_fcr_mid,tonnes_pelagics_fofm_upper_fcr_upper,tonnes_pelagics_fofm_lower_fcr_lower) %>%
  
  mutate(prop_forage_mid=tonnes_pelagics_fofm_mid_fcr_mid/sum(fishmeal$tonnes_pelagics_fofm_mid_fcr_mid),
         prop_forage_high=tonnes_pelagics_fofm_upper_fcr_upper/sum(fishmeal$tonnes_pelagics_fofm_mid_fcr_mid),
         prop_forage_low=tonnes_pelagics_fofm_lower_fcr_lower/sum(fishmeal$tonnes_pelagics_fofm_mid_fcr_mid))

# ------ table with proportion of bycatch associated with FF harvests -------
bycatch_forage <- forage_catch %>% # table with all forage catches
  dplyr::select(new_lat,new_lon,f_gear_code,forage_catch=catch_ind) %>%
  left_join(bycatch_total, by=c("new_lat","new_lon","f_gear_code")) %>%

  #calculate the proportion of FF among total catch,
   #the proportion of bycatch due to FF using the proportion of FF,
   #and the correcting factor to account for lower total catches than needs
  mutate(prop_forage=forage_catch/tot_catch_cell,
         bycatch_forage=discards_ind*prop_forage*corrector_mid) %>%
  
  group_by(taxon) %>%
  summarize(bycatch_forage=sum(bycatch_forage,na.rm=T)) %>%
    
  # get one line of catch value per seafood group
  cross_join(prop_bycatch_seafood %>% 
               dplyr::select(group,prop_forage_mid,prop_forage_high,prop_forage_low,
                             catch_forage_mid=tonnes_pelagics_fofm_mid_fcr_mid,
                             catch_forage_high=tonnes_pelagics_fofm_upper_fcr_upper,
                             catch_forage_low=tonnes_pelagics_fofm_lower_fcr_lower)) %>%
  
  # attribute bycatch contribution to each seafood group
  mutate(bycatch_forage_group=bycatch_forage*prop_forage_mid) %>%
  
  ## values for by-catch and values for direct catches
  pivot_longer(cols=c(bycatch_forage_group,catch_forage_mid),names_to = "catch_type",
               values_to="catch") %>%
  
  # all forage fish catches are ray-finned fishes
  mutate(taxon=case_when(catch_type=="catch_forage_mid"~"ray-finned fishes",
                         TRUE~taxon)) %>%
  # remove duplicates of forage fish catches due to the cross-join
  distinct(taxon,group,catch_type,catch_forage_high,catch_forage_low,catch) %>%
  
  ## attribute catch values among seafood group based on feed requirements
  mutate(
         # to make a figure with by-catch shown in grey
         group_grey=case_when(catch_type=="bycatch_forage_group"~"By-catch",
                              TRUE~group),
         catch_forage_high=case_when(catch_type=="bycatch_forage_group" ~ catch,
                             TRUE ~catch_forage_high),
         catch_forage_low=case_when(catch_type=="bycatch_forage_group" ~ catch,
                                     TRUE ~ catch_forage_low)) %>%
  
  ## group by taxon and seafood
  group_by(taxon,group_grey) %>%
  summarize(catch_mid=sum(catch),
            catch_high=sum(catch_forage_high),
            catch_low=sum(catch_forage_low)) %>%
  
  ## calculate high and low estimates
  group_by(taxon) %>%
  mutate(estimate_high=sum(catch_high,na.rm=T),
         estimate_low=sum(catch_low,na.rm=T)) %>%
  ungroup() %>%
  mutate(group_grey=factor(group_grey,levels=levels_mariculture))%>%
  mutate( taxon=factor(taxon, levels=rev(levels_taxon)))

  
sum(bycatch_forage %>% filter(group_grey!="By-catch") %>% pull(catch_mid)) / 10^6 #19.2 Mt OK


## -------------- catch by taxon -------------
mariculture_aquafeed_biomass_taxon <- ggplot(bycatch_forage, aes(x = catch_mid/10^6, y =taxon,fill=group_grey)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.9) +
  theme_minimal() +
  theme(panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)) +
  labs(x = "biomass removal (aquafeed, million tonnes)", y = "",fill = "")+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a",
                               "By-catch"="grey"))+
  geom_errorbar(aes(xmax = estimate_high/10^6, xmin=estimate_low/10^6),width=0.1)
  

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_aquafeed_biomass_taxon_16April26.png", 
       plot = mariculture_aquafeed_biomass_taxon,
       width = 5, height = 3, units = "in", dpi = 300)



## -------------- stacked barplot -------------
  
bycatch_forage_stacked <- bycatch_forage %>%
  group_by(group_grey) %>%
  summarize(catch_mid=sum(catch_mid),
            catch_high=sum(catch_high),
            catch_low=sum(catch_low)) %>%
  mutate(estimate_high=sum(catch_high),
         estimate_low=sum(catch_low))


mariculture_aquafeed_biomass_stacked <- ggplot(bycatch_forage_stacked, aes(x = catch_mid/10^6, y = 1,fill=group_grey)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.8,orientation="y") +
  theme_classic() +
  labs(x = "biomass removal (aquafeed, million tonnes)", y = "",fill = "")+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a",
                               "By-catch"="grey"))+
  theme(axis.line.x = element_blank())+
  geom_errorbar(aes(xmax = estimate_high/10^6, xmin=estimate_low/10^6),width=0.1)


ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_aquafeed_biomass_stacked_16April26.png", 
       plot = mariculture_aquafeed_biomass_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)


#### 6. By catch  + catch totals for one ton farmed ####
##----------- biomass removal per tonne, by seafood group -------------
## 18% by-catch
bycatch_prop <-  sum(bycatch_forage %>%
                       filter(group_grey=="By-catch") %>%
                       pull(catch_mid)) / sum(bycatch_forage %>% pull(catch_mid))

bycatch_forage_per_ton <- bycatch_forage %>%
  filter(group_grey!="By-catch") %>%
  group_by(group_grey) %>%
  summarize(catch_mid=sum(catch_mid),
            catch_high=sum(catch_high),
            catch_low=sum(catch_low)) %>%
  left_join(seafood_drop, by=c("group_grey"="mapping_cat")) %>%
  mutate(
         catch_per_t_mid=catch_mid/catch_drop,
         catch_per_t_high=catch_high/catch_drop,
         catch_per_t_low=catch_low/catch_drop,
         
         # attribute bycatch based on 18% rate
         bycatch_per_t_mid=catch_per_t_mid*bycatch_prop ,
         bycatch_per_t_high=catch_per_t_high*bycatch_prop ,
         bycatch_per_t_low=catch_per_t_low*bycatch_prop) %>%
  pivot_longer(
    cols = c(catch_per_t_mid, catch_per_t_high, catch_per_t_low,
      bycatch_per_t_mid, bycatch_per_t_high, bycatch_per_t_low),
    names_to = c("catch_type", ".value"),
    names_pattern = "(catch|bycatch)_per_t_(mid|high|low)") %>%

  mutate(catch_type=case_when(catch_type=="catch"~group_grey,
                              TRUE~"By-catch")) %>%
  group_by(group_grey) %>%
  mutate(estimate_high=sum(high),
         estimate_low=sum(low)) %>%
  mutate(catch_type=factor(catch_type,levels=levels_mariculture),
         group_grey=factor(group_grey,levels=levels_mariculture))


mariculture_aquafeed_biomass_per_t_seafood <- 
  ggplot(bycatch_forage_per_ton, aes(x = mid, y =group_grey,fill=catch_type)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.9) +
  theme_minimal() +
  theme(panel.background = element_rect(fill = "white", color = NA),
        plot.background  = element_rect(fill = "white", color = NA)) +
  labs(x = "biomass removal (tonnes per tonne of farmed seafood)", y = "",fill = "")+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a",
                               "By-catch"="grey"))+
  geom_errorbar(aes(xmax = estimate_high, xmin=estimate_low),width=0.1)


ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_aquafeed_biomass_per_t_seafood_16April26.png", 
       plot = mariculture_aquafeed_biomass_per_t_seafood,
       width = 5, height = 3, units = "in", dpi = 300)

##----------- biomass removal per tonne, by taxa -------------
## 18% by-catch
bycatch_prop <-  sum(bycatch_forage %>%
                       filter(group_grey=="By-catch") %>%
                       pull(catch)) / sum(bycatch_forage %>% pull(catch))

bycatch_forage_per_ton <- bycatch_forage %>%
  #filter(group_grey!="By-catch") %>%
  group_by(group_grey,taxon) %>%
  summarize(catch_mid=sum(catch),
            catch_high=sum(catch_forage_high),
            catch_low=sum(catch_forage_low)) %>%
  left_join(seafood_drop, by=c("group_grey"="mapping_cat")) %>%
  mutate(catch_drop=case_when(group_grey=="By-catch"~sum(seafood_drop$catch_drop,na.rm=T)/6,
                              TRUE~ catch_drop),
    catch_per_t_mid=catch_mid/catch_drop,
    catch_per_t_high=catch_high/catch_drop,
    catch_per_t_low=catch_low/catch_drop) %>%

  group_by(taxon) %>%
  mutate(estimate_high=sum(catch_per_t_high,na.rm=T),
         estimate_low=sum(catch_per_t_low),na.rm=T) %>%
  ungroup() %>%
  mutate(#catch_type=factor(catch_type,levels=levels_mariculture),
         group_grey=factor(group_grey,levels=levels_mariculture))


mariculture_aquafeed_biomass_per_t_taxa <- 
  ggplot(bycatch_forage_per_ton, aes(x = catch_per_t_mid, y =taxon, fill=group_grey)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.9) +
  theme_minimal() +
  theme(panel.background = element_rect(fill = "white", color = NA),
        plot.background  = element_rect(fill = "white", color = NA)) +
  labs(x = "biomass removal (tonnes per tonne of farmed seafood)", y = "",fill = "")+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a",
                               "By-catch"="grey"))+
  geom_errorbar(aes(xmax = estimate_high, xmin=estimate_low),width=0.1)


ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_aquafeed_biomass_per_t_seafood_16April26.png", 
       plot = mariculture_aquafeed_biomass_per_t_seafood,
       width = 5, height = 3, units = "in", dpi = 300)

## ---------------- stacked -------------------------
bycatch_forage_stacked_per_ton <- bycatch_forage_per_ton %>%
  group_by(catch_type) %>%

  summarize(catch_mid=sum(mid),
         catch_high=sum(high),
         catch_low=sum(low)) %>%
  
  # by catch is calculated as average tonnes of by catch per seafood farmed produced (across seafood groups)
  mutate(estimate_high=sum(catch_high,na.rm=T),
         estimate_low=sum(catch_low,na.rm=T)) 


mariculture_aquafeed_biomass_per_t_stacked <- 
  ggplot(bycatch_forage_stacked_per_ton, aes(x = catch_mid, y = 1,fill=catch_type)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.8,orientation="y") +
  theme_classic() +
  labs(x = "biomass removal (tonnes per tonne of farmed seafood)", y = "",fill = "")+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a",
                               "By-catch"="grey"))+
  theme(axis.line.x = element_blank())+
  geom_errorbar(aes(xmax = estimate_high, xmin=estimate_low),width=0.1)


ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_aquafeed_biomass_per_t_stacked_16April26.png", 
       plot = mariculture_aquafeed_biomass_per_t_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)



#### 7. Save in master file of pressures ####
# ------------ for aquafeed habitat disruption ----------------
## by seafood group
summary_pressures <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv")%>%
  distinct(pressure,seafood,production,mid,upper,lower)

summary_habitat_aquafeed <- summary_pressures %>%
  filter(pressure=="habitat") %>%
  mutate(production="farming", pressure="habitat_aquafeed") %>%
  
  left_join(seafood_forage, by=c("seafood"="group")) %>%
  mutate(mid=impact_score_mid,upper=impact_score_high,lower=impact_score_low) %>%
  dplyr::select(pressure,seafood,production,mid,upper,lower)
  

summary_pressures <- rbind(summary_pressures,summary_habitat_aquafeed)%>%
  distinct(pressure,seafood,production,mid,upper,lower)

#write_csv(summary_pressures,"/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv")

## by seafood group and habitats
summary_pressures_habitats <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures_habitats.csv") %>%
  rbind(impact_forage_seafood %>%
            mutate(pressure="habitat_aquafeed",production="farming") %>%
            dplyr::select(pressure,seafood=group,production,habitat,
                          mid=impact_score_mid,upper=impact_score_high,lower=impact_score_low)) 

#write_csv(summary_pressures_habitats,"/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures_habitats.csv")




# ------------ for biomass removal --------------
## by seafood group
summary_pressures <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv")

summary_biomass_aquafeed <- bycatch_forage_stacked %>%
  mutate(production="farming", pressure="biomass_aquafeed") %>%
  dplyr::select(pressure,seafood=group_grey,production,mid=catch_mid,upper=catch_high,lower=catch_low)

summary_pressures <- rbind(summary_pressures,summary_biomass_aquafeed)%>%
  distinct(pressure,seafood,production,mid,upper,lower)

#write_csv(summary_pressures,"/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv")

## by seafood group and taxa

summary_pressures_taxa <- bycatch_forage %>%
  mutate(production="farming", pressure="biomass_aquafeed") %>%
  dplyr::select(pressure,seafood=group_grey,production,taxon,mid=catch_mid,
                upper=catch_high,lower=catch_low)

#write_csv(summary_pressures_taxa,"/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures_taxa.csv")



