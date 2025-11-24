library(data.table)
library(sf)          # classes and functions for vector data
library(terra)      # classes and functions for raster data
library(tidyverse)
#library(maptools)
#library(stars)  #display raster using tm_shape
library(dplyr) 
library(viridis)
library(janitor)

#### Datasets ####
GFW <- list.files("/home/jacquemont/transversal-data/fishing/GFW/fleet-monthly-csvs-10-v3-2024",
                  pattern = 'fleet-monthly', full.names = TRUE) %>%    
  map(read_csv, show_col_types = FALSE) %>% 
  bind_rows(.id = "species_name")%>% 
  filter(fishing_hours>0) %>%
  janitor::clean_names()

country_watson <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_country.csv") %>%
  janitor::clean_names()

cells_watson <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv") %>%
  janitor::clean_names()

watson_catch_df <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Catch2015_2019.csv") %>%
  janitor::clean_names()
head(watson_catch_df )

gage_mapping <- read_csv("/home/jacquemont/transversal-data/fishing/Gage/Fishing-Gage-2017.csv") %>%
  janitor::clean_names()
# unique(gage_mapping$year) # only 2017 data

EEZ <- st_read("/home/jacquemont/transversal-data/EEZ/eez_v12.shp")

FAO <- st_read("/home/jacquemont/transversal-data/FAO_Fishing_Areas/FAO_Major_Fishing_Areas.shp")

bathymetry <- rast("/home/jacquemont/transversal-data/raw_bathy.tif")

#### 1. Matching countries ####
## GFW data
country_GFW <- GFW %>%
  distinct(flag) %>%
  mutate(flag_cleaned= sub("^UNKNOWN-", "", flag)) %>%
  distinct(flag_cleaned)

length(unique(country_GFW$flag_cleaned)) # 218 countries

## Gage data
gage_mapping %>%
  distinct(flag_country_iso3c) # 144 countries

tot_gage_hours <- sum(gage_mapping$eff_active_fishing_hours)

gage_prop_countries <- gage_mapping %>%
  group_by(flag_country_iso3c,flag_country_name) %>% 
  summarize(fishing_hours_gage=sum(eff_active_fishing_hours),
            fishing_prop_gage= sum(eff_active_fishing_hours)/tot_gage_hours*100)

## joining with Watson data
country_key <- country_watson %>%
  # this next file was created by matching GFW WITS country codes with country names
  left_join(read_csv("4.raw-datasets/fishing/Watson/key_country_watson_to_GFW.csv") %>%
              janitor::clean_names(), by=c("fao_name"="watson_name")) %>%
  left_join(country_GFW,by=c("gfw_country_code"="flag_cleaned"))

length(unique(country_watson$fao_name)) # 194 countries

## comparing catch per country
tot_watson_ind_catch <- sum(watson_catch_df$reported_ind)

watson_prop_countries <- watson_catch_df %>%
  left_join(country_key,by=c("c_number"="cnumber")) %>%
  group_by(fao_name,gfw_country_code) %>%
  summarize(reported_ind=sum(reported_ind),
            iuuind=sum(iuuind),
            discards_ind=sum(discards_ind),
            reported_nind=sum(reported_nind),
            iuunind=sum(iuunind),
            discards_nind=sum( discards_nind)) %>%
  mutate(prop_ind=reported_ind/tot_watson_ind_catch*100)%>%
  arrange(desc(reported_ind))

sum(watson_prop_countries$prop_ind) # 100 OK
cumsum(watson_prop_countries$prop_ind[1:30]) # 85% total catch
top30watson <- watson_prop_countries[1:30,]


tot_GFW_hours <- sum(GFW$fishing_hours)

GFW_prop_countries <- GFW %>%
  group_by(flag) %>%
  summarize(fishing_hours=sum(fishing_hours)) %>%
  mutate(flag_cleaned= sub("^UNKNOWN-", "", flag)) %>%
  group_by(flag_cleaned) %>%
  summarize(fishing_hours=sum(fishing_hours)) %>%
  left_join(read_csv("4.raw-datasets/fishing/Watson/key_country_GFW_to_watson.csv") %>%
              janitor::clean_names(), by=c("flag_cleaned"="country_code")) %>%
  group_by(fao_name) %>%
  summarize(fishing_hours=sum(fishing_hours)) %>%
  mutate(prop_hours=fishing_hours/tot_GFW_hours*100) %>%
  arrange(desc(prop_hours))

sum(GFW_prop_countries$prop_hours) # 100 OK
cumsum(GFW_prop_countries$prop_hours[1:20]) # 88% total catch

## what is lost (industrial catch)
lost_watson_catch <- watson_prop_countries %>%
  left_join(GFW_prop_countries, by="fao_name") %>%
  filter(is.na(fishing_hours)) 

sum(lost_watson_catch$reported_ind/tot_watson_ind_catch)*100 # drops only 0.1 % of catches 

## visualization
graph_countries <- watson_prop_countries %>%
  left_join(GFW_prop_countries, by="fao_name") %>%
  select(fao_name,prop_ind,prop_hours,gfw_country_code) %>%
  left_join(gage_prop_countries, by=c("gfw_country_code"="flag_country_iso3c")) %>%
  pivot_longer(cols=c("prop_ind","prop_hours","fishing_prop_gage"),names_to="dataset",
               values_to="proportion") %>%
  mutate(proportion=case_when(dataset=="prop_ind" ~ -proportion,
                              TRUE ~ proportion),
         fao_name=factor(fao_name, levels=rev(watson_prop_countries$fao_name))) %>%
  filter(fao_name %in% top30watson$fao_name)

## Watson vs. GFW
ggplot(graph_countries,aes(x=fao_name,y=proportion))+
  geom_col(width=0.8)+
  coord_flip()+
  theme_classic()+
  geom_hline(yintercept=0,color="white",linewidth=1)+
  geom_text(aes(label=round(abs(proportion)),hjust = ifelse(proportion >0 ,-0.6, 1.1)),
            vjust=0.5, #position above bar
            #hjust = ifelse(proportion>0,1, -1),
            color="black",
            size=4)

## Watson vs. Gage
ggplot(graph_countries %>% filter (dataset!="prop_hours"),aes(x=fao_name,y=proportion))+
  geom_col(width=0.8)+
  coord_flip()+
  theme_classic()+
  geom_hline(yintercept=0,color="white",linewidth=1)+
  geom_text(aes(label=round(abs(proportion)),hjust = ifelse(proportion >0 ,-0.6, 1.1)),
            vjust=0.5, #position above bar
            #hjust = ifelse(proportion>0,1, -1),
            color="black",
            size=4)

#### 2. Matching gear types ####
## GFW gear
gear_GFW <- GFW %>%
  group_by(geartype) %>%
  summarize(fishing_hours=sum(fishing_hours)) %>%
  mutate(prop_fishing=fishing_hours/tot_GFW_hours*100) %>%
  arrange(desc(prop_fishing))

length(unique(gear_GFW$geartype)) # 16 gear types

## Gage gear
gear_gage <- gage_mapping %>%
  group_by(gear) %>%
  summarize(eff_active_fishing_hours=sum(eff_active_fishing_hours)) %>%
  mutate(prop_fishing=eff_active_fishing_hours/tot_gage_hours*100) %>%
  arrange(desc(prop_fishing))

length(unique(gear_gage$gear)) # 10 gear types

# first combine gear types by finer level of grouping (gear code)
gear_watson <- watson_catch_df %>%
  group_by(gear,f_gear_code) %>%
  summarize(reported_ind=sum(reported_ind)) %>% 
  mutate(prop_reported=reported_ind/tot_watson_ind_catch*100) %>%
  filter(prop_reported>0.1) %>% #remove gear types that are almost absent 
  left_join(read_csv("4.raw-datasets/fishing/Watson_to_GFW_gears.csv") %>%
              janitor::clean_names(),
            by=c("gear"="gear_code_watson")) %>%
  select(gear,f_gear_code,gear_watson,gear_gfw,prop_reported)

# when not available, combine by more coarse level of grouping (fgear code)
unmatched <- gear_watson %>% 
  filter(is.na(gear_watson)) %>%
  select(gear,f_gear_code,prop_reported) %>%
  left_join(read_csv("4.raw-datasets/fishing/Watson_to_GFW_gears.csv") %>%
              janitor::clean_names() %>%
              filter(is.na(gear_code_watson)), by =c("f_gear_code"="fgear_code_watson")) %>%
  select(gear,f_gear_code,gear_watson,gear_gfw,prop_reported)

# combine datasets
gear_combined <- bind_rows(gear_watson %>% 
                             filter(!is.na(gear_watson)),unmatched) %>%
  left_join(gear_GFW, by=c("gear_gfw"="geartype")) %>%
  select(f_gear_code,gear,gear_watson,gear_gfw,prop_reported,prop_fishing)

## data visualization
gear_sankey <- gear_combined %>%
  group_by(gear_watson,gear_gfw) %>%
  summarize(prop_reported=sum(prop_reported),prop_fishing=sum(prop_fishing))

nodes <- data.frame(name=c(as.character(gear_sankey$gear_watson),
                           as.character(gear_sankey$gear_gfw)) %>% unique())

gear_sankey$IDsource <- match(gear_sankey$gear_watson, nodes$name)-1 
gear_sankey$IDtarget <- match(gear_sankey$gear_gfw, nodes$name)-1
  

sankeyNetwork(Links = gear_sankey, Nodes = nodes,
                   Source = "IDsource", Target = "IDtarget",
                   Value = "prop_reported", NodeID = "name", 
                   sinksRight=FALSE,fontSize=15)

## bar plot of relative contribution to the total fishing
graph_gear <- gear_sankey %>%
  mutate(prop_fishing=case_when(is.na(prop_fishing)~0,
                                TRUE~prop_fishing)) %>%
  group_by(gear_gfw,prop_fishing) %>%
  summarize(prop_reported=sum(prop_reported)) %>%
  pivot_longer(cols=c("prop_reported","prop_fishing"),names_to="dataset",
               values_to="proportion") %>%
  mutate(proportion=case_when(dataset=="prop_reported" ~ -proportion,
                              TRUE ~ proportion),
         gear_gfw=factor(gear_gfw,levels=rev(gear_GFW$geartype)))

ggplot(graph_gear,aes(x=gear_gfw,y=proportion))+
  geom_col(width=0.8)+
  coord_flip()+
  theme_classic()+
  geom_hline(yintercept=0,color="white",linewidth=1)+
  geom_text(aes(label=round(abs(proportion)),hjust = ifelse(proportion >=0 ,-0.6, 1.1)),
            vjust=0.5, #position above bar
            #hjust = ifelse(proportion>0,1, -1),
            color="black",
            size=4)
  
#### 3. Spatial extent ####
## Total spatial extent 
  ## ---------- GFW - 0.5 degree resolution --------------
nb_cells_gfw_0.5 <- GFW %>%
  group_by(cell_ll_lat,cell_ll_lon) %>%
  summarize(fishing_hours=sum(fishing_hours)) %>%
  # rounding * 2 / 2 to get rounded values to the nearest 0.5 
    # to match the resolution of watson data
  mutate(cell_ll_lat=round(cell_ll_lat*2,0)/2,
         cell_ll_lon=round(cell_ll_lon*2,0)/2) %>%
  filter(fishing_hours!=0) %>%
  group_by(cell_ll_lat,cell_ll_lon) %>%
  summarize(fishing_hours=sum(fishing_hours),
            sqrt_fishing_hours=sqrt(sqrt(sum(fishing_hours)))) 

nrow(nb_cells_gfw_0.5) # 74,782 cells

 ## ----------- GFW - 1 degree resolution ----------------
nb_cells_gfw_1 <- GFW %>%
  group_by(cell_ll_lat,cell_ll_lon) %>%
  summarize(fishing_hours=sum(fishing_hours)) %>%
  # rounding * 2 / 2 to get rounded values to the nearest 0.5 
  # to match the resolution of watson data
  mutate(cell_ll_lat=round(cell_ll_lat,0),
         cell_ll_lon=round(cell_ll_lon,0)) %>%
  filter(fishing_hours!=0) %>%
  group_by(cell_ll_lat,cell_ll_lon) %>%
  summarize(fishing_hours=sum(fishing_hours),
            sqrt_fishing_hours=sqrt(sqrt(sum(fishing_hours)))) 

nrow(nb_cells_gfw_1) # 22,621 cells


## ---------- watson - 0.5 degree resolution --------------
nb_cells_w_0.5 <- watson_catch_df %>% 
  group_by(cell) %>%
  left_join(cells_watson) %>% 
  group_by(lon_centre, lat_centre) %>%
  summarize(reported_ind=sum(reported_ind),
            sqrt_reported_ind=sqrt(sqrt(sum(reported_ind)))) %>%
  filter(reported_ind>0)

nrow(nb_cells_w_0.5) # 131,980 cells: 2 times more. 

# sum(nb_cells_w_0.5$reported_ind) #229,601,808 - ref value to check reallocation data

ggplot(nb_cells_w_0.5, aes(x = sqrt_reported_ind)) +
  geom_histogram(position = "identity", alpha = 0.8, bins = 100) +
  theme_minimal() +
  labs(x = "Value", y = "Count")+
  coord_flip()

## ---------- watson - 1 degree resolution --------------
nb_cells_w_1 <- nb_cells_w_0.5 %>% 
  mutate(lat_centre=round(lat_centre,0),
         lon_centre=round(lon_centre,0)) %>%
  group_by(lon_centre, lat_centre) %>%
  summarize(reported_ind=sum(reported_ind),
            sqrt_reported_ind=sqrt(sqrt(sum(reported_ind)))) %>%
  filter(reported_ind>0)

nrow(nb_cells_w_1) # 34,979 cells: 2 times more. 

## ---------- gage - 1 degree resolution  --------------
nb_cells_gage <- gage_mapping %>% 
  group_by(lon,lat) %>%
  summarize(fishing_hours=sum(eff_active_fishing_hours),
            sqrt_fishing_hours=sqrt(sqrt(sum(eff_active_fishing_hours)))) %>%
  filter(fishing_hours>0)

nrow(nb_cells_gage) # 24,784 cells

##----------- rasterize ----------
ext <- ext(min(c(nb_cells_w_0.5$lon_centre,nb_cells_gfw_0.5$cell_ll_lon),na.rm = T),
           max(c(nb_cells_w_0.5$lon_centre,nb_cells_gfw_0.5$cell_ll_lon),na.rm = T),
           min(c(nb_cells_w_0.5$lat_centre,nb_cells_gfw_0.5$cell_ll_lat),na.rm = T),
           max(c(nb_cells_w_0.5$lat_centre,nb_cells_gfw_0.5$cell_ll_lat),na.rm = T))
           
r_template_0.5 <- rast(ext, resolution=0.5, crs="EPSG:4326")
r_template_1 <- rast(round(ext,0), resolution=1, crs="EPSG:4326")
vir_colors <- rev(viridis(100))
my_colors <- c("white", vir_colors)

cells_w_vect_0.5 <- vect(nb_cells_w_0.5, geom=c("lon_centre","lat_centre"),crs="EPSG:4326")
cells_w_rast_0.5 <-  rasterize(cells_w_vect_0.5, r_template_0.5, field= "sqrt_reported_ind")
plot(cells_w_rast_0.5, col=my_colors)

cells_w_vect_1 <- vect(nb_cells_w_1, geom=c("lon_centre","lat_centre"),crs="EPSG:4326")
cells_w_rast_1 <-  rasterize(cells_w_vect_1, r_template_1, field= "sqrt_reported_ind")
plot(cells_w_rast_1, col=my_colors)

cells_gfw_vect_0.5 <- vect(nb_cells_gfw_0.5, geom=c("cell_ll_lon","cell_ll_lat"),crs="EPSG:4326")
cells_gfw_rast_0.5 <-  rasterize(cells_gfw_vect_0.5, r_template_0.5, field= "sqrt_fishing_hours")
plot(cells_gfw_rast_0.5, col=my_colors)

cells_gfw_vect_1 <- vect(nb_cells_gfw_1, geom=c("cell_ll_lon","cell_ll_lat"),crs="EPSG:4326")
cells_gfw_rast_1 <-  rasterize(cells_gfw_vect_1, r_template_1, field= "sqrt_fishing_hours")
plot(cells_gfw_rast_1, col=my_colors)

cells_gage_vect <- vect(nb_cells_gage, geom=c("lon","lat"),crs="EPSG:4326")
cells_gage_rast <-  rasterize(cells_gage_vect, r_template_1, field= "sqrt_fishing_hours")
plot(cells_gage_rast, col=my_colors)

####  Spatial extent by country ####
spatial_country_gfw <- GFW %>%
  group_by(cell_ll_lat,cell_ll_lon,flag) %>%
  summarize(fishing_hours=sum(fishing_hours)) %>%
  mutate(cell_ll_lat=round(cell_ll_lat,0),
         cell_ll_lon=round(cell_ll_lon,0),
         flag_cleaned= sub("^UNKNOWN-", "", flag)) %>%
  filter(fishing_hours!=0) %>%
  group_by(flag_cleaned) %>%
  summarize(fishing_hours=sum(fishing_hours), nb_cell=n())

sum(spatial_country_gfw$fishing_hours[spatial_country_gfw$flag=="ROM"])


spatial_country_w <- watson_catch_df %>%
  group_by(c_number,cell) %>%
  summarize(reported_ind=sum(reported_ind),nb_cell=n()) %>%
  left_join(country_key, by=c("c_number"="cnumber"))


#### 4. Combining Gage and GFW datasets ####
# Goal here is to obtain a map that contains the fishing locations reported in
# both the GFW and the Gage datasets, because GFW under-reports near-shore
# activities and Gage under-reports high seas activities

combined_dataset <- GFW %>%
  dplyr::select(cell_ll_lon, cell_ll_lat,flag,geartype,fishing_hours) %>%
  mutate(dataset="GFW", cell_ll_lon=round(cell_ll_lon,0), 
         cell_ll_lat=round(cell_ll_lat,0)) %>%
  group_by(cell_ll_lon, cell_ll_lat,flag,geartype,dataset) %>%
  summarize(fishing_hours=sum(fishing_hours)) %>%
  bind_rows(gage_mapping %>%
              dplyr::select(lon,lat,flag_country_iso3c,gear,eff_active_fishing_hours)%>%
              rename(cell_ll_lon=lon,cell_ll_lat=lat,flag=flag_country_iso3c,
                     geartype=gear,fishing_hours=eff_active_fishing_hours) %>%
              mutate(dataset="Gage",fishing_hours=fishing_hours/10000)) 

combined_map <- combined_dataset %>%
  group_by(cell_ll_lon, cell_ll_lat) %>%
  summarize(fishing_hours=sum(fishing_hours),
            sqrt_fishing_hours=sqrt(sqrt(sum(fishing_hours))))

combined_map_vect <- vect(combined_map, geom=c("cell_ll_lon","cell_ll_lat"),crs="EPSG:4326")
combined_map_rast <-  rasterize(combined_map_vect, r_template_1, field= "sqrt_fishing_hours")
plot(combined_map_rast, col=my_colors)



#### 5. Assign Watson fishing locations to combined map locations ####
## 5.1. Identifying cells that need to be reassigned 
cells_watson <- nb_cells_w_1 %>%
  mutate(lon_centre=round(lon_centre,0),
         lat_centre=round(lat_centre,0)) %>%
  distinct(lat_centre,lon_centre,.keep_all = TRUE) 
# nrow(cells_watson) # 34,979

## cells overlapping with recombined map dont need to be reassigned 
cells_watson_present <- cells_watson %>%
  inner_join(combined_map,by=c("lat_centre"="cell_ll_lat", 
                               "lon_centre"="cell_ll_lon"))
# nrow(cells_watson_present) # 26,643: 1/3 less
#cells_watson_present %>%
 #count(lat_centre, lon_centre) %>%
 #filter(n > 1)

cells_watson_absent <- cells_watson %>%
  left_join(combined_map,by=c("lat_centre"="cell_ll_lat", 
                               "lon_centre"="cell_ll_lon")) %>%
  filter(is.na(fishing_hours)) %>%
  dplyr::select(lat_centre,lon_centre)

## 5.2. Assign EEZ and FAO fishing regions to cells 
gage_map_vect <- vect(gage_mapping, geom=c("lon","lat"),crs="EPSG:4326")
gage_map_rast <-  rasterize(gage_map_vect, r_template_1, field= "eez_sovereign_name")
plot(gage_map_rast, col=my_colors)

## EEZ 
EEZ <- st_read("/home/jacquemont/transversal-data/EEZ/eez_v12.shp")
# st_crs(EEZ) # WGS 84, EPSG 4326
template_rast <-  rast(EEZ, resolution = 0.5) 
EEZ_rast <- rasterize(EEZ,template_rast, field="ISO_SOV1")
plot(EEZ_rast)

## FAO
FAO_vect <- st_read("/home/jacquemont/transversal-data/FAO_Fishing_Areas/FAO_Major_Fishing_Areas.shp")
FAO_vect <- st_transform(FAO_vect, 4326) # reproject to WGS84 lon/lat
#st_crs(FAO_vect) # WGS 84, EPSG 4326
FAO_rast <- rasterize(FAO_vect,template_rast, field="F_CODE")

plot(FAO_rast)
ext(FAO_rast)

## bathymetry
bathymetry <- rast("/home/jacquemont/transversal-data/raw_bathy.tif")


#### 5.3. Assigning values - WRITTEN #### 
## 5.3.1. Assign each Watson pixel to a FAO region x EEZ based on its location
## 5.3.2. Within each FAO region x EEZ x gear type x depth zone:
  # idea 1: calculate the relative weight of each pixel based on the nb hours of effort reported
  # and prioritize how catch is redistributed spatially based on location and weight of cells
    # pb with this is that there is not a perfect correspondence between fishing effort 
    # in hours and catch in tons...
  # idea 2: only prioritize based on closest existing fishing activity within that zone

## add information to recombined map (Gage / GFW)
combined_map_vect <- vect(combined_map, geom=c("cell_ll_lon","cell_ll_lat"),
                              crs="EPSG:4326")

bathy_table <- terra::extract(bathymetry, combined_map_vect,
                                         weights = F, exact = F, xy=T)

eez_table <- terra::extract(EEZ_rast, combined_map_vect,
                            weights = F, exact = F, xy=T)

fao_table <- terra::extract(FAO_rast, combined_map_vect,
                            weights = F, exact = F, xy=T)

combined_map_info <- combined_map %>%
  cbind(bathy_table %>% dplyr::select(bathymetry_classified3R),
        eez_table %>% dplyr::select(ISO_SOV1),
        fao_table %>% dplyr::select(F_CODE))

## add information to Watson dataset 
watson_missing_vect <- vect(cells_watson_absent, geom=c("lon_centre","lat_centre"),
                              crs="EPSG:4326")

bathy_table_w <- terra::extract(bathymetry, watson_missing_vect,
                              weights = F, exact = F, xy=T)

eez_table_w <- terra::extract(EEZ_rast, watson_missing_vect,
                            weights = F, exact = F, xy=T)

fao_table_w <- terra::extract(FAO_rast, watson_missing_vect,
                            weights = F, exact = F, xy=T)

cells_watson_absent <- cells_watson_absent %>%
  cbind(bathy_table_w %>% dplyr::select(bathymetry_classified3R),
        eez_table_w %>% dplyr::select(ISO_SOV1),
        fao_table_w %>% dplyr::select(F_CODE)) %>%
  mutate(new_lat=NA, new_lon=NA)

#### 5.4. Assigning most relevant pixel - WRITTEN  ####
for (k in 1:nrow(cells_watson_absent)) {
  # obtain the depth, eez, fao region, lat and lon of pixel with missing value
  depth <- cells_watson_absent$bathymetry_classified3R[k]
  latk <- cells_watson_absent$lat_centre[k]
  lonk <- cells_watson_absent$lon_centre[k]
  eez <- cells_watson_absent$ISO_SOV1[k]
  fao <- cells_watson_absent$F_CODE[k]
  print(eez)
  print(fao)

  # calculate distance to existing locations
  distance_activities <- combined_map_info %>%
    mutate(distance=sqrt((cell_ll_lat-latk)**2+(cell_ll_lon-lonk)**2)) 
  
  # filter cells by criteria
    # depth
  if (!is.na(depth)){ distance_activities <- distance_activities %>%
    filter(bathymetry_classified3R==depth) 
  print(depth)}
    
    # eez
  if (!is.na(eez) & eez %in% distance_activities$ISO_SOV1)
    { distance_activities <- distance_activities %>%
    filter(ISO_SOV1==eez)}
    
    # fao regions
  if (!is.na(fao) & fao %in% distance_activities$F_CODE)
    { distance_activities <- distance_activities %>%
    filter(fao==F_CODE) }
  
  #print(distance_activities)
  closest_activity <- which(distance_activities$distance==min(distance_activities$distance))[1]
  print(closest_activity)
  cells_watson_absent$new_lat[k] <- distance_activities$cell_ll_lat[closest_activity]
  cells_watson_absent$new_lon[k] <- distance_activities$cell_ll_lon[closest_activity]
  print(paste("previous lat was:",cells_watson_absent$lat_centre[k], 
              "new lat is:",cells_watson_absent$new_lat[k]))
  print(paste("previous lon was:",cells_watson_absent$lon_centre[k], 
              "new lon is:",cells_watson_absent$new_lon[k]))
  }
  

#write.csv(cells_watson_absent,"/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/written_cells_w_absent_Nov5.csv")

#### 5.5 Exploring new spatial extent ####
cells_watson_absent <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/written_cells_w_absent_Nov5.csv") %>%
  filter(lat_centre %in% cells_watson_present$lat_centre & lon_centre %in% cells_watson_present$lon_centre)

cells_w_reallocated <- cells_watson_present %>%
  dplyr::select(lat_centre,lon_centre) %>%
  mutate(new_lat=lat_centre, new_lon=lon_centre) %>%
  rbind(cells_watson_absent %>% dplyr::select(lat_centre,lon_centre,new_lat,new_lon)) 

# check for coordinate duplicates - None, OK
#cells_w_reallocated %>%
 #count(lat_centre, lon_centre) %>%
 #filter(n > 1)

fishing_w_reallocated <- watson_catch_df %>%
  left_join(read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv") %>%
              janitor::clean_names(),by="cell") %>%
  mutate(lat_centre=round(lat_centre),lon_centre=round(lon_centre)) %>%
  left_join(cells_w_reallocated,by=c("lat_centre","lon_centre"))

#write_csv(fishing_w_reallocated, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/fishing_w_reallocated_Gage_GFW_1_Nov5_25.csv")

w_reallocated_extent <- fishing_w_reallocated %>%
  group_by(new_lat,new_lon) %>%
  summarize(reported_ind=sum(reported_ind)) %>%
  filter(reported_ind>0.1) %>%
  mutate(sqrt_reported_ind=sqrt(sqrt(reported_ind)))

#sum(w_reallocated_extent$reported_ind) 229,601,797

ggplot(w_reallocated_extent, aes(x = sqrt_reported_ind)) +
  geom_histogram(position = "identity", alpha = 0.8, bins = 100) +
  theme_minimal() +
  labs(x = "Value", y = "Count")+
  coord_flip()

# nb cells
nrow(w_reallocated_extent) # 26,254 cells

## rasterize 
ext <- ext(min(w_reallocated_extent$new_lon,na.rm = T),
           max(w_reallocated_extent$new_lon,na.rm = T),
           min(w_reallocated_extent$new_lat,na.rm = T),
           max(w_reallocated_extent$new_lat,na.rm = T))

r_template_1 <- rast(round(ext,0), resolution=1, crs="EPSG:4326")
vir_colors <- rev(viridis(100))
my_colors <- c("white", vir_colors)

reallocated_w_vect <- vect(w_reallocated_extent,
                           geom=c("new_lon","new_lat"),
                           crs="EPSG:4326")
reallocated_w_rast <-  rasterize(reallocated_w_vect, r_template_1,
                           field= "sqrt_reported_ind")
plot(reallocated_w_rast, col=my_colors)

#### 6 - Reallocation using only GFW, resolution 0.5 ####
## 5.1. Identifying cells that need to be reassigned 
cells_watson_0.5 <- nb_cells_w_0.5 %>%
  distinct(lat_centre,lon_centre,.keep_all = TRUE) %>%
  mutate(cell_ll_lat=lat_centre+0.25, 
         cell_ll_lon=lon_centre+0.25)
# nrow(cells_watson_0.5) # 131,980

## cells overlapping with recombined map dont need to be reassigned 
cells_watson_present_0.5 <- cells_watson_0.5 %>%
  dplyr::select(cell_ll_lat,cell_ll_lon) %>%
  inner_join(nb_cells_gfw_0.5,by=c("cell_ll_lat", "cell_ll_lon"))
# nrow(cells_watson_present_0.5) # 73,062

cells_watson_absent_0.5 <- cells_watson_0.5 %>%
  left_join(nb_cells_gfw_0.5,by=c("cell_ll_lat","cell_ll_lon")) %>%
  filter(is.na(fishing_hours)) 
# nrow(cells_watson_absent_0.5) # 58,918

## 5.2. Assign EEZ and FAO fishing regions to cells 
## EEZ 
# st_crs(EEZ) # WGS 84, EPSG 4326
template_rast <-  rast(EEZ, resolution = 0.5) 
EEZ_rast <- rasterize(EEZ,template_rast, field="ISO_SOV1")
plot(EEZ_rast)

## FAO
FAO_vect <- st_transform(FAO, 4326) # reproject to WGS84 lon/lat
#st_crs(FAO_vect) # WGS 84, EPSG 4326
FAO_rast <- rasterize(FAO_vect,template_rast, field="F_CODE")

plot(FAO_rast)

## 5.3. Assigning values

## add information to recombined map (Gage / GFW)
nb_cells_gfw_0.5_vect <- vect(nb_cells_gfw_0.5, geom=c("cell_ll_lon","cell_ll_lat"),
                          crs="EPSG:4326")

bathy_table <- terra::extract(bathymetry, nb_cells_gfw_0.5_vect,
                              weights = F, exact = F, xy=T)

eez_table <- terra::extract(EEZ_rast, nb_cells_gfw_0.5_vect,
                            weights = F, exact = F, xy=T)

fao_table <- terra::extract(FAO_rast, nb_cells_gfw_0.5_vect,
                            weights = F, exact = F, xy=T)

nb_cells_gfw_0.5_info <- nb_cells_gfw_0.5 %>%
  cbind(bathy_table %>% dplyr::select(bathymetry_classified3R),
        eez_table %>% dplyr::select(ISO_SOV1),
        fao_table %>% dplyr::select(F_CODE))

## add information to Watson dataset 
watson_missing_vect_0.5 <- vect(cells_watson_absent_0.5, geom=c("lon_centre","lat_centre"),
                            crs="EPSG:4326")

bathy_table_w_0.5 <- terra::extract(bathymetry, watson_missing_vect_0.5,
                                weights = F, exact = F, xy=T)

eez_table_w_0.5 <- terra::extract(EEZ_rast, watson_missing_vect_0.5,
                              weights = F, exact = F, xy=T)

fao_table_w_0.5 <- terra::extract(FAO_rast, watson_missing_vect_0.5,
                              weights = F, exact = F, xy=T)

cells_watson_absent_0.5 <- cells_watson_absent_0.5 %>%
  cbind(bathy_table_w_0.5 %>% dplyr::select(bathymetry_classified3R),
        eez_table_w_0.5 %>% dplyr::select(ISO_SOV1),
        fao_table_w_0.5 %>% dplyr::select(F_CODE)) %>%
  mutate(new_lat=NA, new_lon=NA)

## 5.4. Assigning most relevant pixel 
for (k in 1:nrow(cells_watson_absent_0.5)) {
  # obtain the depth, eez, fao region, lat and lon of pixel with missing value
  depth <- cells_watson_absent_0.5$bathymetry_classified3R[k]
  latk <- cells_watson_absent_0.5$lat_centre[k]
  lonk <- cells_watson_absent_0.5$lon_centre[k]
  eez <- cells_watson_absent_0.5$ISO_SOV1[k]
  fao <- cells_watson_absent_0.5$F_CODE[k]
  print(eez)
  print(fao)
  
  # calculate distance to existing locations
  distance_activities <- nb_cells_gfw_0.5_info %>%
    mutate(distance=sqrt((cell_ll_lat-latk)**2+(cell_ll_lon-lonk)**2)) 
  
  # filter cells by criteria
  # depth
  if (!is.na(depth)){ distance_activities <- distance_activities %>%
    filter(bathymetry_classified3R==depth) 
  print(depth)}
  
  # eez
  if (!is.na(eez) & eez %in% distance_activities$ISO_SOV1)
  { distance_activities <- distance_activities %>%
    filter(ISO_SOV1==eez)}
  
  # fao regions
  if (!is.na(fao) & fao %in% distance_activities$F_CODE)
  { distance_activities <- distance_activities %>%
    filter(fao==F_CODE) }
  
  #print(distance_activities)
  closest_activity <- which(distance_activities$distance==min(distance_activities$distance))[1]
  print(closest_activity)
  cells_watson_absent_0.5$new_lat[k] <- distance_activities$cell_ll_lat[closest_activity]
  cells_watson_absent_0.5$new_lon[k] <- distance_activities$cell_ll_lon[closest_activity]
  print(paste("previous lat was:",cells_watson_absent_0.5$cell_ll_lat[k], 
              "new lat is:",cells_watson_absent_0.5$new_lat[k]))
  print(paste("previous lon was:",cells_watson_absent_0.5$cell_ll_lon[k], 
              "new lon is:",cells_watson_absent_0.5$new_lon[k]))
}


#write.csv(cells_watson_absent_0.5,"/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/written_cells_w_absent_0.5_Nov6_25.csv")

## 5.5 Exploring new spatial extent
cells_watson_absent_0.5 <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/written_cells_w_absent_0.5_Nov6_25.csv") %>%
  filter(cell_ll_lat %in% cells_watson_present_0.5$cell_ll_lat & cell_ll_lon %in% cells_watson_present_0.5$cell_ll_lon)

cells_w_reallocated_0.5 <- cells_watson_present_0.5 %>%
  dplyr::select(cell_ll_lat,cell_ll_lon) %>%
  mutate(new_lat=cell_ll_lat, new_lon=cell_ll_lon) %>%
  rbind(cells_watson_absent_0.5 %>% dplyr::select(cell_ll_lat,cell_ll_lon,new_lat,new_lon))%>%
  dplyr::select(-lon_centre)

# check for coordinate duplicates - None, OK
#cells_w_reallocated_0.5 %>%
#count(cell_ll_lat, cell_ll_lon) %>%
#filter(n > 1)

fishing_w_reallocated_0.5 <- watson_catch_df %>%
  filter(reported_ind>0) %>%
  left_join(read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv") %>%
              janitor::clean_names(),by="cell") %>%
  mutate(cell_ll_lat=lat_centre+0.25,cell_ll_lon=lon_centre+0.25) %>%
  left_join(cells_w_reallocated_0.5,by=c("cell_ll_lat","cell_ll_lon"))

# which(is.na(fishing_w_reallocated_0.5$lat_centre)) # 157 observations are not linked to a cell (original file from Watson database)... neglectible. 
# which(is.na(fishing_w_reallocated_0.5$new_lat)) # 157 without new lat, due to unassigned cells

fishing_w_reallocated_0.5 <- fishing_w_reallocated_0.5 %>%
  filter(!is.na(new_lat))

#write_csv(fishing_w_reallocated_0.5, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/fishing_w_reallocated_Gage_GFW_0.5_Nov10_25.csv")

w_reallocated_extent_0.5 <- fishing_w_reallocated_0.5 %>%
  group_by(new_lat,new_lon) %>%
  summarize(reported_ind=sum(reported_ind)) %>%
  filter(reported_ind>0.1) %>% # at least 0.1 tons caught over 3y period
  mutate(sqrt_reported_ind=sqrt(sqrt(reported_ind)))
# sum(w_reallocated_extent_0.5$reported_ind) #229,601,442 tons 

ggplot(w_reallocated_extent_0.5, aes(x = sqrt_reported_ind)) +
  geom_histogram(position = "identity", alpha = 0.8, bins = 100) +
  theme_minimal() +
  labs(x = "Value", y = "Count")+
  coord_flip()

# nb cells
nrow(w_reallocated_extent_0.5) # 71,638 cells

## rasterize 
ext <- ext(min(w_reallocated_extent_0.5$new_lon,na.rm = T),
           max(w_reallocated_extent_0.5$new_lon,na.rm = T),
           min(w_reallocated_extent_0.5$new_lat,na.rm = T),
           max(w_reallocated_extent_0.5$new_lat,na.rm = T))

r_template_0.5 <- rast(ext, resolution=0.5, crs="EPSG:4326")
vir_colors <- rev(viridis(100))
my_colors <- c("white", vir_colors)

reallocated_w_vect_0.5 <- vect(w_reallocated_extent_0.5,
                           geom=c("new_lon","new_lat"),
                           crs="EPSG:4326")
reallocated_w_rast_0.5 <-  rasterize(reallocated_w_vect_0.5, r_template_0.5,
                                 field= "sqrt_reported_ind")
plot(reallocated_w_rast_0.5, col=my_colors)



