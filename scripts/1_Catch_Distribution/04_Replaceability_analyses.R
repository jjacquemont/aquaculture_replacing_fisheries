library(viridis)

#### 0 - Data download ####
catch_df <- read_csv(file.path("/home/shares/aquaculture/input/Watson/v5.0/Catch2015_2019.csv")) %>%
  janitor::clean_names() %>%
  filter(reported_ind!=0)

catch_disag_df <- read_csv(file.path("/home/shares/aquaculture/ARF/jacquemont_2025/generated_data/catches_disaggregated_Oct8_25.csv")) %>%
  filter(reported_ind!=0)

cell_realloc <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/fishing_w_reallocated_Gage_GFW_0.5_Nov10_25.csv") %>%
  distinct(lon_centre.x,lat_centre,new_lat,new_lon,cell)

w_country <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_country.csv") %>% 
  janitor::clean_names() 

w_gear_df <- fread(file.path("/home/shares/aquaculture/input/Watson/v5.0/Codes_gear.csv")) %>%
  janitor::clean_names() %>%
  distinct(f_gear_code,fleet_gear_name)

ASFIS_2025 <- read_csv(file.path("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/Aquaculture_2025/ASFIS_sp_2025.csv"), show_col_types = FALSE) %>% janitor::clean_names()

CL_FI_sp_2025 <- read_csv(file.path("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/Aquaculture_2025/CL_FI_SPECIES_GROUPS.csv"),show_col_types = FALSE) %>%
  dplyr::select("3A_Code","Taxonomic_Code","Identifier","Name_En", "Scientific_Name","Major_Group","Yearbook_Group_En","ISSCAAP_Group_En","CPC_Class_En") %>%
  janitor::clean_names() %>%
  mutate(scientific_name=tolower(scientific_name))

aqua_prod <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/Aquaculture_2025/Aquaculture_Quantity.csv") %>%
  janitor::clean_names() %>%
  filter(period>2020) %>% # 3 most recent years of data
  group_by(species_alpha_3_code) %>%
  summarize(tons_aqua=sum(value)/3, # tons / year
            environment_alpha_2_code=paste(unique(environment_alpha_2_code), collapse = ", ")) %>%
  filter(tons_aqua>1)

#### 1.1.  replaceable species catch per country ####
country_species <- catch_disag_df %>%
  group_by(c_number,species_name) %>%
  summarize(reported_ind=sum(reported_ind)) %>% 
  #length(unique(country_species$species_name)) # 17408 because all Aquamaos spp included
  filter(reported_ind!=0) %>% # 11,003 species with some catch
  filter(reported_ind>1) # 7,620 spp with > 1 ton catch

## Joining catch data with FAO species list
country_suitable <- country_species %>%
  mutate(species_name=str_replace_all(species_name, "_", " ")) %>%
  # modify species name mismatch
  mutate(species_name=case_when(species_name=="pagrus auratus"~"chrysophrys auratus",
                                species_name=="thyrsites atun"~"leionura atun",
                                TRUE ~ species_name)) %>%
  left_join(CL_FI_sp_2025, by=c("species_name"="scientific_name")) %>%
  left_join(aqua_prod, by=c("x3a_code"="species_alpha_3_code"))

## total fishery catch per country
country_tot_captures <- country_species %>%
  group_by(c_number) %>%
  summarize(reported_ind=sum(reported_ind))%>%
  left_join(w_country, by=c("c_number"="cnumber")) %>%
  arrange(desc(reported_ind))

## proportion replaceable
country_targets <-  country_suitable %>%
  filter(!is.na(tons_aqua)) %>%
  group_by(c_number) %>%
  summarize(replaceable_catch=sum(reported_ind)) %>%
  left_join(country_tot_captures) %>%
  mutate(prop_replaceable=replaceable_catch/reported_ind*100) %>%
  mutate(fao_name=factor(fao_name,levels=rev(country_tot_captures$fao_name)))%>%
  arrange(desc(reported_ind))


## figure 
ggplot(country_targets[0:20,])+
  geom_bar(stat="identity",aes(x=fao_name,y=reported_ind),fill="tan",width=0.7)+
  geom_bar(stat="identity",aes(x=fao_name,y=replaceable_catch),fill="steelblue",width=0.7)+
  coord_flip()+
  theme_classic()+
  geom_text(aes(label=round(prop_replaceable,0), x=fao_name,y=replaceable_catch),
            hjust = -0.5, vjust=0.5, #position above bar
            color="black", size=3)+
  labs(x="", y="catch (tons / year)")

#### 1.2. replaceable genus catch per country ####
genus_country <- country_species %>%
  mutate(genus=sub("_.*", "", species_name)) %>%
  group_by(c_number,genus) %>%
  summarize(reported_ind=sum(reported_ind))

genus_aqua_prod <- aqua_prod %>%
  left_join(CL_FI_sp_2025, by=c("species_alpha_3_code"="x3a_code"))%>%
  mutate(genus=sub(" .*", "", scientific_name))%>%
  group_by(genus) %>%
  summarize(tons_aqua=sum(tons_aqua))

replaceable_genus <- genus_country %>%
  left_join(genus_aqua_prod, by="genus") %>% 
  filter(!is.na(tons_aqua)) %>%
  group_by(c_number) %>%
  summarize(replaceable_catch=sum(reported_ind)) %>%
  left_join(country_tot_captures) %>%
  mutate(prop_replaceable=replaceable_catch/reported_ind*100) %>%
  mutate(fao_name=factor(fao_name,levels=rev(country_tot_captures$fao_name)))%>%
  arrange(desc(reported_ind))

ggplot(replaceable_genus[0:20,])+
  geom_bar(stat="identity",aes(x=fao_name,y=reported_ind),fill="tan",width=0.7)+
  geom_bar(stat="identity",aes(x=fao_name,y=replaceable_catch),fill="steelblue",width=0.7)+
  geom_bar(data=country_targets[0:20,],stat="identity",aes(x=fao_name,y=replaceable_catch),
           fill="lightblue2",width=0.7)+
  coord_flip()+
  theme_classic()+
  geom_text(aes(label=round(prop_replaceable,0), x=fao_name,y=replaceable_catch),
            hjust = -0.4, vjust=0.5, #position above bar
            color="black", size=3)+
  labs(x="", y="catch (tons / year)")

## total globally
tot_capture <- sum(country_tot_captures$reported_ind) # 128,638,264
#sum(country_species$reported_ind) # 128,638,264
tot_farmable_sp <- sum(country_targets$replaceable_catch)
tot_farmable_sp/tot_capture * 100 # 10%

tot_farmable_genus <- sum(replaceable_genus$replaceable_catch)
tot_farmable_genus/tot_capture * 100 # 27%

ggplot()+
  geom_bar(stat="identity",aes(x=1,y=tot_capture),fill="tan",width=0.7)+
  geom_bar(stat="identity",aes(x=1,y=tot_farmable_genus),fill="steelblue",width=0.7)+
  geom_bar(stat="identity",aes(x=1,y=tot_farmable_sp),fill="lightblue2",width=0.7)+
  coord_flip()+
  theme_classic()+
  labs(x="", y="catch (tons / year)")

#### 2. Spatial distribution -- RUN ####
#-----2.1. Before spatial reallocation -- RUN -------
## total catch per pixel
tot_map <- catch_disag_df %>%
  group_by(loiczid) %>%
  summarize(reported_ind_tot=sum(reported_ind))

## species-level replacement
replaceable_map_sp <- catch_disag_df %>%
  group_by(loiczid,species_name) %>%
  summarize(reported_ind=sum(reported_ind)) %>% 
  filter(reported_ind!=0) %>%
  mutate(species_name=str_replace_all(species_name, "_", " ")) %>%
  # modify species name mismatch
  mutate(species_name=case_when(species_name=="pagrus auratus"~"chrysophrys auratus",
                                species_name=="thyrsites atun"~"leionura atun",
                                TRUE ~ species_name)) %>%
  left_join(CL_FI_sp_2025, by=c("species_name"="scientific_name")) %>%
  left_join(aqua_prod, by=c("x3a_code"="species_alpha_3_code")) %>%
  filter(!is.na(tons_aqua)) %>% #removes all catches that are not associated with farmed species
  group_by(loiczid) %>%
  summarize(replaceable_sp=sum(reported_ind))

## genus-level replacement
replaceable_map_genus <- catch_disag_df %>%
  group_by(loiczid,species_name) %>%
  summarize(reported_ind=sum(reported_ind)) %>% 
  # modify species name mismatch
  mutate(species_name=case_when(species_name=="pagrus auratus"~"chrysophrys auratus",
                                species_name=="thyrsites atun"~"leionura atun",
                                TRUE ~ species_name)) %>%
  mutate(genus=sub("_.*", "", species_name)) %>%
  group_by(loiczid,genus) %>%
  summarize(reported_ind=sum(reported_ind))%>%
  filter(reported_ind!=0)  %>%
  left_join(genus_aqua_prod, by="genus") %>%
  filter(!is.na(tons_aqua)) %>% #removes all catches that are not associated with farmed species
  group_by(loiczid) %>%
  summarize(replaceable_genus=sum(reported_ind))

prop_replaceable_map <- tot_map %>%
  left_join(replaceable_map_sp,by="loiczid") %>%
  left_join(replaceable_map_genus,by="loiczid") %>%
  # when NA in reported_ind after left_join, means no replaceable catch
  mutate(replaceable_sp=case_when(is.na(replaceable_sp)~0,
                                TRUE~replaceable_sp),
         replaceable_genus=case_when(is.na(replaceable_genus)~0,
                                  TRUE~replaceable_genus)) %>%
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100) %>%
  left_join(read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv") %>%
              janitor::clean_names(),by=c("loiczid"="cell")) 

## rasterize
ext <- ext(min(prop_replaceable_map$lon_centre,na.rm = T),
           max(prop_replaceable_map$lon_centre,na.rm = T),
           min(prop_replaceable_map$lat_centre,na.rm = T),
           max(prop_replaceable_map$lat_centre,na.rm = T))

r_template_0.5 <- rast(ext, resolution=0.5, crs="EPSG:4326")
vir_colors <- rev(viridis(100))
my_colors <- c("white", vir_colors)

cells_w_vect_0.5 <- vect(prop_replaceable_map, geom=c("lon_centre","lat_centre"),crs="EPSG:4326")
cells_w_rast_0.5 <-  rasterize(cells_w_vect_0.5, r_template_0.5, field= "prop_rep_sp")
plot(cells_w_rast_0.5, col=my_colors)

#---------- 2.2. After spatial reallocation -- RUN ------------
## file attributing previous locations to GFW locations
## reallocating to GFW locations
replaceable_map_realloc <- prop_replaceable_map %>%
  left_join(cell_realloc,by=c("loiczid"="cell"))%>%
  group_by(new_lat,new_lon) %>% ## new coordinates from GFW locations
  summarize(replaceable_sp=sum(replaceable_sp),
            replaceable_genus=sum(replaceable_genus))

tot_map_realloc <- tot_map %>%
  left_join(cell_realloc,by=c("loiczid"="cell"))%>%
  group_by(new_lat,new_lon) %>% ## new coordinates from GFW locations
  summarize(reported_ind_tot=sum(reported_ind_tot))

prop_replaceable_map_realloc <- tot_map_realloc %>%
  left_join(replaceable_map_realloc,by=c("new_lat","new_lon")) %>%
  # when NA in reported_ind after left_join, means no replaceable catch
  mutate(replaceable_sp=case_when(is.na(replaceable_sp)~0,
                                  TRUE~replaceable_sp),
         replaceable_genus=case_when(is.na(replaceable_genus)~0,
                                     TRUE~replaceable_genus)) %>%
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100) 

## density distribution of catch that is farmable
ggplot(prop_replaceable_map_realloc, aes(x = prop_rep_sp)) +
  geom_histogram(position = "identity", alpha = 0.9, bins = 100) +
  theme_classic() +
  labs(x = "Value", y = "Count")+
  coord_flip()

ggplot(prop_replaceable_map_realloc, aes(x = prop_rep_genus)) +
  geom_histogram(position = "identity", alpha = 0.9, bins = 100) +
  theme_classic() +
  labs(x = "Value", y = "Count")+
  coord_flip()

## map representation
ext <- ext(min(prop_replaceable_map_realloc$new_lon,na.rm = T),
           max(prop_replaceable_map_realloc$new_lon,na.rm = T),
           min(prop_replaceable_map_realloc$new_lat,na.rm = T),
           max(prop_replaceable_map_realloc$new_lat,na.rm = T))

r_template_0.5 <- rast(ext, resolution=0.5, crs="EPSG:4326")
vir_colors <- rev(viridis(100))
my_colors <- c("white", vir_colors)

cells_w_vect_0.5_realloc <- vect(prop_replaceable_map_realloc, geom=c("new_lon","new_lat"),crs="EPSG:4326")

# species
cells_w_rast_0.5_realloc_sp <-  rasterize(cells_w_vect_0.5_realloc, r_template_0.5, field= "prop_rep_sp")
plot(cells_w_rast_0.5_realloc_sp, col=my_colors)

# genus
cells_w_rast_0.5_realloc_genus <-  rasterize(cells_w_vect_0.5_realloc, r_template_0.5, field= "prop_rep_genus")
plot(cells_w_rast_0.5_realloc_genus, col=my_colors)

#### 3. Replaceable proportion by other factors (after reallocation) ####
#### 3.1. Data download and conversion -- RUN ####
## EEZ 
EEZ <- st_read("/home/jacquemont/transversal-data/EEZ/eez_v12.shp")
# st_crs(EEZ) # WGS 84, EPSG 4326
template_rast <-  rast(EEZ, resolution = 0.5) 
EEZ_rast <- rasterize(EEZ,template_rast, field="ISO_SOV1")
eez_table_w <- terra::extract(EEZ_rast, cells_w_vect_0.5_realloc, 
                              weights = F, exact = F, xy=T)

## FAO
FAO_vect <- st_read("/home/jacquemont/transversal-data/FAO_Fishing_Areas/FAO_Major_Fishing_Areas.shp")
FAO_vect <- st_transform(FAO_vect, 4326) # reproject to WGS84 lon/lat
FAO_rast <- rasterize(FAO_vect,template_rast, field="F_CODE")
fao_table_w <- terra::extract(FAO_rast, cells_w_vect_0.5_realloc,
                              weights = F, exact = F, xy=T)

## bathymetry
bathymetry <- rast("/home/jacquemont/transversal-data/raw_bathy.tif")
bathy_table_w <- terra::extract(bathymetry, cells_w_vect_0.5_realloc,
                                weights = F, exact = F, xy=T)
## join
replaceable_map_info <- prop_replaceable_map_realloc %>%
  cbind(bathy_table_w %>% dplyr::select(bathymetry_classified3R),
        eez_table_w %>% dplyr::select(ISO_SOV1),
        fao_table_w %>% dplyr::select(F_CODE))

#### 3.2. Results by EEZ ####
replaceable_map_EEZ <- replaceable_map_info %>%
  group_by(ISO_SOV1) %>%
  summarize(reported_ind_tot=sum(reported_ind_tot),
            replaceable_sp=sum(replaceable_sp),
            replaceable_genus=sum(replaceable_genus)) %>%
  filter(!is.na(ISO_SOV1)) %>% #filters out cells falling outside EEZs
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100) %>%
  arrange(desc(reported_ind_tot)) %>%
  mutate(ISO_SOV1=factor(ISO_SOV1,levels=rev(ISO_SOV1)))

ggplot(replaceable_map_EEZ[0:20,])+
  geom_bar(stat="identity",aes(x=ISO_SOV1,y=reported_ind_tot),fill="tan",width=0.7)+
  geom_bar(stat="identity",aes(x=ISO_SOV1,y=replaceable_genus),fill="steelblue",width=0.7)+
  geom_bar(stat="identity",aes(x=ISO_SOV1,y=replaceable_sp),fill="lightblue2",width=0.7)+
  coord_flip()+
  theme_classic()+
  geom_text(aes(label=round(prop_rep_genus,0), x=ISO_SOV1, y=replaceable_genus),
            hjust = -0.5, vjust=0.5, #position above bar
            color="black", size=3)+
  labs(x="", y="catch (tons / year)")

#### 3.3. Results by bathymetry ####
#### 3.3.1. Bathymetry, all gear types ####
replaceable_map_bathy <- replaceable_map_info %>%
  group_by(bathymetry_classified3R) %>%
  summarize(reported_ind_tot=sum(reported_ind_tot),
            replaceable_sp=sum(replaceable_sp),
            replaceable_genus=sum(replaceable_genus)) %>%
  filter(!is.na(bathymetry_classified3R)) %>% #filters out cells falling outside defined bathymetric zones
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100) %>%
  arrange(desc(reported_ind_tot)) %>%
  mutate(bathymetry_classified3R=factor(bathymetry_classified3R,
         levels=rev(c("-30","-60","-150","-300","-1000","-3500","-6000","-11000"))))

ggplot(replaceable_map_bathy)+
  geom_bar(stat="identity",aes(x=bathymetry_classified3R,y=reported_ind_tot),fill="tan",width=0.7)+
  geom_bar(stat="identity",aes(x=bathymetry_classified3R,y=replaceable_genus),fill="steelblue",width=0.7)+
  geom_bar(stat="identity",aes(x=bathymetry_classified3R,y=replaceable_sp),fill="lightblue2",width=0.7)+
  coord_flip()+
  theme_classic()+
  geom_text(aes(label=round(prop_rep_genus,0), x=bathymetry_classified3R, y=replaceable_genus),
            hjust = -0.5, vjust=0.5, #position above bar
            color="black", size=3)+
  labs(x="", y="catch (tons / year)")

replaceable_bathy_compo <- catch_disag_df %>%
  group_by(loiczid,species_name) %>%
  summarize(reported_ind=sum(reported_ind)) %>% 
  mutate(species_name=str_replace_all(species_name, "_", " ")) %>%
  # modify species name mismatch
  mutate(species_name=case_when(species_name=="pagrus auratus"~"chrysophrys auratus",
                                species_name=="thyrsites atun"~"leionura atun",
                                TRUE ~ species_name)) %>%
  left_join(CL_FI_sp_2025, by=c("species_name"="scientific_name")) %>%
  inner_join(aqua_prod, by=c("x3a_code"="species_alpha_3_code"))%>%
  left_join(cell_realloc,by=c("loiczid"="cell")) %>%
  left_join(replaceable_map_info,by=c("new_lat","new_lon")) %>%
  filter(!is.na(bathymetry_classified3R)) %>%
  group_by(bathymetry_classified3R,species_name) %>%
  summarize(reported_ind=sum(reported_ind)) %>% 
  group_by(bathymetry_classified3R) %>%
  slice_max(order_by = reported_ind, n = 5, with_ties = TRUE) %>%
  arrange(desc(reported_ind), .by_group = TRUE) %>%
  ungroup() %>%
  mutate(initials=str_split(species_name, " ") %>% 
           map_chr(~ paste0(substr(.x, 1, 1), collapse = "")),
        bathymetry_classified3R=factor(bathymetry_classified3R,
          levels=rev(c("-30","-60","-150","-300","-1000","-3500","-6000","-11000"))))

ggplot(replaceable_bathy_compo,aes(x=bathymetry_classified3R,y=reported_ind,label=initials)) +
  geom_bar(stat="identity",position="stack",fill="lightblue2",color="black",size=0.1,width=0.7) +
  geom_text(aes(label=ifelse(reported_ind > 30000, initials, "")),
            position = position_stack(vjust = 0.5),
            #hjust = 1, vjust=0.5, #position above bar
            color="black", size=2)+
  coord_flip()+
  theme_classic()+
  #scale_fill_viridis_d()+
  scale_x_discrete(position="top")+
  scale_y_reverse()

#### 3.3.1. Bathymetry, for benthic gear types ####
## total catch per pixel
benthic_tot <- catch_disag_df %>%
  filter(f_gear_code %in% 4:6) %>% ## keep only benthic gears
  group_by(loiczid) %>%
  summarize(reported_ind_tot=sum(reported_ind))

## replaceable species catch
benthic_replaceable_sp <- catch_disag_df %>%
  filter(f_gear_code %in% 4:6) %>% ## keep only benthic gears
  group_by(loiczid,species_name) %>%
  summarize(reported_ind=sum(reported_ind)) %>%
  mutate(species_name=str_replace_all(species_name, "_", " ")) %>%
  # modify species name mismatch
  mutate(species_name=case_when(species_name=="pagrus auratus"~"chrysophrys auratus",
                                species_name=="thyrsites atun"~"leionura atun",
                                TRUE ~ species_name)) %>%
  left_join(CL_FI_sp_2025, by=c("species_name"="scientific_name")) %>%
  left_join(aqua_prod, by=c("x3a_code"="species_alpha_3_code")) %>%
  filter(!is.na(tons_aqua)) %>% #removes all catches that are not associated with farmed species
  group_by(loiczid) %>%
  summarize(replaceable_sp=sum(reported_ind))

## replaceable genus catch
benthic_replaceable_genus <- catch_disag_df %>%
  filter(f_gear_code %in% 4:6) %>% ## keep only benthic gears
  group_by(loiczid,species_name) %>%
  summarize(reported_ind=sum(reported_ind)) %>%
  # modify species name mismatch
  mutate(species_name=case_when(species_name=="pagrus_auratus"~"chrysophrys_auratus",
                                species_name=="thyrsites_atun"~"leionura_atun",
                                TRUE ~ species_name)) %>%
  mutate(genus=sub("_.*", "", species_name)) %>%
  group_by(loiczid,genus) %>%
  summarize(reported_ind=sum(reported_ind)) %>%
  left_join(genus_aqua_prod, by="genus") %>%
  filter(!is.na(tons_aqua)) %>% #removes all catches that are not associated with farmed species
  group_by(loiczid) %>%
  summarize(replaceable_genus=sum(reported_ind)) 

## figure
benthic_replaceable <- benthic_tot %>%
  left_join(benthic_replaceable_genus, by="loiczid") %>%
  left_join(benthic_replaceable_sp, by="loiczid") %>%
  left_join(cell_realloc, by=c("loiczid"="cell")) %>%
  left_join(replaceable_map_info %>% dplyr::select(new_lat,new_lon,bathymetry_classified3R),
            by=c("new_lat","new_lon")) %>%
  group_by(bathymetry_classified3R) %>%
  summarize(reported_ind_tot=sum(reported_ind_tot,na.rm=T),
            replaceable_sp=sum(replaceable_sp,na.rm=T),
            replaceable_genus=sum(replaceable_genus,na.rm=T)) %>%
  filter(!is.na(bathymetry_classified3R)) %>% #filters out cells falling outside defined bathymetric zones
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100) %>%
  arrange(desc(reported_ind_tot)) %>%
  mutate(bathymetry_classified3R=factor(bathymetry_classified3R,
                                        levels=rev(c("-30","-60","-150","-300","-1000","-3500","-6000","-11000"))))

ggplot(benthic_replaceable)+
  geom_bar(stat="identity",aes(x=bathymetry_classified3R,y=reported_ind_tot/1000000),fill="tan",width=0.7)+
  geom_bar(stat="identity",aes(x=bathymetry_classified3R,y=replaceable_genus/1000000),fill="steelblue",width=0.7)+
  geom_bar(stat="identity",aes(x=bathymetry_classified3R,y=replaceable_sp/1000000),fill="lightblue2",width=0.7)+
  coord_flip()+
  theme_classic()+
  geom_text(aes(label=round(prop_rep_genus,0), x=bathymetry_classified3R, y=replaceable_genus/1000000),
            hjust = -0.5, vjust=0.5, #position above bar
            color="black", size=3)+
  labs(x="", y="catch (million tonnes / year)")

## catch composition
replaceable_benthic_compo <- catch_disag_df %>%
  filter(f_gear_code %in% 4:6) %>% ## keep only benthic gears
  group_by(loiczid,species_name) %>%
  summarize(reported_ind=sum(reported_ind)) %>% 
  mutate(species_name=str_replace_all(species_name, "_", " ")) %>%
  # modify species name mismatch
  mutate(species_name=case_when(species_name=="pagrus auratus"~"chrysophrys auratus",
                                species_name=="thyrsites atun"~"leionura atun",
                                TRUE ~ species_name)) %>%
  left_join(CL_FI_sp_2025, by=c("species_name"="scientific_name")) %>%
  inner_join(aqua_prod, by=c("x3a_code"="species_alpha_3_code"))%>%
  left_join(cell_realloc,by=c("loiczid"="cell")) %>%
  left_join(replaceable_map_info,by=c("new_lat","new_lon")) %>%
  filter(!is.na(bathymetry_classified3R)) %>%
  group_by(bathymetry_classified3R,species_name) %>%
  summarize(reported_ind=sum(reported_ind)) %>% 
  group_by(bathymetry_classified3R) %>%
  slice_max(order_by = reported_ind, n = 5, with_ties = TRUE) %>%
  arrange(desc(reported_ind), .by_group = TRUE) %>%
  ungroup() %>%
  mutate(initials=str_split(species_name, " ") %>% 
           map_chr(~ paste0(substr(.x, 1, 1), collapse = "")),
         bathymetry_classified3R=factor(bathymetry_classified3R,
                                        levels=rev(c("-30","-60","-150","-300","-1000","-3500","-6000","-11000"))))

ggplot(replaceable_benthic_compo,aes(x=bathymetry_classified3R,y=sqrt(reported_ind),label=initials)) +
  geom_bar(stat="identity",position="stack",fill="lightblue2",color="black",size=0.1,width=0.7) +
  geom_text(aes(label=ifelse(reported_ind > 3000, initials, "")),
            position = position_stack(vjust = 0.5),
            #hjust = 1, vjust=0.5, #position above bar
            color="black", size=2)+
  coord_flip()+
  theme_classic()+
  #scale_fill_viridis_d()+
  scale_x_discrete(position="top")+
  scale_y_reverse()

#### 3.3. Results by FAO region ####
replaceable_map_FAO <- replaceable_map_info %>%
  group_by(F_CODE) %>%
  summarize(reported_ind_tot=sum(reported_ind_tot),
            replaceable_sp=sum(replaceable_sp),
            replaceable_genus=sum(replaceable_genus)) %>%
  filter(!is.na(F_CODE)) %>% #filters out cells falling outside defined bathymetric zones
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100) %>%
  arrange(desc(reported_ind_tot)) %>%
  mutate(F_CODE=factor(F_CODE,levels=rev(F_CODE)))

ggplot(replaceable_map_FAO[0:20,])+
  geom_bar(stat="identity",aes(x=F_CODE,y=reported_ind_tot),fill="tan",width=0.7)+
  geom_bar(stat="identity",aes(x=F_CODE,y=replaceable_genus),fill="steelblue",width=0.7)+
  geom_bar(stat="identity",aes(x=F_CODE,y=replaceable_sp),fill="lightblue2",width=0.7)+
  coord_flip()+
  theme_classic()+
  geom_text(aes(label=round(prop_rep_genus,0), x=F_CODE, y=replaceable_genus),
            hjust = -0.5, vjust=0.5, #position above bar
            color="black", size=3)+
  labs(x="", y="catch (tons / year)")

#### 3.4. Results by gear type ####
w_gear_df <- fread(file.path("/home/shares/aquaculture/input/Watson/v5.0/Codes_gear.csv")) %>%
  janitor::clean_names() %>%
  distinct(f_gear_code,fleet_gear_name)

## total catch per pixel
tot_gear <- catch_disag_df %>%
  group_by(f_gear_code) %>%
  summarize(reported_ind_tot=sum(reported_ind))

## species-level replacement
replaceable_gear_sp <- catch_disag_df %>%
  group_by(f_gear_code,species_name) %>%
  summarize(reported_ind=sum(reported_ind)) %>% 
  mutate(species_name=str_replace_all(species_name, "_", " ")) %>%
  # modify species name mismatch
  mutate(species_name=case_when(species_name=="pagrus auratus"~"chrysophrys auratus",
                                species_name=="thyrsites atun"~"leionura atun",
                                TRUE ~ species_name)) %>%
  left_join(CL_FI_sp_2025, by=c("species_name"="scientific_name")) %>%
  left_join(aqua_prod, by=c("x3a_code"="species_alpha_3_code")) %>%
  filter(!is.na(tons_aqua)) %>% #removes all catches that are not associated with farmed species
  group_by(f_gear_code) %>%
  summarize(replaceable_sp=sum(reported_ind))

## genus-level replacement
replaceable_gear_genus <- catch_disag_df %>%
  group_by(f_gear_code,species_name) %>%
  summarize(reported_ind=sum(reported_ind)) %>% 
  # modify species name mismatch
  mutate(species_name=case_when(species_name=="pagrus auratus"~"chrysophrys auratus",
                                species_name=="thyrsites atun"~"leionura atun",
                                TRUE ~ species_name)) %>%
  mutate(genus=sub("_.*", "", species_name)) %>%
  group_by(f_gear_code,genus) %>%
  summarize(reported_ind=sum(reported_ind))%>%
  filter(reported_ind!=0)  %>%
  left_join(genus_aqua_prod, by="genus") %>%
  filter(!is.na(tons_aqua)) %>% #removes all catches that are not associated with farmed species
  group_by(f_gear_code) %>%
  summarize(replaceable_genus=sum(reported_ind))

prop_replaceable_gear <- tot_gear %>%
  left_join(replaceable_gear_sp,by="f_gear_code") %>%
  left_join(replaceable_gear_genus,by="f_gear_code") %>%
  # when NA in reported_ind after left_join, means no replaceable catch
  mutate(replaceable_sp=case_when(is.na(replaceable_sp)~0,
                                  TRUE~replaceable_sp),
         replaceable_genus=case_when(is.na(replaceable_genus)~0,
                                     TRUE~replaceable_genus)) %>%
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100) %>%
  left_join(w_gear_df,by="f_gear_code")%>%
  filter(reported_ind_tot!=0) %>%
  arrange(desc(reported_ind_tot)) %>%
  mutate(fleet_gear_name=factor(fleet_gear_name,levels=rev(fleet_gear_name)))

ggplot(prop_replaceable_gear)+
  geom_bar(stat="identity",aes(x=fleet_gear_name,y=reported_ind_tot),fill="tan",width=0.7)+
  geom_bar(stat="identity",aes(x=fleet_gear_name,y=replaceable_genus),fill="steelblue",width=0.7)+
  geom_bar(stat="identity",aes(x=fleet_gear_name,y=replaceable_sp),fill="lightblue2",width=0.7)+
  coord_flip()+
  theme_classic()+
  geom_text(aes(label=round(prop_rep_genus,0), x=fleet_gear_name, y=replaceable_genus),
            hjust = -0.5, vjust=0.5, #position above bar
            color="black", size=3)+
  labs(x="", y="catch (tons / year)")

## catch composition that is farmable by gear type
replaceable_gear_compo <- catch_disag_df %>%
  group_by(f_gear_code,species_name) %>%
  summarize(reported_ind=sum(reported_ind)) %>% 
  filter(reported_ind>0.1) %>%
  mutate(species_name=str_replace_all(species_name, "_", " ")) %>%
  # modify species name mismatch
  mutate(species_name=case_when(species_name=="pagrus auratus"~"chrysophrys auratus",
                                species_name=="thyrsites atun"~"leionura atun",
                                TRUE ~ species_name),
         initials=str_split(species_name, " ") %>% 
           map_chr(~ paste0(substr(.x, 1, 1), collapse = ""))) %>%
  left_join(CL_FI_sp_2025, by=c("species_name"="scientific_name")) %>%
  inner_join(aqua_prod, by=c("x3a_code"="species_alpha_3_code"))%>%
  left_join(w_gear_df,by="f_gear_code")%>%
  group_by(f_gear_code) %>%
  slice_max(order_by = reported_ind, n = 5, with_ties = TRUE) %>%
  arrange(desc(reported_ind), .by_group = TRUE) %>%
  ungroup() %>%
  mutate(fleet_gear_name=factor(fleet_gear_name,levels=rev(prop_replaceable_gear$fleet_gear_name))) 

#ggplot(replaceable_gear_compo,aes(x=fleet_gear_name,y=reported_ind,fill=species_name,label=initials),width=0.7) +
ggplot(replaceable_gear_compo,aes(x=fleet_gear_name,y=reported_ind,label=initials)) +
  geom_bar(stat="identity",position="stack",fill="lightblue2",color="black",size=0.1,width=0.7) +
  geom_text(aes(label=ifelse(reported_ind > 30000, initials, "")),
            position = position_stack(vjust = 0.5),
            #hjust = 1, vjust=0.5, #position above bar
            color="black", size=2)+
  coord_flip()+
  theme_classic()+
  #scale_fill_viridis_d()+
  scale_x_discrete(position="top")+
  scale_y_reverse()

#### 4. Map combining levels of catch and levels of replaceability ####
#### 4.1. 2D Color gradient ####
library(RColorBrewer)
library(scales)

# left gradient: total catch, red palette 
display.brewer.pal(n = 4, name = 'Reds')
redGradient <- rev(brewer.pal(4,"Reds"))

# right gradient: % replaceable, blue palette
colfunc  <- colorRampPalette(c("#440154","#6ac5fe"))
rightGradient <- colfunc(4)
show_col(rightGradient)

# Creating a 4-color gradients from left to right 
twoDpalette <- c()
for (k in c(4:1)){
  colfunc <- colorRampPalette(c(redGradient[k],rightGradient[k]))
  palette <- colfunc(4)
  twoDpalette <- append(twoDpalette,palette)
}
show_col(twoDpalette)
show_col(twoDpalette,label=FALSE)

#### 4.2. Pixel allocation ####
quartiles_tot_catch <- quantile(prop_replaceable_map_realloc$reported_ind_tot)
color_index <- matrix(1:16,nrow=4)

map_2d <- prop_replaceable_map_realloc %>%
  filter(reported_ind_tot!=0) %>%
  mutate(quartile_catch=case_when(reported_ind_tot<quartiles_tot_catch[2]~1,
                                  reported_ind_tot>=quartiles_tot_catch[2] & reported_ind_tot<quartiles_tot_catch[3]~2,
                                  reported_ind_tot>=quartiles_tot_catch[3]& reported_ind_tot<quartiles_tot_catch[4]~3,
                                  reported_ind_tot>=quartiles_tot_catch[4]~4),
         quartile_rep_sp=case_when(prop_rep_sp<25 ~ 1,
                                   prop_rep_sp>=25 & prop_rep_sp<50 ~ 2,
                                   prop_rep_sp>=50 & prop_rep_sp<75~ 3,
                                   prop_rep_sp>=75 ~ 4),
         quartile_rep_genus=case_when(prop_rep_genus<25 ~ 1,
                                   prop_rep_genus>=25 & prop_rep_genus<50~ 2,
                                   prop_rep_genus>=50 & prop_rep_genus<75~ 3,
                                   prop_rep_genus>=75 ~ 4)) %>%
  mutate(color_sp=color_index[cbind(quartile_catch,quartile_rep_sp)],
         color_genus=color_index[cbind(quartile_catch,quartile_rep_genus)])

cells_2d <- vect(map_2d, geom=c("new_lon","new_lat"),crs="EPSG:4326")

# species
cells_2d_sp <-  rasterize(cells_2d, r_template_0.5, field= "color_sp")
plot(cells_2d_sp, col=twoDpalette)

# genus
cells_2d_genus <-  rasterize(cells_2d, r_template_0.5, field= "color_genus")
plot(cells_2d_genus, col=twoDpalette)


#### 5. Replaceable catch composition of different regions ####
catch_compo <- catch_disag_df %>%
  group_by(loiczid,species_name) %>%
  summarize(reported_ind=sum(reported_ind)) %>%
  left_join(prop_replaceable_map, by="loiczid")

# Antarctic
catch_compo1 <- catch_compo %>%
  filter(lon_centre> 20 & lon_centre< 60 & lat_centre> -50 & lat_centre< -40) %>%
  #filter(prop_rep_genus>60) %>%
  group_by(species_name) %>%
  summarize(reported_ind=sum(reported_ind))

# Gulf of California
catch_compo2 <- catch_compo %>%
  filter(lon_centre> -120 & lon_centre< -100 & lat_centre>15 & lat_centre<20) %>%
  filter(prop_rep_genus>60) %>%
  group_by(species_name) %>%
  summarize(reported_ind=sum(reported_ind))

# Indian Ocean
catch_compo3 <- catch_compo %>%
  filter(lon_centre> 50 & lon_centre< 65 & lat_centre>15 & lat_centre<20) %>%
  #filter(prop_rep_genus>60) %>%
  group_by(species_name) %>%
  summarize(reported_ind=sum(reported_ind))

# East Australia
catch_compo4 <- catch_compo %>%
  filter(lon_centre> 150 & lon_centre< 160 & lat_centre> -40 & lat_centre< -25) %>%
  filter(prop_rep_genus>60) %>%
  group_by(species_name) %>%
  summarize(reported_ind=sum(reported_ind))

# NW Pacific
catch_compo5 <- catch_compo %>%
  filter(lon_centre> -135 & lon_centre< -120 & lat_centre> 40 & lat_centre< 50) %>%
  #filter(prop_rep_genus>60) %>%
  group_by(species_name) %>%
  summarize(reported_ind=sum(reported_ind))

# NW Atlantic
catch_compo6 <- catch_compo %>%
  filter(lon_centre> -20 & lon_centre< 0 & lat_centre> 40 & lat_centre< 50) %>%
  filter(prop_rep_genus>60) %>%
  group_by(species_name) %>%
  summarize(reported_ind=sum(reported_ind))

