# ---- Goal: shrinking the fisheries areas by iteratively dropping out the least productive cells-------
#------Procedure is to: 
# 1) Load catch (effort) data and country-specific AQ targets
#1b) Calculate targets from 1-100% of total catches 
# 2) Order catch cells by catch and sum up cumulative catch data 
# 3) Calculate the target to be met by each gear type 
# 4) Drop cells until the catch reduction target is met`

' EDIT FOR NEXT RUN:
NEED TO RE RUN NOW THAT WE IDENTIFIED THE ISSUE WITH PAGRUS AURATUS / ATUN'

library(terra)
library(tidyverse)
library(data.table)
library(dtplyr)
library(viridis)

#### --------------- 0. Data download and prep - RUN ------------------------ ####
#### 0.1. Catch data - Disaggregated, reallocated ####
cell_id_w <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv") %>%
  janitor::clean_names()

w_country <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_country.csv") %>% 
  janitor::clean_names() 

coord_reallocation <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/fishing_w_reallocated_Gage_GFW_0.5_Nov10_25.csv") %>%
  distinct(lon_centre.x,lat_centre,new_lat,new_lon,cell)

catch_disag_df <- read_csv("/home/shares/aquaculture/ARF/jacquemont_2025/generated_data/catches_disaggregated_Oct27_25.csv") %>%
  filter(reported_ind!=0) %>%
  # from cell id to coordinates
  left_join(cell_id_w,by=c("loiczid"="cell")) %>% 
  left_join(w_country,by=c("c_number"="cnumber")) %>% 
  # from original to reallocated coordinates
  left_join(coord_reallocation, by=c("lat_centre","lon_centre"="lon_centre.x"))%>% 
  # modify species name mismatch
  mutate(species_name=case_when(species_name=="pagrus_auratus"~"chrysophrys auratus",
                                species_name=="thyrsites_atun"~"leionura atun",
                                TRUE ~ species_name)) %>%
  mutate(species_name=str_replace_all(species_name, "_", " "),
         genus = sub(" .*", "", species_name),
         # divide by 3 to get average values over 3 years of data.
         reported_ind=reported_ind/3) 
# sum(catch_disag_df$reported_ind) 70,558,708

#### 0.2. Aquaculture data ####
sp_info <- read_csv(file.path("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/aquaculture/FAO_2025/CL_FI_SPECIES_GROUPS.csv"),show_col_types = FALSE) %>%
  dplyr::select("3A_Code","Taxonomic_Code","Identifier","Name_En", "Scientific_Name","Major_Group","Yearbook_Group_En","ISSCAAP_Group_En","CPC_Class_En") %>%
  janitor::clean_names() %>%
  mutate(scientific_name=tolower(scientific_name))

aqua_prod <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/aquaculture/FAO_2025/Aquaculture_Quantity.csv") %>%
  janitor::clean_names() %>%
  filter(period>2020) %>% # 3 most recent years of data
  group_by(species_alpha_3_code) %>%
  summarize(tons_aqua=sum(value)/3, # tons / year
            environment_alpha_2_code=paste(unique(environment_alpha_2_code), collapse = ", ")) %>%
  filter(tons_aqua>1) %>%
  left_join(sp_info %>% dplyr::select(x3a_code,scientific_name),
            by=c("species_alpha_3_code"="x3a_code")) %>%
  mutate(scientific_name = tolower(scientific_name))


#### 0.3. Filtering forage species ####
## Forage fish datasets 
forage_spp1 <- sp_info %>%
  filter(isscaap_group_en == "Herrings, sardines, anchovies") %>% 
  mutate(genus = sub(" .*", "", scientific_name),
         name_en = tolower(name_en))

forage_spp2 <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/fisheries/Catch_Spp_Grps.csv")%>%
  filter(Forage_fish == "yes")

forage_spp <- unique(c(forage_spp1$scientific_name, 
                       forage_spp1$name_en, 
                       forage_spp1$genus,
                       forage_spp2$TaxonName))
# NB: One forage fish is listed in the aquaculture production database: "stolephorus waitei"

#write_csv(tibble(species=forage_spp),
 #       "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/forage_spp_2April26.csv")

#length(which(forage_spp1$scientific_name %in% catch_disag_df$species_name))
catch_wo_forage <- catch_disag_df %>% # 70,558,708
  filter(!species_name %in% forage_spp) %>% # sum(catch_data_filtered$reported_ind): 53,917,747
  filter(!genus %in% forage_spp) # sum(catch_data_filtered$reported_ind): 53,891,545

# 23% catches
# (sum(catch_disag_df$reported_ind)-sum(catch_data_filtered$reported_ind))/sum(catch_disag_df$reported_ind)*100 

catch_forage <- catch_disag_df %>% # sum(catch_forage$catch_ton): 16,664,245
  filter(genus %in% forage_spp) %>%
  group_by(species_name) %>%
  summarize(catch_ton=sum(reported_ind))

catch_forage_map <- catch_disag_df %>% # sum(catch_forage$catch_ton): 16,664,245
  filter(genus %in% forage_spp) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ton=sum(reported_ind))%>%
  filter(catch_ton>1)

ggplot()+
  geom_tile(data=catch_forage_map, aes(x=new_lon,y=new_lat,fill=catch_ton),
            width = 1.5,   # increase tile width
            height = 1.5   # increase tile height
  )+
  scale_fill_gradientn(colours = my_colors) +
  theme_classic() +
  labs(fill="catch (tons)") +
  ggtitle("industrial catches of forage fish")

#### 0.4. Map aesthetics ####
vir_colors <- rev(viridis(100))
my_colors <- c("white", vir_colors)

ext <- ext(min(catch_disag_df$new_lon,na.rm = T),
           max(catch_disag_df$new_lon,na.rm = T),
           min(catch_disag_df$new_lat,na.rm = T),
           max(catch_disag_df$new_lat,na.rm = T))

r_template_0.5 <- rast(ext, resolution=0.5, crs="EPSG:4326")

#### --------------- 1. Calculating countries targets - OUTPUTS SAVED --------####
#### 1.1. Total catch reduction targets 
targets <-  catch_wo_forage %>%
  # 1. identify part of the catch that is farmable
  group_by(fao_name,species_name) %>%
  summarise(reported_ind = sum(reported_ind)) %>% 
  inner_join(aqua_prod, by=c("species_name"="scientific_name")) %>%
  #2. compute countries' total
  group_by(fao_name) %>%
  summarise(tot_target = sum(reported_ind, na.rm = TRUE)) 

#### 1.2. Catch reduction targets per gear types 
gear_target <-  catch_wo_forage  %>%
  # 1. identify part of the catch that is farmable
  group_by(fao_name,species_name,f_gear_code) %>%
  summarise(reported_ind = sum(reported_ind)) %>% 
  inner_join(aqua_prod, by=c("species_name"="scientific_name")) %>%
  #2. compute gears' total
  group_by(fao_name,f_gear_code) %>%
  summarise(gear_country_target = sum(reported_ind, na.rm = TRUE)) %>% # gear catch of all farmed spp by country
  left_join(targets, by=c("fao_name"))

#### --------------- 2. Identifying cells to drop - OUTPUTS SAVED ------------ ####
#### 2.1. Order catch cells by catch effort and compute cumulative catch ####
### 2.1.1. Total replaceable catch per cell, country, gear type 
yield_cell_replaceable <-  catch_wo_forage %>% 
  filter(species_name %in% aqua_prod$scientific_name) %>%
  group_by(new_lat,new_lon,fao_name,f_gear_code) %>%
  summarise(tot_replaceable_gear = sum(reported_ind,na.rm = TRUE))

# sum(yield_cell_replaceable$tot_replaceable_gear) # 8,752,822 farmable tons of catch, OK

### 2.1.2. Ordering per total (farmable + non farmable sp) catch per unit area
yield_cell_tot <- catch_wo_forage %>% # use all catch except forage fish
  # 1. calculate catch per unit area (cpua) per country, gear type, and cell 
  # cpua calculated across ALL species, not just farmable
  group_by(new_lat,new_lon,fao_name,f_gear_code) %>%
  summarise(tot_reported_gear = sum(reported_ind),
            ocean_areasqkm=max(ocean_areasqkm)) %>% #when multiple pixels reallocated to a new set of coordinates, attribute the largest area of these pixels
  mutate(cpua=tot_reported_gear/ocean_areasqkm) %>%
  #2. join with replaceable values table to calculate cumulative catches
  left_join(yield_cell_replaceable,by=c("new_lat","new_lon","fao_name","f_gear_code")) %>%
  filter(!is.na(tot_replaceable_gear)) %>% # cells with no replaceable catch are not considered
  group_by(fao_name,f_gear_code) %>%
  arrange(cpua) %>%
  mutate(cum_catch=cumsum(tot_replaceable_gear),
         cpua_ID=1:n()) %>%
  ungroup()

# checking that replaceable catch is always smaller than reported catch >> OK 
# which(yield_cell_tot$tot_replaceable_gear>yield_cell_tot$tot_reported_gear)


#### 2.2. Run scenarios from 10 to 100% of countries targets -WRITTEN ####
for(i in 1:10){
  
  cell_drop_df <- yield_cell_tot %>%
    left_join(gear_target, by=c("fao_name","f_gear_code")) %>%
    mutate(target_level=i/10,
           is_target_met = gear_country_target*i/10 <= cum_catch,
           unique_id = paste(fao_name, f_gear_code, i/10, cpua_ID, sep = "_")) %>%
    ungroup()
  
  write_csv(cell_drop_df,
            paste("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/cells_to_drop_30March_26",
                  i/10, ".csv", sep = ""))
  rm(cell_drop_df)
}

#### 2.3. Master table with cells to drop under each scenario ####
cell_drop_df <- list.files("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/", 
                           pattern = "cells_to_drop_30March_26", 
                           full.names = TRUE) %>%
  map(., read_csv) %>%
  rbindlist(., use.names = TRUE)

# all cells where the target isn't met will drop
cells_to_drop <- cell_drop_df %>%
  filter(is_target_met == FALSE) 

# cells that are just exceeding the limit of the target
cells_to_select <- cell_drop_df %>% 
  filter(is_target_met == TRUE) %>% # filter cells above target
  group_by(fao_name, f_gear_code, target_level) %>%
  filter(cum_catch == min(cum_catch))  # filter cells right above target

# only one cell per target category, so all these cells are selected
which(duplicated(cells_to_select[, c("fao_name", "f_gear_code", "target_level")]))

cell_drop_df <- cell_drop_df %>%
  mutate(drop=case_when(unique_id %in% cells_to_drop$unique_id ~ "yes",
                        unique_id %in% cells_to_select$unique_id ~ "yes",
                        TRUE ~ "no"))

#write_csv(cell_drop_df,
#"/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/cells_selected_for_no_fishing_30March26")


#### ------------- 3. Calculating catch reductions --------------------- ####
#### 3.0. Data download ####
#cell_drop_df <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/cells_selected_for_no_fishing_20Nov25")
#sum(cell_drop_df$tot_replaceable_gear) 132,759,831

cell_drop_df <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/cells_selected_for_no_fishing_30March26")

spatial_ext_tot <- catch_disag_df %>%
  group_by(new_lon,new_lat,fao_name,f_gear_code) %>%
  summarize(all_catches_gear_country=sum(reported_ind))

spatial_ext_benthic <- catch_disag_df %>%
  filter(f_gear_code %in% 4:6) %>%
  group_by(new_lon,new_lat,fao_name,f_gear_code) %>%
  summarize(all_catches_gear_country=sum(reported_ind))
  
## 3.1. for each cell, country, gear type, target level: 
# 3.1.1. calculate proportion of dropped catch
# 3.1.2. if that proportion > 50%, drop the rest of the catch associated with 
# that country, gear type, and cell 

## 3.2. for each cell and pelagic vs. benthic gears:
# 3.2.1. calculate total dropped catch and proportion of total catch

## 3.3. summarize proportion of dropped catch per cell

## 3.4. calculate total dropped catch for each species
# 3.4.1. for farmable species = % target of their total catch + what is dropped 
# when loss catches > 50% in a cell
# 3.4.2. for non-farmable species = what is dropped when loss catches > 50% in a cell

#### 3.1. Dropped catch for 100% replacement #### 
## 3.1.1 Dropped catch per cell, country, gear type, target level
## Calculate proportion of dropped catch = farmable catch / total catch
cell_drop_df_1 <- cell_drop_df %>%
  filter(target_level==1)
# sum(cell_drop_df$tot_replaceable_gear) # 8,752,822 : YES

catch_drop <- cell_drop_df_1 %>%
              dplyr::select(new_lat,new_lon,fao_name,f_gear_code,drop,
                            tot_reported_gear,tot_replaceable_gear,drop) %>%
  # initial catch dropped 
  # when cell x gear type is dropped, dropped catch = total farmable * proportion of the target (here = 1)
  mutate(catch_drop_init=case_when(drop=="yes" ~ tot_replaceable_gear * 1,
                                   TRUE ~ 0)) %>%
  mutate(prop_drop_init=catch_drop_init/tot_reported_gear) %>%
  ## 3.1.2. when proportion of catch drop > 50%, all catches (even non farmable) are dropped 
  mutate(catch_drop_final=case_when(prop_drop_init>=0.5 ~ tot_reported_gear,
                                    TRUE ~ catch_drop_init),
         prop_drop_final=case_when(prop_drop_init>=0.5 ~ 1,
                                    TRUE ~ prop_drop_init))

# sum(catch_drop$catch_drop_init) # 8,752,822
# sum(catch_drop$catch_drop_final) # 9,550,026

#write.csv(catch_drop,
 # "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/prop_drop_cell_30March26.csv")

## 3.2. drop in benthic gear 
catch_drop_benthic <- spatial_ext_benthic %>%
  left_join(catch_drop,by=c("new_lat","new_lon","fao_name","f_gear_code")) %>%
  group_by(new_lat,new_lon) %>%
  summarize(tot_reported_benthic=sum(all_catches_gear_country,na.rm=T),
            catch_drop=sum(catch_drop_final,na.rm=T)) %>%
  mutate(prop_drop=catch_drop/tot_reported_benthic*100) 

sum(catch_drop_benthic$catch_drop)/sum(catch_drop_benthic$tot_reported_benthic)*100

## map representation
my_colors <- c("lightgrey", vir_colors)

ggplot()+
  geom_tile(data=catch_drop_benthic, aes(x=new_lon,y=new_lat,fill=prop_drop))+
  scale_fill_gradientn(colours = my_colors,limits = c(0, 100)) +  # fixes max color to value 100
  theme_classic()

## 3.3. total dropped catch per cell
catch_drop_tot <- spatial_ext_tot %>%
  left_join(catch_drop,by=c("new_lat","new_lon","fao_name","f_gear_code")) %>%
  group_by(new_lat,new_lon) %>%
  summarize(tot_reported=sum(all_catches_gear_country,na.rm=T),
            catch_drop=sum(catch_drop_final,na.rm=T)) %>%
  mutate(prop_drop=catch_drop/tot_reported*100) 

# 0 duplication of coordinates, good
#which(duplicated(catch_drop_tot[, c("new_lon", "new_lat")]))

ggplot()+
  geom_tile(data=catch_drop_tot, aes(x=new_lon,y=new_lat,fill=prop_drop))+
  scale_fill_gradientn(colours = my_colors,limits = c(0, 100)) +  # fixes max color to value 100
  theme_classic()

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

## list of species 'meaningfully' dropped: > 1 ton dropped 
species_drop_final <- rbind(farmed_species_drop_1,unfarmed_species_drop_1) %>%
  group_by(species_name,fao_name) %>%
  summarize(catch_drop=sum(catch_drop))

# sum(species_drop_final$catch_drop) # 9,550,026 OK

#write_csv(species_drop_final,
 #         "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_catch_drop_1_30March26.csv")

## list of species x gear (needed for ghg calculations)
species_gear_drop_final <- rbind(farmed_species_drop_1,unfarmed_species_drop_1)

#write_csv(species_gear_drop_final,
 #        "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_gear_catch_drop_1_30March26.csv")


## list of species x gear x cell
#write_csv(catch_drop,
 #         "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/spatial_catch_drop_1_30March26.csv")

#### -------- 3.2. Function to choose target level ------------ ####
funk_catch_drop <- function(cell_drop_df,catch_data,spatial_ext_benthic, spatial_ext_tot,target_value) {
  catch_drop_funk <- cell_drop_df %>%
    filter(target_level==as.numeric(target_value)) %>%
    dplyr::select(new_lat,new_lon,fao_name,f_gear_code,drop,target_level,
                  tot_reported_gear,tot_replaceable_gear,drop) %>%
    # initial catch dropped 
    # when cell x gear type is dropped, dropped catch = total farmable * proportion of the target
    mutate(catch_drop_init=case_when(drop=="yes" ~ tot_replaceable_gear*target_level,
                                     TRUE ~ 0)) %>%
    mutate(prop_drop_init=catch_drop_init/tot_reported_gear) %>%
    ## 3.1.2. when proportion of catch drop > 50%, all catches (even non farmable) are dropped 
    mutate(catch_drop_final=case_when(prop_drop_init>=0.5 ~ tot_reported_gear,
                                      TRUE ~ catch_drop_init),
           prop_drop_final=case_when(prop_drop_init>=0.5 ~ 1,
                                     TRUE ~ prop_drop_init))
  
  ## 3.2. drop in benthic catches
  catch_drop_benthic <- spatial_ext_benthic %>%
    left_join(catch_drop_funk,by=c("new_lat","new_lon","fao_name","f_gear_code")) %>%
    group_by(new_lat,new_lon) %>%
    summarize(tot_reported_benthic=sum(tot_reported_cell,na.rm=T),
              catch_drop=sum(catch_drop_final,na.rm=T)) %>%
    mutate(prop_drop=catch_drop/tot_reported_benthic*100) 
  
  ## 3.3. drop in total catches
  catch_drop_tot_funk <- spatial_ext_tot %>%
    left_join(catch_drop_funk,by=c("new_lat","new_lon","fao_name","f_gear_code"))%>%
    group_by(new_lat,new_lon) %>%
    summarize(tot_reported=sum(tot_reported_cell,na.rm=T),
              catch_drop=sum(catch_drop_final,na.rm=T)) %>%
    mutate(prop_drop=catch_drop/tot_reported*100) 
  
  ## 3.4. catch drops by species and country
  species_drop <- catch_data_filtered %>%
    left_join(catch_drop_funk, by=c("new_lat","new_lon","f_gear_code","fao_name"))
  
  farmed_species_drop <- species_drop %>%
    filter(species_name %in% aqua_prod$scientific_name) %>%
    mutate(species_drop=reported_ind*prop_drop_final) %>%
    group_by(species_name,fao_name) %>%
    summarize(catch_drop=sum(species_drop))
  
  unfarmed_species_drop <- species_drop %>%
    filter(!species_name %in% aqua_prod$scientific_name) %>%
    # unfarmed species are only dropped when the catch dropped is larger than half
    filter(prop_drop_init>=0.5) %>%
    group_by(species_name,fao_name) %>%
    summarize(catch_drop=sum(reported_ind)) %>% # 5461 spp because of disaggregation proces...
    filter(catch_drop>1) # 2946 species when filtering out neglectable amounts
  
  species_drop_final <- rbind(farmed_species_drop,unfarmed_species_drop)
  
  drops <- list(catch_drop_benthic,catch_drop_tot_funk, species_drop_final)
  return(drops)
}

## Checking that function gives same results as manually computed target level 1 - OK 
#test_drops_1 <- funk_catch_drop(cell_drop_df, catch_data_filtered,spatial_ext_benthic,
 #                               spatial_ext_tot, 1)
#test_drop_1 <- test_drops_1[[3]]


#### -------- 3.3. 50% replacement ------------ ####



drops_0.5 <- funk_catch_drop(cell_drop_df, catch_data_filtered,spatial_ext_benthic,
                             spatial_ext_tot, 0.5)

species_drop_0.5 <- drops_0.5[[3]]
#write_csv(species_drop_final,
 #         "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_catch_drop_0.5")

  
## map representation: benthic
catch_drop_benthic_0.5 <- drops_0.5[[1]]
ggplot()+
  geom_raster(data=catch_drop_benthic_0.5, aes(x=new_lon,y=new_lat,fill=prop_drop))+
  scale_fill_gradientn(colours = my_colors,limits = c(0, 100)) +  # fixes max color to value 100
  theme_classic()
    
## map representation: total
catch_drop_tot_0.5 <- drops_0.5[[2]]
ggplot()+
  geom_raster(data=catch_drop_tot_0.5, aes(x=new_lon,y=new_lat,fill=prop_drop))+
  scale_fill_gradientn(colours = my_colors,limits = c(0, 100)) +  # fixes max color to value 100
  theme_classic()

#### -------- 3.4. 10% replacement ------------ ####
drops_0.1 <- funk_catch_drop(cell_drop_df,catch_data_filtered, spatial_ext_benthic, spatial_ext_tot, 0.1)
species_drop_0.1 <- drops_0.1[[3]]
#write_csv(species_drop_0.1,
 #        "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_catch_drop_0.1")


## map representation: benthic
catch_drop_benthic_0.1 <- drops_0.1[[1]]
ggplot()+
  geom_raster(data=catch_drop_benthic_0.1, aes(x=new_lon,y=new_lat,fill=prop_drop))+
  scale_fill_gradientn(colours = my_colors,limits = c(0, 100)) +  # fixes max color to value 100
  theme_classic()

## map representation: total
catch_drop_tot_0.1 <- drops_0.1[[2]]
ggplot()+
  geom_raster(data=catch_drop_tot_0.1, aes(x=new_lon,y=new_lat,fill=prop_drop))+
  scale_fill_gradientn(colours = my_colors,limits = c(0, 100)) +  # fixes max color to value 100
  theme_classic()



#### -------- 3.5. Other levels, just species drop ----------------
catch_drop_levels <- list()
total_drops <- data_frame(target=1:10/10,total_drop=c())

for(k in 1:10){
  target <- k/10
  drops <- funk_catch_drop(cell_drop_df,catch_data_filtered, spatial_ext_benthic, spatial_ext_tot, target)
  catch_drop_levels[[paste("target_",target)]] <- drops
  species_drop <- drops[[3]]
  #write_csv(species_drop,
   #      paste("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_catch_drop_",target))
  
  total_drop <- species_drop %>%
    dplyr::pull(catch_drop) %>%
    sum(.)
  total_drops$total_drop[k] <- total_drop
}

ggplot(total_drops)+
  geom_point(aes(x=target, y=total_drop))+
  labs(x="replacement level", y="drop in catch (tonnes)")+
  theme_classic()



