'Goal: shrinking the fisheries areas by iteratively dropping out the least productive cells-------
#------Procedure is to: 
# 1) Load catch (effort) data and country-specific AQ targets
#1b) Calculate targets from 1-100% of total catches 
# 2) Order catch cells by catch and sum up cumulative catch data 
# 3) Calculate the target to be met by each gear type 
# 4) Drop cells until the catch reduction target is met 

Edits May 4th:
(i) pagrus auratus fix
(ii) filtering farmable catch based on the farmable species list saved in Replaceability Analyses
      instead of redoing the process in the file
(iii) calculating cell areas based on the areas in the cells file from Watson '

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
         reported_ind=reported_ind/3) %>%
  group_by(new_lat,new_lon,fao_name,f_gear_code,species_name,genus) %>%
  summarize(reported_ind=sum(reported_ind,na.rm=T),
            discards_ind=sum(discards_ind,na.rm=T)) %>%
  filter(reported_ind!=0)

# sum(catch_disag_df$reported_ind) 70,558,708

# nrow(catch_disag_df %>% ungroup() %>% distinct(new_lat,new_lon)) # 73,337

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

farmable_species <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/results/1-Replaceability/fish_and_farmed_sp_4May26.csv")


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
  filter(!genus %in% forage_spp) %>%# sum(catch_data_filtered$reported_ind): 53,891,545
  group_by(new_lat,new_lon,fao_name,f_gear_code) %>%
  summarize(reported_ind=sum(reported_ind,na.rm=T))

catch_wo_forage_sp <- catch_disag_df %>% # 70,558,708
  filter(!species_name %in% forage_spp) %>% # sum(catch_data_filtered$reported_ind): 53,917,747
  filter(!genus %in% forage_spp) %>%# sum(catch_data_filtered$reported_ind): 53,891,545
  group_by(new_lat,new_lon,fao_name,f_gear_code,species_name) %>%
  summarize(reported_ind=sum(reported_ind,na.rm=T))

# 23% catches
# (sum(catch_disag_df$reported_ind)-sum(catch_wo_forage $reported_ind))/sum(catch_disag_df$reported_ind)*100 

catch_forage <- catch_disag_df %>% # sum(catch_forage$catch_ton): 16,664,245
  filter(genus %in% forage_spp) %>%
  group_by(species_name) %>%
  summarize(catch_ton=sum(reported_ind))

catch_forage_map <- catch_disag_df %>% # sum(catch_forage$catch_ton): 16,664,245
  filter(genus %in% forage_spp) %>%
  group_by(new_lat,new_lon) %>%
  summarize(catch_ton=sum(reported_ind))%>%
  filter(catch_ton>1)

vir_colors <- rev(viridis(100))
my_colors <- c("white", vir_colors)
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

ext <- ext(min(catch_disag_df$new_lon,na.rm = T),
           max(catch_disag_df$new_lon,na.rm = T),
           min(catch_disag_df$new_lat,na.rm = T),
           max(catch_disag_df$new_lat,na.rm = T))

r_template_0.5 <- rast(ext, resolution=0.5, crs="EPSG:4326")

#### --------------- 1. Calculating countries targets - OUTPUTS SAVED --------####
#### 1.1. Total catch reduction targets 
targets <-  catch_wo_forage %>%
  group_by(fao_name,species_name) %>%
  summarise(reported_ind = sum(reported_ind, na.rm=T)) %>% 
  # 1. identify part of the catch that is farmable
  filter(species_name %in% farmable_species$species_name) %>%
  #2. compute countries' total
  group_by(fao_name) %>%
  summarise(tot_target = sum(reported_ind, na.rm = TRUE))

sum(targets$tot_target) # 9,124,269 OK

#### 1.2. Catch reduction targets per gear types 
gear_target <-  catch_wo_forage  %>%
  # 1. identify part of the catch that is farmable
  group_by(fao_name,species_name,f_gear_code) %>%
  summarise(reported_ind = sum(reported_ind, na.rm=T)) %>% 
  filter(species_name %in% farmable_species$species_name) %>%
  #2. compute gears' total
  group_by(fao_name,f_gear_code) %>%
  summarise(gear_country_target = sum(reported_ind, na.rm = TRUE)) %>% # gear catch of all farmed spp by country
  left_join(targets, by=c("fao_name"))

sum(gear_target$gear_country_target) # 9,124,269 OK

#### --------------- 2. Identifying cells to drop - OUTPUTS SAVED ------------ ####
#### 2.1. Order catch cells by catch effort and compute cumulative catch ####
### 2.1.1. Total replaceable catch per cell, country, gear type 
yield_cell_replaceable <-  catch_wo_forage %>% 
  filter(species_name %in% farmable_species$species_name) %>%
  group_by(new_lat,new_lon,fao_name,f_gear_code) %>%
  summarise(tot_replaceable_gear = sum(reported_ind,na.rm = TRUE))

# sum(yield_cell_replaceable$tot_replaceable_gear) # 9,124,269 farmable tons of catch, OK

### 2.1.2. Ordering per total (farmable + non farmable sp) catch per unit area
yield_cell_tot <- catch_disag_df %>% 
  # 1. calculate catch per unit area (cpua) per country, gear type, and cell 
  # cpua calculated across ALL species, not just farmable
  group_by(new_lat,new_lon,fao_name,f_gear_code) %>%
  summarise(tot_reported_gear = sum(reported_ind, na.rm=T)) %>%
  
  # allocate the cell areas of the new coordinate to normalize catch per area after reallocation
  left_join(cell_id_w %>% mutate(lon_centre=lon_centre+0.25,
                                 lat_centre=lat_centre+0.25),
            by=c("new_lon"="lon_centre","new_lat"="lat_centre")) %>%

  mutate(cpua=tot_reported_gear/ocean_areasqkm) %>%
  #2. join with replaceable values table to calculate cumulative catches
  left_join(yield_cell_replaceable,by=c("new_lat","new_lon","fao_name","f_gear_code")) %>%
  
  #3. when no associated value of replaceable catch, means no replaceable catch
  mutate(tot_replaceable_gear=case_when(is.na(tot_replaceable_gear) ~ 0,
                                        TRUE ~ tot_replaceable_gear)) %>% 
  group_by(fao_name,f_gear_code) %>%
  arrange(cpua) %>%
  mutate(cum_catch=cumsum(tot_replaceable_gear),
         cpua_ID=1:n()) %>%
  ungroup()

sum(yield_cell_tot$tot_replaceable_gear) # 9,124,269 OK
nrow(yield_cell_tot %>% distinct(new_lat,new_lon))
# checking that replaceable catch is always smaller than reported catch >> OK 
# which(yield_cell_tot$tot_replaceable_gear>yield_cell_tot$tot_reported_gear)

## total area with fishing activities
yield_cell_tot %>% distinct(new_lat,new_lon,ocean_areasqkm) %>% 
       pull(ocean_areasqkm) %>% sum(na.rm=T) # 190,307,975

catch_disag_df %>% distinct(new_lat,new_lon,ocean_areasqkm) %>% 
  pull(ocean_areasqkm) %>% sum(na.rm=T) #242,067,990

nrow(yield_cell_tot %>% distinct(new_lat,new_lon)) # 73,337 cells
nrow(yield_cell_tot %>% distinct(new_lat,new_lon,ocean_areasqkm))

## total area with reduction in fishing activities
yield_cell_tot %>% filter(tot_replaceable_gear>0) %>%
  distinct(new_lat,new_lon,ocean_areasqkm) %>% 
  pull(ocean_areasqkm) %>% sum(na.rm=T) # 185,972,210

nrow(yield_cell_tot %>% filter(tot_replaceable_gear>0) %>% distinct(new_lat,new_lon)) #70,731

## proportion with reduction in fishing area
(yield_cell_tot %>% filter(tot_replaceable_gear>0) %>%
  distinct(new_lat,new_lon,ocean_areasqkm) %>% 
  pull(ocean_areasqkm) %>% sum(na.rm=T)) / 
(yield_cell_tot %>% distinct(new_lat,new_lon,ocean_areasqkm) %>% 
  pull(ocean_areasqkm) %>% sum(na.rm=T)) # 98%
  
nrow(yield_cell_tot %>% filter(tot_replaceable_gear>0) %>% distinct(new_lat,new_lon)) /
  nrow(yield_cell_tot %>% distinct(new_lat,new_lon)) # 96%

write_csv(yield_cell_tot,"/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/cells_gear_country_farmable_catch_4May26.csv")


#### ------------- 3. Calculating catch reductions --------------------- ####
## 3.1. for each cell, country, gear type: 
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
cell_drop_df <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/cells_gear_country_farmable_catch_4May26.csv")
sum(cell_drop_df$tot_replaceable_gear) # 9,124,269 OK

catch_drop <- cell_drop_df %>%
              dplyr::select(new_lat,new_lon,fao_name,f_gear_code,
                            tot_reported_gear,tot_replaceable_gear,ocean_areasqkm) %>%
  left_join(catch_wo_forage %>%
              rename(tot_reported_gear_wo_forage=reported_ind), by=c("new_lat","new_lon","fao_name","f_gear_code")) %>%
  mutate(tot_reported_gear_wo_forage=case_when(is.na(tot_reported_gear_wo_forage)~0,
                                               TRUE ~ tot_reported_gear_wo_forage)) %>%
  # initial catch dropped 
  # when proportion of initial catch drop = initial catch drop/total catches
  rename(catch_drop_init=tot_replaceable_gear) %>%
  mutate(prop_drop_init=catch_drop_init/tot_reported_gear) %>%
  ## 3.1.2. when proportion of catch drop > 50%, all catches except forage fish are dropped 
  mutate(catch_drop_final=case_when(prop_drop_init>=0.5 ~ tot_reported_gear_wo_forage,
                                    TRUE ~ catch_drop_init),
         prop_drop_final=catch_drop_final/tot_reported_gear)

# sum(catch_drop$catch_drop_init) # 9,124,269 initial catch drop
# sum(catch_drop$catch_drop_final) # 9,937,731 final catch drop
sum(catch_drop$catch_drop_final)-sum(catch_drop$catch_drop_init) # 813,462 diff between the two

nrow(catch_drop %>% distinct(new_lat,new_lon))
nrow(catch_drop %>% distinct(new_lat,new_lon,ocean_areasqkm))
nrow(cell_drop_df %>% distinct(new_lat,new_lon,ocean_areasqkm))

#write.csv(catch_drop,
 # "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/prop_drop_cell_4May26.csv")

## 3.2. drop in benthic gear 
catch_drop_benthic <- catch_drop %>%
  filter(f_gear_code %in% 4:6) %>%
  group_by(new_lat,new_lon) %>%
  summarize(tot_reported_benthic=sum(tot_reported_gear,na.rm=T),
            catch_drop=sum(catch_drop_final,na.rm=T)) %>%
  mutate(prop_drop=catch_drop/tot_reported_benthic*100) 

sum(catch_drop_benthic$catch_drop)/sum(catch_drop_benthic$tot_reported_benthic)*100 # 15 %

## map representation
my_colors <- c("lightgrey", vir_colors)

ggplot()+
  geom_tile(data=catch_drop_benthic, aes(x=new_lon,y=new_lat,fill=prop_drop))+
  scale_fill_gradientn(colours = my_colors,limits = c(0, 100)) +  # fixes max color to value 100
  theme_classic()

## 3.3. total dropped catch per cell
catch_drop_tot <- catch_drop %>%
  group_by(new_lat,new_lon,ocean_areasqkm) %>%
  summarize(tot_reported=sum(tot_reported_gear,na.rm=T),
            catch_drop=sum(catch_drop_final,na.rm=T)) %>%
  mutate(prop_drop=catch_drop/tot_reported*100) 


nrow(catch_drop_tot %>% distinct(new_lat,new_lon))
nrow(catch_drop_tot %>% distinct(new_lat,new_lon,ocean_areasqkm))
#which(duplicated(catch_drop_tot[, c("new_lon", "new_lat")])) # 0 duplication of coordinates, good
# sum(catch_drop_tot$catch_drop) #10,168,303 OK

catch_drop_tot %>% ungroup() %>% filter(prop_drop>50) %>% distinct(new_lat,new_lon,ocean_areasqkm) %>%
  pull(ocean_areasqkm) %>% sum(na.rm=T) #181,843,004

catch_drop_tot %>% ungroup() %>%  filter(prop_drop>50) %>% distinct(new_lat,new_lon,ocean_areasqkm) %>%
  pull(ocean_areasqkm) %>% sum(na.rm=T) / 
  (catch_drop_tot %>% ungroup() %>% distinct(new_lat,new_lon,ocean_areasqkm) %>%
     pull(ocean_areasqkm) %>% sum(na.rm=T)) # 25 %

nrow(catch_drop_tot %>% ungroup() %>%  filter(prop_drop>50) %>% distinct(new_lat,new_lon,ocean_areasqkm)) / 
nrow(catch_drop_tot %>% ungroup() %>% distinct(new_lat,new_lon,ocean_areasqkm)) # 25 %

catch_drop_tot %>% ungroup() %>%  filter(prop_drop>99) %>% distinct(new_lat,new_lon,ocean_areasqkm) %>%
  pull(ocean_areasqkm) %>% sum(na.rm=T) / 
  (catch_drop_tot %>% ungroup() %>% distinct(new_lat,new_lon,ocean_areasqkm) %>%
     pull(ocean_areasqkm) %>% sum(na.rm=T)) # 2.7 %

nrow(catch_drop_tot %>% ungroup() %>%  filter(prop_drop>1) %>% distinct(new_lat,new_lon,ocean_areasqkm)) / 
  nrow(catch_drop_tot %>% ungroup() %>% distinct(new_lat,new_lon,ocean_areasqkm)) # 92 %

nrow(catch_drop_tot %>% ungroup() %>%  filter(prop_drop>99) %>% distinct(new_lat,new_lon,ocean_areasqkm)) / 
nrow(catch_drop_tot %>% ungroup() %>% distinct(new_lat,new_lon,ocean_areasqkm)) # 3 %

ggplot()+
  geom_tile(data=catch_drop_tot, aes(x=new_lon,y=new_lat,fill=prop_drop))+
  scale_fill_gradientn(colours = my_colors,limits = c(0, 100)) +  # fixes max color to value 100
  theme_classic()

#### 3.4. Summing catch drop per species  ####
'join the dataset of catch drop to the dataset of all catches using coordinates'
species_drop <- catch_wo_forage_sp %>%
  group_by(new_lat,new_lon,f_gear_code,fao_name,species_name) %>%
  summarize(tot_catch=sum(reported_ind, na.rm=T)) %>%
  inner_join(catch_drop, by=c("new_lat","new_lon","f_gear_code","fao_name"))

'all species that can be farmed are fully dropped'
farmed_species_drop <- species_drop %>%
  filter(species_name %in% farmable_species$species_name) %>%
  group_by(species_name,f_gear_code,fao_name) %>%
  summarize(catch_drop=sum(tot_catch,na.rm=T))
#sum(farmed_species_drop$catch_drop) # 9,124,269

'for species that cannot be farmed, catch drop only in cells with full drops'
unfarmed_species_drop <- species_drop %>%
  filter(!species_name %in% farmable_species$species_name) %>%
  filter(prop_drop_init>0.5) %>% # only cells with > 50% also drop non-farmed species
  group_by(species_name,f_gear_code,fao_name) %>%
  summarize(catch_drop=sum(tot_catch,na.rm=T))# 5461 spp because of disaggregation proces...
#sum(unfarmed_species_drop$catch_drop) # 809,205

## list of species 'meaningfully' dropped: > 1 ton dropped 
species_drop_final <- rbind(farmed_species_drop,unfarmed_species_drop) %>%
  group_by(species_name,fao_name) %>%
  summarize(catch_drop=sum(catch_drop))

# sum(species_drop_final$catch_drop) # 9,933,475 OK

#write_csv(species_drop_final,
 #         "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_catch_drop_4May26.csv")

## list of species x gear (needed for ghg calculations)
species_gear_drop_final <- rbind(farmed_species_drop,unfarmed_species_drop)

#write_csv(species_gear_drop_final,
 #        "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_gear_catch_drop_4May26.csv")


## list of species x gear x cell
#write_csv(catch_drop,
 #         "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/spatial_catch_drop_4May26.csv")

#### -------- 4. Function to choose target level (NOT USED ANYMORE) ------------ ####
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
