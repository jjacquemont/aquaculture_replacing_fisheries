' Compared to v1:
- added values of uncertainty estimates, based on propagation of area uncertainty
- updated the files used for catch drop based on the newest versions (30 March 26)
- re-adjusted production per farm in the locations assigned 
- only plotting impacts from increases in mariculture production '

library(data.table)
library(janitor)
library(tidyverse)
library(raster)
library(RColorBrewer)
library(furrr)
library(rnaturalearth)

#### 0. Downloads ####
# -------- ocean rasters ---------
## ocean cell rasters
equal_area_raster <- raster("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/ocean_raster/ea_cell_id_rast.tif") #cell ids for gall peters
ocean_area_raster <- raster("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/ocean_raster/ocean_area_rast.tif") # has representative cell areas in equal area projection
watson_reprojected_id <- raster("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/ocean_raster/watson_cell_id_rast.tif") #useful for cell id's in reprojected data from WGS84 to equal area 

plot(ocean_area_raster)
unique(raster::values(ocean_area_raster))

# -------- habitat layers ---------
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

# -------- aquaculture parameters ---------
tonnage_per_farms <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/aquaculture/Aquaculture_Clawson_22/tonnage_per_farm_category.csv")%>%
  dplyr::select(area_impact_ratio,species_group)

nutrient_per_farms <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/mariculture_nutrients.csv",
                               skip=1) 

farm_locations <- 
  readRDS("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/all_farms_1_16Dec25.rds")  %>%
  # add continent info
  mutate(continent = countrycode(sourcevar = iso3c, origin = "iso3c", destination = "continent"),
         species_group= case_when(species_group=="Bluefin tuna"~"Tunas",
                          species_group=="General marine fish"~"Marine fishes",
                          species_group=="Non-shrimp crustaceans"~"Crustaceans",
                          species_group=="Shrimps and prawns"~"Shrimps",
                          species_group=="Unfed or algae fed bivalve molluscs"~"Bivalves",
                          species_group=="Salmonidae fish"~"Salmonids"))

farm_habitat <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/mariculture_habitat.csv",
                         skip=1) 

mariculture_vuln <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/mariculture_vuln.csv",
                             skip=1) 

habitat_vuln <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/habitat_vuln.csv")%>%
  # rescale from 0 to 4 to 0 to 1
  mutate(across(where(is.numeric), ~ . / 4))

##  yields by seafood categories
farm_yields <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/farm_yields_30March26.csv")


# -------- catch drop -------

#### 1. Rebalancing production per farm ####

country_totals <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/farm_categories_6May26.csv")  %>%
  left_join(read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/country_codes/watson_country_to_code.csv") %>%
              dplyr::select(watson_name,iso3c=group_with),
            by=c("fao_name"="watson_name")) %>%
  group_by(iso3c,mapping_cat) %>%
  summarize(catch_drop=sum(tot_drop))

new_farms <- farm_locations %>%
  dplyr::select(-tonnes_per_farm) %>%
  filter(data_source=="this_study") %>%
  group_by(iso3c, species_group) %>%
  mutate(farm_nb=n()) %>%
  ungroup() %>%
  left_join(country_totals, by=c("iso3c","species_group"="mapping_cat")) %>%
  mutate(farm_prod=catch_drop/farm_nb)

setdiff(country_totals$iso3c,new_farms$iso3c)

sum(new_farms$farm_prod,na.rm=T) # 9,781,488 - OK
sum(country_totals$catch_drop,na.rm=T) # 9,933,475 - OK

#### 1. Habitat disturbance ####
#### 1.1. Computing impacts scores ####
#### STEPS
# 1. assign tropical vs. temperate climate to each farm point
# 2. calculate total area impacted by each farm 
# 3. assign habitats to each farm category x climate
# 4. multiply by vulnerability score to obtain impact 
# 5. calculate total impact before and after expansion 
    # to obtain values of increases in impacts 

# --------- 1. calculate total area of farms by climate ------
farm_area <- new_farms %>%
  mutate(lat=st_coordinates(.)[, 2]) %>%
  as.tibble() %>%
  mutate(climate=case_when(lat>33 ~ "temperate",
                           lat< -33 ~ "temperate",
                           TRUE ~ "tropical")) %>%
  group_by(climate,species_group) %>%
  summarize(nb_farms=n(), farmed_tons=sum(farm_prod,na.rm=T)) %>%
  
    # yield values are in tons / ha / year
  left_join(farm_yields,by=c("species_group"="category")) %>%
  mutate(area_ha_median=farmed_tons/median,
         area_ha_q25=farmed_tons/q75,
         area_ha_q75=farmed_tons/q25)

sum(farm_area$area_ha_median) #657,431.9 ha = 6,500 km2 OK!
# farm_area$area_ha_median > farm_area$area_ha_q25 TRUE
# farm_area$area_ha_median < farm_area$area_ha_q75 TRUE

# --------- 2. calculate habitat exposure --------------------
habitat_exposure_median <- farm_habitat %>%
  left_join(farm_area %>% dplyr::select(climate, species_group, area_ha_median, area_ha_q25, area_ha_q75),
            by=c("climate","species_group")) %>%
  left_join(tonnage_per_farms %>% dplyr::select(species_group,area_impact_ratio)) %>%

  mutate(across(3:22, ~ .x * area_ha_median *area_impact_ratio)) %>%
  group_by(species_group) %>%
  summarize(across(2:21, ~ sum(.x,na.rm=T))) %>%
  ungroup()

sum(habitat_exposure_median[,-1]) # 1,262,293 ha : about double * 1.2 than area, because pelagic + benthic ecosystems

habitat_exposure_q25 <- farm_habitat %>%
  left_join(farm_area %>% dplyr::select(climate, species_group, area_ha_median,area_ha_q25, area_ha_q75),
            by=c("climate","species_group")) %>%
  left_join(tonnage_per_farms %>% dplyr::select(species_group,area_impact_ratio)) %>%

  mutate(across(3:22, ~ .x * area_ha_q25*area_impact_ratio)) %>%
  group_by(species_group) %>%
  summarize(across(2:21, ~ sum(.x,na.rm=T))) %>%
  ungroup()

sum(habitat_exposure_q25[,-1]) 

habitat_exposure_q75 <- farm_habitat %>%
  left_join(farm_area %>% dplyr::select(climate, species_group,  area_ha_median,area_ha_q25, area_ha_q75),
            by=c("climate","species_group")) %>%
  left_join(tonnage_per_farms %>% dplyr::select(species_group,area_impact_ratio)) %>%

  mutate(across(3:22, ~ .x * area_ha_q75*area_impact_ratio)) %>%
  group_by(species_group) %>%
  summarize(across(2:21, ~ sum(.x,na.rm=T))) %>%
  ungroup()

sum(habitat_exposure_q75[,-1]) 

# habitat_exposure_q25 <= habitat_exposure_median TRUE

# --------- 3. calculate impact to habitats  --------------------
' impact = habitat exposure * habitat vulnerability '

habitat_impact_median <- mariculture_vuln %>%
  # makes sure that the order of tables we are multiplying is the same
  left_join(habitat_exposure_median, 
            by=c("species_group"),suffix = c("_vuln","_exp")) %>%
  # multiply vulnerability scores with habitat exposure
  mutate(across(ends_with("_vuln"),
                ~ .x * get(sub("_vuln","_exp",cur_column())),
                .names="{sub('_vuln','_impact',.col)}")) %>%
  # remove vulnerability and exposure columns
  dplyr::select(species_group,ends_with("impact")) 

sum(habitat_impact_median[,-1]) # in ha equivalent: 536,922

habitat_impact_q25 <- mariculture_vuln %>%
  # makes sure that the order of tables we are multiplying is the same
  left_join(habitat_exposure_q25, 
            by=c("species_group"),suffix = c("_vuln","_exp")) %>%
  # multiply vulnerability scores with habitat exposure
  mutate(across(ends_with("_vuln"),
                ~ .x * get(sub("_vuln","_exp",cur_column())),
                .names="{sub('_vuln','_impact',.col)}"))%>%
  # remove vulnerability and exposure columns
  dplyr::select(species_group,ends_with("impact"))

habitat_impact_q75 <- mariculture_vuln %>%
  # makes sure that the order of tables we are multiplying is the same
  left_join(habitat_exposure_q75, 
            by=c("species_group"),suffix = c("_vuln","_exp")) %>%
  # multiply vulnerability scores with habitat exposure
  mutate(across(ends_with("_vuln"),
                ~ .x * get(sub("_vuln","_exp",cur_column())),
                .names="{sub('_vuln','_impact',.col)}"))%>%
  # remove vulnerability and exposure columns
  dplyr::select(species_group,ends_with("impact"))

#### 4. Figures ####
#-------- data prep -----------------
levels_mariculture <- c("Tunas","Marine fishes","Salmonids",
                        "Bivalves", "Crustaceans","Shrimps")

levels_habitat <- c("pelagic","pelagic deep","shallow soft","soft shelf","hard shelf","soft slope","hard slope","susp feeder reef","soft deep","hard deep","rocky reef",      
                    "rocky intertidal","intertidal mud","beach","coral","seamounts",     
                    "kelp forest","seagrass","salt marsh","mangroves")


habitat_impact_low <- habitat_impact_q25 %>%
  rename_with(~ sub("_impact", "", .x), ends_with("_impact")) %>%
  pivot_longer(-species_group,
               names_to = "habitat",
               values_to = "score") %>%
  group_by(habitat) %>%
  mutate(score_hab_low=sum(score,na.rm=T)) %>%
  ungroup()

habitat_impact_high <- habitat_impact_q75 %>%
  rename_with(~ sub("_impact", "", .x), ends_with("_impact")) %>%
  pivot_longer(-species_group,
               names_to = "habitat",
               values_to = "score") %>%
  group_by(habitat) %>%
  mutate(score_hab_high=sum(score,na.rm=T)) %>%
  ungroup()

habitat_impact_graph <- habitat_impact_median %>%
  rename_with(~ sub("_impact", "", .x), ends_with("_impact")) %>%
  pivot_longer(-species_group,
               names_to = "habitat",
               values_to = "score_med") %>%
  group_by(habitat) %>%
  mutate(score_hab_med=sum(score_med,na.rm=T))%>%
  ungroup() %>%
  left_join(habitat_impact_high %>%
              rename(score_high=score),
            by=c("species_group","habitat")) %>%
  left_join(habitat_impact_low %>%
              rename(score_low=score),
            by=c("species_group","habitat"))%>%
    mutate(habitat=gsub("_", " ", habitat),
           habitat=factor(habitat,levels=levels_habitat),
           species_group=factor(species_group,levels=levels_mariculture)) %>%
  group_by(species_group) %>%
  mutate(score_sp_low=sum(score_low), score_sp_high=sum(score_high)) %>%
  ungroup()

sum(habitat_impact_graph$score_med) #536, 922.4 OK

habitat_impact_graph_summary <- habitat_impact_graph %>%
  group_by(species_group) %>%
  summarize(score_med=sum(score_med,na.rm=T),
            score_high=sum(score_high,na.rm=T),
            score_low=sum(score_low,na.rm=T)) %>%
  mutate(tot_score_high=sum(score_high,na.rm=T),
         tot_score_low=sum(score_low,na.rm=T))

## --------- total disruption: barplot by habitat -----------
mariculture_disruption_habitats <- ggplot(habitat_impact_graph, aes(x = score, y = habitat, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.9) +
  geom_errorbar(aes(xmax = score_hab_low, xmin = score_hab_high,y=habitat),
                width=0.1,linewidth = 0.3)+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_minimal() +
  coord_trans(x = "sqrt")+
  scale_x_continuous(breaks=c(0,1000,4000,6000),limits = c(0,6000))+
  labs(x = "km2 eq", y = "",fill = "") 

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_disruption_habitats_16April26.png", 
       plot = mariculture_disruption_habitats,
       width = 5, height = 5, units = "in", dpi = 300)


## --------- total disruption: barplot by species group -----------
ggplot(habitat_impact_graph, aes(x = score, y = species_group, fill = habitat)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.6) +
  geom_errorbar(aes(xmax = score_sp_low, xmin = score_sp_high),
                width=0.1,linewidth = 0.3)+
  scale_fill_viridis_d()+                      
  theme_minimal() +
  coord_trans(x = "sqrt")+
  labs(x = "habitat impact score", y = "",fill = "habitat") 


## --------- total disruption: summary stacked barplot -----------
mariculture_disruption_stacked <- ggplot(habitat_impact_graph_summary, aes(y = 1, x = score_median, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,orientation = "y") +
  geom_errorbar(aes(xmax = tot_score_low, xmin = tot_score_high),
                width=0.1,linewidth = 0.3)+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  theme(axis.line.x = element_blank(),
        theme(text = element_text(family = "Arial"))) +
  #coord_flip()+
  coord_trans(x = "sqrt")+
  scale_x_continuous(breaks=c(0,5000,10000,15000),limits = c(0,15000))+
  labs(x = "km2 eq", y = "",fill = "") 

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_disruption_stacked_16April26.png", 
       plot = mariculture_disruption_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)



## --------- disruption per tonne: barplot by habitat -----------
seafood_drop <- new_farms %>%
  group_by(species_group) %>%
  summarize(catch_drop=sum(farm_prod,na.rm=T))

habitat_pert_graph <- habitat_impact_graph %>%
  left_join(seafood_drop,by="species_group") %>%
  mutate(across(where(is.numeric) & !all_of("catch_drop"), ~ .x / catch_drop,
                .names = "{.col}_pert"),
         species_group=factor(species_group,levels=levels_mariculture)) %>%
 # group_by(habitat,species_group) %>%
  #mutate(score_high_pert=sum(score_high_pert,na.rm=T),
   #      score_low_pert=sum(score_low_pert,na.rm=T),
    #     score_med_pert=sum(score_med_pert,na.rm=T)) %>%
  group_by(habitat) %>%
  mutate(error_high_pert=sum(score_high_pert,na.rm=T),
         error_low_pert=sum(score_low_pert,na.rm=T)) %>%
  ungroup()

habitat_pert_graph_summary <- habitat_pert_graph %>%
  group_by(species_group) %>%
  summarize(score_median_pert=sum(score_med_pert,na.rm=T),
            score_high_pert=sum(score_high_pert,na.rm=T),
            score_low_pert=sum(score_low_pert,na.rm=T)) %>%
  mutate(tot_score_high_pert=sum(score_high_pert,na.rm=T),
         tot_score_low_pert=sum(score_low_pert,na.rm=T))

fig5A_farms <- ggplot(habitat_pert_graph, aes(x = score_med_pert, y = habitat, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.9) +
  geom_errorbar(aes(xmax = error_high_pert, xmin = error_low_pert,y=habitat),
                width=0.1,linewidth = 0.3,position="identity")+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  theme(axis.line.x = element_blank())+
  #coord_trans(x = "sqrt")+
  labs(x = "habitat impact per tonne farmed", y = "",fill = "mariculture category") 
mariculture_pert_habitats 

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/fig5A_farms_28May26.png", 
       plot = fig5A_farms,
       width = 5, height = 5, units = "in", dpi = 300)


mariculture_pert_habitat_stacked <- ggplot(habitat_pert_graph_summary, aes(y = 1, x = score_median_pert, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,orientation = "y") +
  geom_errorbar(aes(xmax = tot_score_low_pert, xmin = tot_score_high_pert),
                width=0.1,linewidth = 0.3)+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  theme(axis.line.x = element_blank(), axis.ticks.y = element_blank(),
        axis.line.y = element_blank(), 
        axis.text.y  = element_blank())+
  #coord_flip()+
  #scale_x_continuous(limits=c(0,1),breaks=c(0,0.5,1))+
  labs(x = "habitat disruption (ha eq)", y = "",fill = "") 

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_pert_habitat_stacked_16April26.png", 
       plot = mariculture_pert_habitat_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)

#### 5. Save in master file of pressures ####

## by seafood group
summary_pressures <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv")

summary_habitat_farming <- habitat_impact_graph_summary %>%
  mutate(pressure="habitat", production="farming") %>%
  dplyr::select(pressure,seafood=species_group,production,mid=score_median,upper=score_high,lower=score_low)

summary_pressures <- rbind(summary_pressures,summary_habitat_farming) %>%
  distinct(pressure,seafood,production,mid,upper,lower)

# write_csv(summary_pressures,"/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv")

## by seafood group and habitats
summary_pressures_habitats <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures_habitats.csv") %>%
  rbind(habitat_impact_graph %>%
          mutate(pressure="habitat", production="farming") %>%
          dplyr::select(pressure,seafood=species_group,production,habitat,
                        mid=score, upper=score_high,lower=score_low)) %>%
  distinct(pressure,seafood,production,habitat,mid,upper,lower)

#write_csv(summary_pressures_habitats,
 #         "/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures_habitats.csv")


