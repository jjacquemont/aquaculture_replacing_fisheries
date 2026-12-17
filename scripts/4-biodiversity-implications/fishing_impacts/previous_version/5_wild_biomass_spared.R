# LEGACY stacked-plot workflow, kept so the previous total-pressure figures can be reproduced.
# The R1 per-tonne scripts are the parent files in fishing_impacts/. Do not write this output into pressure_per_tonne_R1.csv.

'The aim of this script is to calculate how much wild biomass is spared from
drops in industrial fisheries, from direct targets and from by-catch.'

#### 0. Downloads ####
## catch data
cell_id_w <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv") %>%
  janitor::clean_names()

w_country <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_country.csv") %>% 
  janitor::clean_names() 

coord_reallocation <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/fishing_reallocated_GFW_0.5_Nov26_R1.csv") %>%
  distinct(lon_centre.x,lat_centre,new_lat,new_lon,cell)

catch_disag_df <- read_csv(file.path("/home/shares/aquaculture/ARF/jacquemont_2025/generated_data/catches_disaggregated_Oct27_25.csv")) %>%
  filter(reported_ind!=0) %>%
  # from cell id to coordinates
  left_join(cell_id_w,by=c("loiczid"="cell")) %>% 
  left_join(w_country,by=c("c_number"="cnumber")) %>% 
  # from original to reallocated coordinates
  left_join(coord_reallocation, by=c("lat_centre","lon_centre"="lon_centre.x"))%>% 
  # modify species name mismatch
  mutate(species_name=str_replace_all(species_name, "_", " "),
         genus = sub(" .*", "", species_name),
         species_name=case_when(species_name=="pagrus auratus"~"chrysophrys auratus",
                                species_name=="thyrsites atun"~"leionura atun",
                                TRUE ~ species_name)) %>%
  
  # group by species, gear, and location
  group_by(new_lat,new_lon,f_gear_code,species_name,fao_name,genus) %>%
  
  # divide by 3 to get average values over 3 years of data.
  summarize(catch_ind=sum(reported_ind,na.rm=T)/3,
            discards_ind=sum(discards_ind,na.rm=T)/3)

# correspondence between fished species and mariculture categories
species_to_cat <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/fished_sp_to_mariculture_cat_4May26.csv")

# list of farmed species = species dropped 
farmed_spp <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/farmed_sp_2April26.csv")

# list of forage species
forage_spp <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/forage_spp_2April26.csv")


# ---------- dataset with amount of catch drop per cell, gear type, and species -----------
catch_drop_species <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_catch_drop_4May26.csv") %>%
  group_by(f_gear_code,new_lat,new_lon,species_name,prop_drop_final,fao_name) %>%
  summarize(catch_drop=sum(tot_catch,na.rm=T))

# sum(catch_drop_species$tot_catch) # 9,933,475 OK!!


# ------------- taxonomic data -------------------
source('/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/disaggregation_Casey/common_fxns.R')
source('/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/disaggregation_Casey/stressor_fxns.R')

# table assigning the genus, family, order, class, and phylum of each WorMS species
spp_taxa <- assemble_worms(aspect = 'short') 

#### 1. Spared biomass - direct targets ####
#### 1.1. Group by taxa and fishery categories ####
levels_mariculture <- c("By-catch","Tunas","Marine fishes","Salmonids",
                        "Bivalves", "Crustaceans","Shrimps")

spared_targets <- catch_drop_species %>%
  group_by(species_name,f_gear_code) %>%
  summarize(catch_drop=sum(catch_drop,na.rm=T)) %>%
  # get info on seafood category
  left_join(species_to_cat, by=c("species_name")) %>%
  # get info on taxonomic class
  left_join(spp_taxa, by=c("species_name"="species")) %>%
  group_by(class, mapping_cat,f_gear_code) %>%
  summarize(catch_drop=sum(catch_drop,na.rm=T)) %>%
  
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
    TRUE~"other"),
    
    # group fishing gears to categories used throughout study
    fishery=case_when(f_gear_code %in% c(2,10,12,14) ~ "pel_lb",
                          f_gear_code %in% c(3,8,13) ~ "pel_hb",
                          f_gear_code %in% c(6,5) ~ "dem_dest",
                          f_gear_code %in% c(4,9,11) ~ "dem_nd_hb",
                          f_gear_code == 1 ~ "dem_nd_lb")) %>%
  group_by(taxon,fishery,mapping_cat) %>%
  summarize(catch_drop=sum(catch_drop,na.rm=T))%>%
  mutate(mapping_cat=factor(mapping_cat, levels=levels_mariculture))

sum(spared_targets$catch_drop) # 9,933,475

#### 1.2. Figure - targeted sp ####
levels_fishery <- c("pel_lb","pel_hb","dem_nd_lb","dem_nd_hb","dem_dest")

levels_taxon=c("ray-finned fishes","crustaceans & arthropods", "bivalves",
               "cephalopods", "elasmobranch","molluscs","echinoderms", "other invertebrates",
               "other")

fishery_cat <- c("#deebf7","#9ecae1","#807dba","#08519c","#54278f")

spared_targets_fig <- spared_targets %>%
  mutate(fishery=factor(fishery,levels=levels_fishery)) %>%
  group_by(taxon) %>%
  mutate(catch_drop_tot=sum(catch_drop)) %>%
  arrange(desc(catch_drop)) %>%
  ungroup() %>%
  mutate(taxon=factor(taxon, levels=levels_taxon)) %>%
  filter(!is.na(mapping_cat))

ggplot(spared_targets_fig, aes(x = catch_drop, y = taxon, fill = fishery)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.01) +
  scale_fill_manual(values=fishery_cat)+
  theme_minimal() +
  scale_x_reverse()+
  labs(x = "biomass spared (tonnes)", y = "",fill = "fishing category")

# ------- figure by seafood category -----------
spared_targets_seafood <- spared_targets %>%
  group_by(taxon,mapping_cat) %>%
  summarize(catch_drop=sum(catch_drop, na.rm=T)) %>%
  mutate(taxon=factor(taxon, levels=rev(unique(spared_targets_fig$taxon))))%>%
  filter(!is.na(mapping_cat))

## by taxon
ggplot(spared_targets_seafood, aes(x = catch_drop/10^6, y = taxon, fill = mapping_cat)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1) +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_minimal() +
  scale_x_reverse()+
  labs(x = "biomass spared (million tonnes)", y = "",fill = "seafood group")


## stacked barplot
spared_targets_stacked <- spared_targets %>%
  group_by(mapping_cat) %>%
  summarize(catch_drop=sum(catch_drop, na.rm=T)) %>%
  filter(!is.na(mapping_cat))

fishery_targeted_biomass_stacked <- ggplot(spared_targets_stacked, aes(y = catch_drop/10^6, x = 1, fill = mapping_cat)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  coord_flip()+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  theme(axis.line.y = element_blank(), axis.ticks.y = element_blank(),
        axis.text.y  = element_blank())+
  scale_y_reverse()+
  labs(x = "biomass spared (million tonnes)", y = "",fill = "seafood group")

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/fishery_targeted_biomass_stacked.png", 
       plot = fishery_targeted_biomass_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)

# ------- figure by fishing gear -----------
fishery_cat <- c("#deebf7","#9ecae1","#807dba","#08519c","#54278f")

spared_targets_gears <- spared_targets %>%
  group_by(taxon,fishery) %>%
  summarize(catch_drop=sum(catch_drop, na.rm=T)) %>%
  mutate(taxon=factor(taxon, levels=rev(unique(spared_targets_fig$taxon))))

## by fishing gear
ggplot(spared_targets_gears, aes(x = catch_drop/10^6, y = taxon, fill = fishery)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1) +
  scale_fill_manual(values = fishery_cat)+
  theme_minimal() +
  scale_x_reverse()+
  labs(x = "biomass spared (million tonnes)", y = "",fill = "fishing gear")



#### 2. Spared biomass - by-catch ####
'Method:
- using disaggregated taxonomic catches and reallocated catches location;
- join with table specifying the % of catch drop per country, gear type, and location;
- drop the same proportion of by-catch, reported as "discards_ind" in Watson dataset.'

## data check: overall discard rates for industrial catches 
# sum(catch_disag_df$discards_ind)/sum(catch_disag_df$catch_ind)*100 # 18.4 %


bycatch_spared <- catch_drop_species %>% ungroup() %>%
  dplyr::select(-species_name) %>%
  distinct(f_gear_code,new_lat,new_lon,prop_drop_final,fao_name) %>%
  left_join(catch_disag_df %>% dplyr::select(f_gear_code,new_lat,new_lon,
                                             fao_name,discards_ind,species_name),
            by=c("f_gear_code","new_lat","new_lon","fao_name"))%>%
  # calculate bycatch drop per location, vessel flag, gear type, species
  mutate(bycatch_drop=discards_ind*prop_drop_final) %>%
  
  # group by species and gear type
  group_by(species_name,f_gear_code) %>%
  summarize(bycatch_drop=sum(bycatch_drop, na.rm=T)) %>%
  
  # group by taxon and fishing gear
  left_join(spp_taxa, by=c("species_name"="species")) %>%
  group_by(class,f_gear_code) %>%
  summarize(bycatch_drop=sum(bycatch_drop)) %>%
  
  mutate(taxon_group=case_when(
    class=="actinopterygii" ~ "ray-finned fishes",
    class %in% c("ascidiacea","maxillopoda") ~ "other invertebrates",
    class %in% c("asteroidea","echinoidea") ~ "echinoderms",
    class=="bivalvia" ~ "bivalves",
    class=="cephalopoda" ~ "cephalopods",
    class %in% c("elasmobranchii","holocephali") ~ "elasmobranch",
    class %in% c("gastropoda","holothuroidea", "myxini",
                 "polyplacophora","scaphopoda","caudofoveata",
                 "petromyzonti") ~ "molluscs",
    class %in% c("malacostraca","merostomata","monoplacophora") ~ "crustaceans & arthropods",
    TRUE ~ "other"),
    fishery=case_when(f_gear_code %in% c(2,10,12,14) ~ "pel_lb",
                          f_gear_code %in% c(3,8,13) ~ "pel_hb",
                          f_gear_code %in% c(6,5) ~ "dem_dest",
                          f_gear_code %in% c(4,9,11) ~ "dem_nd_hb",
                          f_gear_code == 1 ~ "dem_nd_lb")) %>%
  group_by(taxon_group,fishery) %>%
  summarize(bycatch_drop=sum(bycatch_drop, nar.rm=T))

sum(bycatch_spared$bycatch_drop) # 1,779,546

sum(bycatch_spared$bycatch_drop)/(sum(spared_targets$catch_drop)+sum(bycatch_spared$bycatch_drop))*100 # 15%

#### 2.3. Figure - bycatch ####
# ----------- total catch and by-catch --------------
levels_fishery <- c("pel_lb","pel_hb","dem_nd_lb","dem_nd_hb","dem_dest")

levels_taxon=c("ray-finned fishes","crustaceans & arthropods", "bivalves",
               "cephalopods", "elasmobranch","molluscs","echinoderms", "other invertebrates",
               "other")
levels_mariculture <- c("By-catch","Tunas","Marine fishes","Salmonids",
                        "Bivalves", "Crustaceans","Shrimps")

fishery_cat <- c("#deebf7","#9ecae1","#807dba","#08519c","#54278f")

catch_drop <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_catch_drop_4May26.csv") %>%
  group_by(f_gear_code,new_lat,new_lon,species_name,prop_drop_final,fao_name) %>%
  summarize(catch_drop=sum(tot_catch,na.rm=T))

spared_bycatch_fig <- bycatch_spared %>%
  #left_join(spared_targets_gears, by=c("fishery","taxon")) %>%
  group_by(taxon_group) %>%
  mutate(tot_bycatch_drop=sum(bycatch_drop,na.rm=T)) %>%
  ungroup() %>%
  arrange(desc(tot_bycatch_drop)) %>%
  mutate(taxon_group=factor(taxon_group, levels=levels_taxon))


## barplot by taxon and gear type
ggplot(spared_bycatch_fig, aes(x = bycatch_drop/10^6, y = taxon_group,fill=fishery)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  scale_fill_manual(values=fishery_cat)+
  theme_minimal() +
  scale_x_reverse()+
  labs(x = "bycatch spared (million tonnes)", y = "",fill = "fishing category")

## stacked barplot
total_spared_stacked <-spared_targets_stacked %>%
  rbind(spared_bycatch_fig %>%
          mutate(mapping_cat="By-catch") %>% dplyr::select(mapping_cat,catch_drop="bycatch_drop")) %>%
  group_by(mapping_cat) %>%
  summarize(catch_drop=sum(catch_drop, na.rm=T))%>%
  mutate(mapping_cat=factor(mapping_cat, levels=levels_mariculture))

fishery_total_biomass_stacked <- ggplot(total_spared_stacked, aes(y = 1, x = catch_drop/10^6,fill=mapping_cat)) +
    geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,orientation="y") +
    scale_fill_manual(values = c("By-catch"="grey","Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
    theme_classic() +
    #scale_y_reverse(limits = c(40,0))+
    coord_trans(x = "sqrt", xlim = c(0,40))+ # in order to match scale from aquafeed
    #coord_flip() +

  theme(axis.line.x = element_blank(),
      theme(text = element_text(family = "Arial"))) +
    labs(x = "spared wildlife (million tonnes)", y = "",fill = "")

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/fishery_total_biomass_stacked.png", 
       plot = fishery_total_biomass_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)




# ----------- total catch and by-catch by taxon -----------------
removal_taxa <- spared_targets_fig %>%
  dplyr::select(-catch_drop_tot) %>%
  rbind(bycatch_spared %>%
          mutate(mapping_cat="By-catch") %>%
          dplyr::select(taxon=taxon_group, fishery,mapping_cat,catch_drop=bycatch_drop)) %>%
  group_by(taxon,mapping_cat) %>%
  summarize(catch_drop=sum(catch_drop, na.rm=T)) %>%
  mutate(mapping_cat=factor(mapping_cat, levels=levels_mariculture),
         taxon=factor(taxon, levels=rev(levels_taxon)))

mariculture_aquafeed_biomass_seafood <- 
  ggplot(removal_taxa, aes(x = catch_drop/10^6, y = taxon,fill=mapping_cat)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.9) +
  theme_minimal() +
  theme(panel.background = element_rect(fill = "white", color = NA),
        plot.background  = element_rect(fill = "white", color = NA)) +
  scale_x_reverse(limits=c(0,20))+
  labs(x = "biomass removal (Mt)", y = "",fill = "")+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a",
                               "By-catch"="grey"))

  
# ----------- catch and by-catch per tonne of catch --------------
tot_catch_drop <- spared_targets_fig %>%
  group_by(mapping_cat) %>%
  summarize(tot_catch_drop=sum(catch_drop,na.rm=T))

total_catches=sum(tot_catch_drop$tot_catch_drop)

## by taxa
removal_taxa_pert <-removal_taxa %>%
  left_join(tot_catch_drop, by="mapping_cat") %>%
  mutate(catch_drop_pert=case_when(mapping_cat!="By-catch"~catch_drop/tot_catch_drop,
                                   mapping_cat=="By-catch"~catch_drop/total_catches*6)) %>%
  filter(taxon!="other invertebrates")
  

fig5B_fisheries <- ggplot(removal_taxa_pert, aes(x = catch_drop_pert, y = taxon,fill=mapping_cat)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.9) +
  theme_classic() +
  theme(axis.line.x = element_blank(),
        legend.position = "none",
        axis.text = element_text(size = 8)) +
  scale_x_reverse(limits=c(0,20))+
  scale_y_discrete(position="right")+
  labs(x = "biomass removal (Mt)", y = "",fill = "")+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a",
                               "By-catch"="grey"))

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/fig5B_fisheries.png", 
       plot = fig5B_fisheries,
       width = 5, height = 3, units = "in", dpi = 300)

## stacked bar plot
total_spared_pert_stacked <- total_spared_stacked %>%
  # calculate amount of by catch per tonne of seafood on avg, multiply by 6 since we represent
  # 6 tons on the stacked graph
  mutate(catch_per_t=case_when(mapping_cat=="By-catch" ~ catch_drop/(sum(catch_drop)) * 6,
                               TRUE ~ 1))

fishery_total_biomass_pert_stacked <- ggplot(total_spared_pert_stacked, aes(x = 1, y = catch_per_t,fill=mapping_cat)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  scale_fill_manual(values = c("By-catch"="grey","Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  scale_y_reverse(limits = c(20,0))+
  #coord_trans(x = "sqrt", xlim = c(0,40))+ # in order to match scale from aquafeed
  coord_flip() +
  theme(axis.line.x = element_blank(),
        theme(text = element_text(family = "Arial"))) +
  labs(y = "spared wild fauna (tonnes)", x = "",fill = "")

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/fishery_pert_total_biomass_stacked.png", 
       plot = fishery_total_biomass_pert_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)


#### 3. Save in master file of pressures ####

## by seafood group
summary_pressures <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv")

summary_biomass_fishing <- total_spared_stacked %>%
  mutate(pressure="biomass", production="fishing") %>%
  dplyr::select(pressure,seafood=mapping_cat,production,mid=catch_drop,upper=catch_drop,lower=catch_drop)

summary_pressures <- rbind(summary_pressures,summary_biomass_fishing) %>%
  distinct(pressure,seafood,production,mid,upper,lower)

#write_csv(summary_pressures,"/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv")

## by seafood group and taxon
summary_pressures_taxa <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures_taxa.csv") %>%
  rbind(removal_taxa %>%
          mutate(pressure="biomass", production="fishing") %>%
          dplyr::select(pressure,seafood=mapping_cat,production,taxon,
                        mid=catch_drop, upper=catch_drop,lower=catch_drop)) %>%
  distinct(pressure,seafood,production,taxon,mid,upper,lower)

#write_csv(summary_pressures_taxa,
 #        "/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures_taxa.csv")


