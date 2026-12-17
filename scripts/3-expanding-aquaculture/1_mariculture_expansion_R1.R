'Script for calculating 
(1) yields (tonne/ha) for each mariculture category
(2) additional production and additional area by country and mariculture category
(3) making map with increase in mariculture area by country.

Reads R1_mariculture_prod_2019_24.csv (iso3, isscaap, period, value),
farmable_catch_by_seafood_country_R1.csv (scenario, fao_name, mapping_cat, farmable_t),
and yield_summary_Nov26_R1.csv (lower, upper, median, category).
Additional farming is the farmable catch, including tuna. It is not the dropped catch.
Farmable catch is built for species and genus substitution, and for all farmed taxa
and well-established farming. Manuscript figures use species-level substitution of
all farmed taxa. The other three scenarios are written as summary tables. '

library(sf)
library(terra)
library(spatialEco)
library(tidyverse)
library(raster)
library(rmapshaper)
library(mapview)
library(rnaturalearth)
library(countrycode)
library(viridis)

# ---------- 0. data download ----------
##------------ 0.1 Current mariculture production -------------
## mariculture production, as synthesized in 03_Replaceability_analyses.R
## columns used: iso3, isscaap, period, value
farmed_prod <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/R1_mariculture_prod_2019_24.csv")

##----------- 0.2 Additional mariculture production -----------
## Farmable catch by scenario, country, and seafood group.
## Built from rows marked farmable in species_catch_drop_Nov26_R1.csv.
## Species already in fished_sp_to_mariculture_cat_Nov26_R1.csv keep that seafood group.
## Other farmable species are assigned from the FAO ISSCAAP group, then the genus.
## Farmable catch does not depend on seeding or on the fishery-exit threshold.
farmable_path <- "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/farmable_catch_by_seafood_country_R1.csv"

marine_fishes_catch <- c(
  "Cods, hakes, haddocks", "Flounders, halibuts, soles",
  "Miscellaneous coastal fishes", "Miscellaneous demersal fishes",
  "Miscellaneous diadromous fishes", "Miscellaneous pelagic fishes",
  "Shads", "Sharks, rays, chimaeras", "River eels", "Miscellaneous",
  "Miscellaneous freshwater fishes", "Squids, cuttlefishes, octopuses",
  "Herrings, sardines, anchovies")
bivalves_catch <- c(
  "Abalones, winkles, conchs", "Clams, cockles, arkshells", "Mussels",
  "Scallops, pectens", "Oysters", "Miscellaneous marine molluscs",
  "Pearls, mother-of-pearl, shells")
crustaceans_catch <- c(
  "Crabs, sea-spiders", "Freshwater crustaceans", "King crabs, squat-lobsters",
  "Krill, planktonic crustaceans", "Lobsters, spiny-rock lobsters",
  "Miscellaneous marine crustaceans", "Sea-squirts and other tunicates",
  "Sea-urchins and other echinoderms", "Horseshoe crabs and other arachnoids")

seafood_from_isscaap <- function(isscaap) {
  case_when(
    isscaap %in% marine_fishes_catch ~ "Marine fishes",
    isscaap == "Salmons, trouts, smelts" ~ "Salmonids",
    isscaap == "Shrimps, prawns" ~ "Shrimps",
    isscaap == "Tunas, bonitos, billfishes" ~ "Tunas",
    isscaap %in% bivalves_catch ~ "Bivalves",
    isscaap %in% crustaceans_catch ~ "Crustaceans",
    TRUE ~ NA_character_)
}

mapping_existing <- read_csv(
  "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/fished_sp_to_mariculture_cat_Nov26_R1.csv",
  show_col_types = FALSE) %>%
  distinct(species_name, .keep_all = TRUE) %>%
  transmute(species_name, mapping_existing = mapping_cat)

sp_info_catch <- read_csv(
  "/home/jacquemont/transversal-data/FAO_production_2026/CL_FI_SPECIES_GROUPS.csv",
  show_col_types = FALSE) %>%
  transmute(
    x3a_code = str_squish(`3A_Code`),
    species_name = str_to_lower(str_squish(Scientific_Name)),
    isscaap = ISSCAAP_Group_En)
code_isscaap <- sp_info_catch %>%
  filter(x3a_code != "", !is.na(isscaap), isscaap != "") %>%
  distinct(x3a_code, .keep_all = TRUE) %>%
  transmute(x3a_code, isscaap_code = isscaap)
name_isscaap <- sp_info_catch %>%
  filter(species_name != "", !is.na(isscaap), isscaap != "") %>%
  distinct(species_name, .keep_all = TRUE) %>%
  transmute(species_name, isscaap_name = isscaap)
genus_isscaap <- name_isscaap %>%
  mutate(genus = word(species_name, 1)) %>%
  group_by(genus) %>%
  summarise(
    isscaap_genus = if (n_distinct(isscaap_name) == 1) first(isscaap_name) else NA_character_,
    .groups = "drop")

farmable_species <- read_csv(
  "/home/jacquemont/aquaculture_replacing_fisheries/results/2-fisheries-reduction/species_catch_drop_Nov26_R1.csv",
  show_col_types = FALSE) %>%
  filter(drop_reason == "farmable") %>%
  group_by(scenario, fao_name, species_name, genus, x3a_code) %>%
  summarise(farmable_t = sum(tot_catch), .groups = "drop") %>%
  left_join(mapping_existing, by = "species_name") %>%
  left_join(code_isscaap, by = "x3a_code") %>%
  left_join(name_isscaap, by = "species_name") %>%
  left_join(genus_isscaap, by = "genus") %>%
  mutate(
    isscaap = coalesce(na_if(isscaap_code, ""), na_if(isscaap_name, ""), isscaap_genus),
    mapping_cat = coalesce(na_if(mapping_existing, ""), seafood_from_isscaap(isscaap)))

if (any(is.na(farmable_species$mapping_cat))) {
  stop("Some farmable catch has no seafood group.")
}

farmable_catch <- farmable_species %>%
  group_by(scenario, fao_name, mapping_cat) %>%
  summarise(farmable_t = sum(farmable_t), .groups = "drop")
write_csv(farmable_catch, farmable_path)
message(
  "Farmable catch by scenario: ",
  paste(
    farmable_catch %>%
      group_by(scenario) %>%
      summarise(farmable_t = round(sum(farmable_t)), .groups = "drop") %>%
      transmute(label = paste0(scenario, " ", farmable_t, " t")) %>%
      pull(label),
    collapse = "; "))

## Manuscript expansion uses species-level substitution of all farmed taxa.
## The later calculations still read drop_t_30, drop_t_50, and drop_t_70.
## Those columns now hold the same farmable tonnes, because farmable catch
## does not vary with the exit threshold.
seafood_drop <- farmable_catch %>%
  filter(scenario == "species_all") %>%
  transmute(
    fao_name,
    mapping_cat,
    drop_t_30 = farmable_t,
    drop_t_50 = farmable_t,
    drop_t_70 = farmable_t)

sum(seafood_drop$drop_t_50)

## ---------- Yield summary table -------------
## columns: lower, upper, median, category (tonnes / ha / year)
yields <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/yield_summary_Nov26_R1.csv")

#------------ 1. Additional farming production (tonnes) ------------
##----------- 1.1. Data prep ####
additional_farming_tonnage_country <- seafood_drop %>%
  mutate(species_group = case_when(mapping_cat=="Marine fishes" ~ "other marine fishes",
                                   mapping_cat=="Tunas" ~ "tunas",
                                   mapping_cat=="Crustaceans" ~ "other crustaceans",
                                   mapping_cat=="Bivalves" ~ "bivalves",
                                   mapping_cat=="Shrimps" ~ "shrimps",
                                   mapping_cat=="Salmonids"  ~ "salmonids")) %>%
  mutate(species_group=factor(species_group,levels=c("other crustaceans","bivalves","shrimps",
                                                     "other marine fishes","tunas","salmonids"))) %>%
  filter(fao_name!="Other nei") %>%

  ## resolve territories belonging to the same country. group_with is an iso3 code.
  left_join(read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/country_codes/watson_country_to_code.csv") %>%
              dplyr::select(watson_name, iso3 = group_with),
            by=c("fao_name"="watson_name")) %>%

  group_by(iso3, species_group, mapping_cat) %>%
  summarize(across(starts_with("drop_t_"), sum), .groups = "drop") %>%
  group_by(iso3) %>%
  mutate(country_drop_totals = sum(drop_t_50)) %>%
  ungroup() %>%
  arrange(desc(country_drop_totals)) %>%
  mutate(fao_name = countrycode(iso3, origin = "iso3c", destination = "country.name"),
         fao_name = factor(fao_name, levels = rev(unique(fao_name))))

sum(additional_farming_tonnage_country$drop_t_50)

# Farmable tonnes to farm, species-level substitution of all farmed taxa.
write_csv(additional_farming_tonnage_country %>% mutate(across(c(fao_name, mapping_cat, species_group), as.character)),
          "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/farmable_country_species_all_R1.csv")


levels_mariculture <- c("Marine fishes","Salmonids","Tunas","Shrimps",
                        "Bivalves", "Crustaceans")

additional_farming_tonnage_global <- additional_farming_tonnage_country %>%
  group_by(mapping_cat, species_group) %>%
  summarize(drop_t_50 = sum(drop_t_50), .groups = "drop") %>%
  left_join(yields, by = c("mapping_cat" = "category")) %>%
  mutate(
    area_km_lower = drop_t_50 / (lower * 100),
    area_km_upper = drop_t_50 / (upper * 100),
    area_km_median = drop_t_50 / (median * 100),
    mapping_cat = factor(mapping_cat, levels = rev(levels_mariculture))
  ) %>%
  arrange(drop_t_50)

#--------- Figure 3A - Additional mariculture production by seafood group (global) -------

## global added production
fig3A_global_tonnage <- ggplot(additional_farming_tonnage_global,aes(x=1,y=drop_t_50/1000000,fill=mapping_cat)) +
  geom_bar(position="stack",stat="identity",
           color="black",linewidth=0.3) +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic()+
  coord_flip() +
  theme(axis.text = element_text(size = 11),legend.position = "none")+
  labs(y="Million tonnes",x="")
fig3A_global_tonnage

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/R1/fig3A_global_Nov26_R1.png", 
       plot = fig3A_global_tonnage,
       width = 4, height = 1.1, units = "in", dpi = 300)

## production by country
fig3A_country_tonnage <-ggplot(additional_farming_tonnage_country[1:99,],
                               aes(x=fao_name,y=drop_t_50/1000000,fill=species_group)) +
  geom_bar(position="stack",stat="identity",
           color="black",linewidth=0.3,width=0.8) +
  scale_fill_manual(values = c("salmonids"="#01665e","other marine fishes"="#c7eae5","tunas"="#80cdc1",
                               "other crustaceans"="#dfc27d", "bivalves"="#bf812d","shrimps"="#8c510a"))+
  theme_classic()+
  theme(axis.text = element_text(size = 11), legend.position = "none")+
  coord_flip() +
  labs(y="Million tonnes",x="")

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/R1/fig3A_country_Nov26_R1.png", 
       plot = fig3A_country_tonnage, height=5,width=4, dpi = 300)

## by mariculture group
ggplot(additional_farming_tonnage_global,aes(x=species_group,y=drop_t_50/1000000,fill=species_group)) +
  geom_bar(stat="identity",width=0.5,
           color="black",linewidth=0.3)+
  scale_fill_manual(values = c("salmonids"="#01665e","other marine fishes"="#c7eae5","tunas"="#80cdc1",
                               "other crustaceans"="#dfc27d", "bivalves"="#bf812d","shrimps"="#8c510a"))+
  theme_classic()+
  coord_flip()+
  labs(x="",y="additional production (tons)")


ggplot(additional_farming_tonnage_global %>% filter(!is.na(mapping_cat)),
       aes(x=1,y=drop_t_50/10^6,fill=mapping_cat)) +
  geom_col(position="stack",stat="identity",width=0.5,
           color="black",linewidth=0.3) +
  #geom_errorbar(aes(ymin = area_km_lower, ymax = area_km_upper),width=0.1)+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic()+
  coord_flip()+
  labs(x="",y="")


#---------------- 2. Current mariculture productions ####

marine_fishes <- c("Cods, hakes, haddocks", "Flounders, halibuts, soles", "Miscellaneous coastal fishes",
                   "Miscellaneous demersal fishes","Miscellaneous diadromous fishes", 
                   "Miscellaneous pelagic fishes", "Shads", "Sharks, rays, chimaeras", 
                   "River eels", "Miscellaneous", "Miscellaneous freshwater fishes",  
                   "Squids, cuttlefishes, octopuses","Herrings, sardines, anchovies",
                   "Sturgeons, paddlefishes","Marine fishes not identified")

bivalves <- c("Abalones, winkles, conchs" , "Clams, cockles, arkshells",  "Mussels",
              "Scallops, pectens", "Oysters", "Miscellaneous marine molluscs",
              "Pearls, mother-of-pearl, shells")

crustaceans <- c("Crabs, sea-spiders" , "Freshwater crustaceans",  "King crabs, squat-lobsters", 
                 "Krill, planktonic crustaceans", "Lobsters, spiny-rock lobsters", 
                 "Miscellaneous marine crustaceans", "Sea-squirts and other tunicates", 
                 "Sea-urchins and other echinoderms","Horseshoe crabs and other arachnoids",
                 "Miscellaneous aquatic invertebrates") #note sea squirts, urchins & echinoderms also added to crustaceans

current_farming <- farmed_prod %>%
  filter(period %in% 2022:2024) %>%
  mutate(mapping_cat = case_when(
    isscaap == "Salmons, trouts, smelts" ~ "Salmonids",
    isscaap == "Tunas, bonitos, billfishes" ~ "Tunas",
    isscaap == "Shrimps, prawns" ~ "Shrimps",
    isscaap %in% bivalves ~ "Bivalves",
    isscaap %in% crustaceans ~ "Crustaceans",
    isscaap %in% marine_fishes ~ "Marine fishes"
  )) %>%
  filter(!is.na(mapping_cat)) %>%
  group_by(iso3, mapping_cat) %>%
  summarise(farmed_t = sum(value) / 3, .groups = "drop")

bivalve_dominant <- current_farming %>%
  group_by(iso3) %>%
  mutate(total_farmed = sum(farmed_t, na.rm = TRUE),
    share = farmed_t / total_farmed) %>%
  filter(mapping_cat %in% c("Bivalves"), share > 0.3) %>%
  ungroup()

n_distinct(bivalve_dominant$iso3)

current_farming_country <- current_farming %>%
  full_join(additional_farming_tonnage_country, by = c("iso3", "mapping_cat")) %>%
  mutate(
    farmed_t = replace_na(farmed_t, 0),
    drop_t_30 = replace_na(drop_t_30, 0),
    drop_t_50 = replace_na(drop_t_50, 0),
    drop_t_70 = replace_na(drop_t_70, 0),
    country_drop_totals = replace_na(country_drop_totals, 0),
    fao_name = coalesce(
      as.character(fao_name),
      countrycode(iso3, origin = "iso3c", destination = "country.name")
    ),
    species_group = case_when(
      mapping_cat == "Marine fishes" ~ "other marine fishes",
      mapping_cat == "Tunas" ~ "tunas",
      mapping_cat == "Crustaceans" ~ "other crustaceans",
      mapping_cat == "Bivalves" ~ "bivalves",
      mapping_cat == "Shrimps" ~ "shrimps",
      mapping_cat == "Salmonids" ~ "salmonids"
    ),
    species_group = factor(species_group, levels = c(
      "other crustaceans", "bivalves", "shrimps",
      "other marine fishes", "tunas", "salmonids"
    )),
    mapping_cat = factor(mapping_cat, levels = c(
      "Crustaceans", "Bivalves", "Shrimps",
      "Marine fishes", "Tunas", "Salmonids"
    ))
  ) %>%
  arrange(desc(country_drop_totals)) %>%
  mutate(fao_name = factor(fao_name, levels = rev(unique(fao_name))))

# sum(current_farming_country$farmed_t)
# sum(current_farming_country$drop_t_50)

current_farming_global <- current_farming_country %>%
  group_by(mapping_cat) %>%
  summarize(farmed_t = sum(farmed_t, na.rm = TRUE), .groups = "drop")

#### 3.3. figure - current production ####
## global production
ggplot(current_farming_global,aes(x=1,y=farmed_t/10^6,fill=mapping_cat)) +
  geom_bar(position="stack",stat="identity",
           color="black",linewidth=0.3) +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic()+
  coord_flip() +
  labs(y="current mariculture production (Mt)")+
  scale_y_reverse()

## production by country
ggplot(current_farming_country[1:78,]) +
  geom_bar(aes(x=fao_name,y=farmed_t/10^6,fill=mapping_cat),position="stack",stat="identity",
           color="black",linewidth=0.3) +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic()+
  coord_flip() +
  scale_y_continuous(trans = scales::compose_trans("sqrt", "reverse"))+
   # breaks = c(0,1,2,10000))+
  scale_x_discrete(position = "top")+
  labs(y="current mariculture production (Mt)",x="")



#### 4. Increase in mariculture production ####
#### 4.1. country level ####

increase_farming_country <- current_farming_country %>%
  group_by(fao_name, iso3) %>%
  summarize(additional_farming = sum(drop_t_50, na.rm = TRUE),
            current_farming = sum(farmed_t, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(prop_increase=additional_farming/current_farming*100) %>%
  pivot_longer(cols = c(additional_farming, current_farming),
    names_to = "farming", values_to = "tons") %>%
  arrange(desc(fao_name)) %>%
  filter(!is.na(fao_name))

## country-level figure
fig3B_country <- ggplot(increase_farming_country[0:40,],aes(x=fao_name,y=tons/10^6,fill=farming)) +
  geom_bar(position="stack",stat="identity",
           color="black",linewidth=0.3,width=0.8) +
  scale_fill_manual(values=c("gold","#440154FF"))+
  scale_y_continuous(trans = scales::compose_trans("sqrt"))+
  theme_classic()+
  theme(axis.text = element_text(size = 11), legend.position = "none")+
  coord_flip() +
  labs(y="Million tonnes",x="") 

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/R1/fig3B_country_Nov26_R1.png", 
       plot = fig3B_country, height=5,width=4, dpi = 300)

#### 4.2. global level ####
sum(increase_farming_country %>% filter (farming=="current_farming") %>% pull(tons)) / 10^6
sum(increase_farming_country %>% filter (farming=="additional_farming") %>% pull(tons)) / 10^6

## Production increase from farming the farmable catch.
sum(increase_farming_country %>% filter (farming=="additional_farming") %>% pull(tons))/
  sum(increase_farming_country %>% filter (farming=="current_farming") %>% pull(tons))

fig3B_global <-ggplot(increase_farming_country %>% group_by(farming) %>%
                        summarize(tons=sum(tons)) ,aes(x=1,y=tons/1000000,fill=farming)) +
  geom_bar(position="stack",stat="identity",
           color="black",linewidth=0.3) +
  scale_fill_manual(values=c("gold","#440154FF"))+
  theme_classic()+
  theme(axis.text = element_text(size = 11), legend.position = "none")+
  coord_flip() +
  labs(y="",x="") 

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/R1/fig3B_global_Nov26_R1.png", 
       plot = fig3B_global,
       width = 4, height = 1.1, units = "in", dpi = 300)

#### 5. Mapping representation ####
#### 5.1. 2D color scale and other required files ####

## turn off spherical geometry
sf_use_s2(FALSE)

library(RColorBrewer)
#library(scales)


rightGradient  <- c("#FDE725FF", "#35B779FF", "#31688EFF", "#440154FF")
twoDpalette <- c(alpha(rightGradient, 0.2),alpha(rightGradient, 0.5),rightGradient) 
twoDindex <- matrix(1:12,ncol=4,byrow=T)
#show_col(twoDpalette,label=FALSE)

## EEZ shapefile
eez_sf <- st_read("/home/shares/food-systems/Global_datasets/EEZ/eez_v10.shp")

## coastline length
coastline_length <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/EEZ/coastline_length.csv")%>%
  mutate(iso3c=countrycode(country,
                           origin = "country.name",
                           destination = "iso3c"))

#### 5.2. Link farm area increase to country shapefiles ####
farm_areas <- current_farming_country %>%
  dplyr::select(fao_name, mapping_cat, species_group, iso3, current_prod = farmed_t, add_prod = drop_t_50) %>%

  # calculate total production = current + additional
  mutate(
    # change current prods to 1 minimum to avoid infinity values
    current_prod = case_when(current_prod < 1 ~ 1,
                             TRUE ~ current_prod),
    tot_prod = current_prod + add_prod) %>%

  # join yield values (lower, upper, median; tonnes/ha) and calculate farming areas
  left_join(yields, by = c("mapping_cat" = "category")) %>%

  mutate( # *100 converts ha to km2. Lower yield gives the larger area.
         tot_area_km2_median = tot_prod / (median * 100),
         tot_area_km2_lower = tot_prod / (lower * 100),
         tot_area_km2_upper = tot_prod / (upper * 100),

         add_area_km2_median = add_prod / (median * 100),
         add_area_km2_lower = add_prod / (lower * 100),
         add_area_km2_upper = add_prod / (upper * 100),

         current_area_km2_median = current_prod / (median * 100),
         current_area_km2_lower = current_prod / (lower * 100),
         current_area_km2_upper = current_prod / (upper * 100)) %>%

  # sum areas and production across mariculture categories
  group_by(fao_name, iso3) %>%
  summarize(tot_km2_median = sum(tot_area_km2_median, na.rm = TRUE),
            tot_km2_lower = sum(tot_area_km2_lower, na.rm = TRUE),
            tot_km2_upper = sum(tot_area_km2_upper, na.rm = TRUE),
            tot_prod = sum(tot_prod, na.rm = TRUE),

            add_km2_median = sum(add_area_km2_median, na.rm = TRUE),
            add_km2_lower = sum(add_area_km2_lower, na.rm = TRUE),
            add_km2_upper = sum(add_area_km2_upper, na.rm = TRUE),
            add_prod = sum(add_prod, na.rm = TRUE),

            current_km2_median = sum(current_area_km2_median, na.rm = TRUE),
            current_km2_lower = sum(current_area_km2_lower, na.rm = TRUE),
            current_km2_upper = sum(current_area_km2_upper, na.rm = TRUE),
            current_prod = sum(current_prod, na.rm = TRUE),
            .groups = "drop") %>%

  # join eez shapefiles
  left_join(eez_sf %>% dplyr::select(GeoName, ISO_Ter1, Area_km2) %>%
              ms_simplify(0.1) %>%
              st_make_valid() %>%
              group_by(ISO_Ter1) %>%
              summarise(geometry = st_union(geometry),
                        area_eez_km2 = sum(Area_km2),
                        .groups = "drop"),
            by = c("iso3" = "ISO_Ter1"))

' data checks
sum(farm_areas$current_prod) # 37,666,749 OK
sum(farm_areas$add_prod) # 9,550,026 OK'

## total areas
sum(farm_areas$tot_km2_median)
sum(farm_areas$tot_km2_lower)
sum(farm_areas$tot_km2_upper)

## additional areas
sum(farm_areas$add_km2_median)
sum(farm_areas$add_km2_lower)
sum(farm_areas$add_km2_upper)
    
farm_areas_map <- farm_areas %>%
  left_join(coastline_length, by = c("iso3" = "iso3c")) %>%
  
  mutate(prop_eez_farmed=tot_km2_median/area_eez_km2*100,
         
         coast_area_km2=coastline_km*1, # we consider coastal area as up to 1 km off the coast
         prop_coast_farmed_tot=tot_km2_median/coast_area_km2*100,
         prop_coast_farmed_current=current_km2_median/coast_area_km2*100,
         prop_coast_farmed_increased=prop_coast_farmed_tot-prop_coast_farmed_current, # increase in the % of farmed coastal area
         
         prod_increase=add_prod/current_prod*100,
         prod_increase_cat=case_when(prod_increase<10 ~ 1,
                                     prod_increase<50 ~ 2,
                                     prod_increase<=100 ~ 3,
                                     prod_increase>100 ~ 4,
                                     is.na(prod_increase) ~1),
         
         prop_coast_cat=case_when(prop_coast_farmed_tot<5 ~1,
                                  prop_coast_farmed_tot<=20 ~ 2,
                                  prop_coast_farmed_tot>20 ~ 3,
                                  TRUE ~ 1)) %>%
    mutate(color=twoDindex[cbind(prop_coast_cat,prod_increase_cat)],
         color=factor(color,levels=c(1:12))) %>%
  st_as_sf() 

# countries with over doubling of production
## nrow(farm_areas_map %>% filter(prod_increase>100))

#-------------- 6. Farmable catch reallocated by current production -------------
# Two allocations of farmable catch:
  # Caught: the farmable catch stays in the country that caught it.
  # Reallocated: within each seafood group, farmable catch is shared in proportion to current farmed_t
# Area is tonnes / (yield * 100), with yield in tonnes/ha.

land <- st_read(
  "/home/jacquemont/transversal-data/geography/NaturalEarth/ne_110m_land/ne_110m_land.shp",
  quiet = TRUE)
land_robin <- st_transform(land, "+proj=robin")

realloc_catch <- current_farming_country %>%
  mutate(mapping_cat = as.character(mapping_cat)) %>%
  filter(!is.na(mapping_cat)) %>% #removes 3t non assigned
  group_by(mapping_cat) %>%
  mutate(prod_share = if (sum(farmed_t,na.rm=T) > 0) farmed_t / sum(farmed_t,na.rm=T) else 0,
    drop_t_50_realloc = prod_share * sum(drop_t_50)) %>%
  ungroup() %>%
  left_join(yields, by = c("mapping_cat" = "category")) %>%
  mutate(
    current_km2_median = farmed_t / (median * 100),
    current_km2_lower = farmed_t / (lower * 100),
    current_km2_upper = farmed_t / (upper * 100),
    add_caught_km2_median = drop_t_50 / (median * 100),
    add_caught_km2_lower = drop_t_50 / (lower * 100),
    add_caught_km2_upper = drop_t_50 / (upper * 100),
    add_realloc_km2_median = drop_t_50_realloc / (median * 100),
    add_realloc_km2_lower = drop_t_50_realloc / (lower * 100),
    add_realloc_km2_upper = drop_t_50_realloc / (upper * 100))

sum(realloc_catch$drop_t_50)
sum(realloc_catch$drop_t_50_realloc)

realloc_country <- realloc_catch %>%
  filter(!is.na(iso3)) %>%
  group_by(iso3) %>%
  summarise(
    fao_name = as.character(fao_name[1]),
    farmed_t = sum(farmed_t),
    drop_t_50 = sum(drop_t_50),
    drop_t_50_realloc = sum(drop_t_50_realloc),
    current_km2_median = sum(current_km2_median, na.rm = TRUE),
    current_km2_lower = sum(current_km2_lower, na.rm = TRUE),
    current_km2_upper = sum(current_km2_upper, na.rm = TRUE),
    add_caught_km2_median = sum(add_caught_km2_median, na.rm = TRUE),
    add_caught_km2_lower = sum(add_caught_km2_lower, na.rm = TRUE),
    add_caught_km2_upper = sum(add_caught_km2_upper, na.rm = TRUE),
    add_realloc_km2_median = sum(add_realloc_km2_median, na.rm = TRUE),
    add_realloc_km2_lower = sum(add_realloc_km2_lower, na.rm = TRUE),
    add_realloc_km2_upper = sum(add_realloc_km2_upper, na.rm = TRUE),
    .groups = "drop")

## Coastline length
coastline_km_num <- read_csv(
  "/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/EEZ/coastline_length.csv",
  show_col_types = FALSE) %>%
  mutate(
    coastline_km = parse_number(as.character(coastline_km)),
    iso3c = countrycode(country, origin = "country.name", destination = "iso3c")) %>%
  distinct(iso3c, coastline_km)

eez_km2 <- eez_sf %>%
  st_drop_geometry() %>%
  group_by(ISO_Ter1) %>%
  summarise(area_eez_km2 = sum(Area_km2, na.rm = TRUE), .groups = "drop")

realloc_country <- realloc_country %>%
  left_join(eez_km2, by = c("iso3" = "ISO_Ter1")) %>%
  left_join(coastline_km_num, by = c("iso3" = "iso3c")) %>%
  mutate(
    coast_area_km2 = coastline_km * 1,
    pct_eez_current = current_km2_median / area_eez_km2 * 100,
    pct_eez_add_caught = add_caught_km2_median / area_eez_km2 * 100,
    pct_eez_add_realloc = add_realloc_km2_median / area_eez_km2 * 100,
    pct_coast_current = current_km2_median / coast_area_km2 * 100,
    pct_coast_add_caught = add_caught_km2_median / coast_area_km2 * 100,
    pct_coast_add_realloc = add_realloc_km2_median / coast_area_km2 * 100)

#--------- map: % increase in coastal area occupied under a reallocation scenario ---------
# Split polygons that cross the antimeridian before the Robinson projection,
# otherwise those EEZs are drawn as a line across the map.
eez_by_iso <- eez_sf %>%
  dplyr::select(GeoName, ISO_Ter1, Area_km2) %>%
  ms_simplify(0.1) %>%
  st_make_valid() %>%
  group_by(ISO_Ter1) %>%
  summarise(geometry = st_union(geometry),
            area_eez_km2 = sum(Area_km2),
            .groups = "drop") %>%
  st_break_antimeridian() %>%
  st_make_valid()

realloc_country_map <- realloc_country %>%
  left_join(eez_by_iso, by = c("iso3" = "ISO_Ter1"))

map_coast1km_realloc <- ggplot()+
  geom_sf(data=st_as_sf(realloc_country_map %>% filter(fao_name!="Malta")) ,
          aes(fill=pct_coast_add_realloc,0),size=0.5,linewidth=0.1)+
  scale_fill_viridis(option="magma", begin=1, end=0.2)+
  coord_sf(crs = "+proj=robin")+
  theme_classic()+
  labs(fill="% coastal area")
map_coast1km_realloc 

map_coast1km_domestic <- ggplot()+
  geom_sf(data=st_as_sf(realloc_country_map %>% filter(fao_name!="Malta")) ,
          aes(fill=na_if(pct_coast_add_caught,0)),size=0.5,linewidth=0.1)+
  geom_sf(data = land_robin, fill = "grey92", color = "grey40", linewidth = 0.2) +
  scale_fill_viridis(option="magma", begin=1, end=0.2,
                     na.value = "white")+
  coord_sf(crs = "+proj=robin")+
  theme_classic()+
  labs(fill="% coastal area")
map_coast1km_domestic

#--------------- 7. Share of suitable area (Gentry et al. 2017) ####
# Suitable area is fish suitable area plus bivalve suitable area.
# Countries that are not documented in Gentry et al., 2017 are left out of the analyses
# % of suitable area occupied is calculated under both reallocation scenarios.

suitable_area <- read_csv(
  "/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/aquaculture/suitable_mariculture_area_Gentry2018.csv",
  show_col_types = FALSE) %>%
  filter(iso3c != "") %>%
  mutate(suitable_km2 = fish_area_km2 + bivalve_area_km2) %>%
  dplyr::select(-fish_gpi,-bivalve_gpi)

# -------------- 7.0. Proportion of countries documented -------------
' 99.6% of produced mariculture is documented '

current_farming_country %>%
  left_join(suitable_area,by=c("iso3"="iso3c")) %>%
  mutate(documented=case_when(is.na(suitable_km2) ~ "no",
                              TRUE ~ "yes")) %>%
  group_by(documented) %>%
  summarize(documented_tonnes=sum(farmed_t)) %>%
  mutate(documented_share=documented_tonnes/sum(documented_tonnes))

# -------------- 7.1. Data processing -------------

suitable_share <- suitable_area %>%
  left_join(realloc_country %>%
      dplyr::select(iso3, farmed_t, drop_t_50, drop_t_50_realloc,
                    current_km2_median, current_km2_lower, current_km2_upper,
                    add_caught_km2_median, add_caught_km2_lower, add_caught_km2_upper,
                    add_realloc_km2_median, add_realloc_km2_lower, add_realloc_km2_upper),
    by = c("iso3c" = "iso3")) %>%
  mutate(
    across(c(farmed_t, drop_t_50, drop_t_50_realloc,
             current_km2_median, current_km2_lower, current_km2_upper,
             add_caught_km2_median, add_caught_km2_lower, add_caught_km2_upper,
             add_realloc_km2_median, add_realloc_km2_lower, add_realloc_km2_upper),
           ~ replace_na(.x, 0)),
    # _lower uses the low yield (larger area); _upper uses the high yield (smaller area).
    pct_suitable_current = if_else(suitable_km2 > 0,
                                   current_km2_median / suitable_km2 * 100, NA_real_),
    pct_suitable_current_lower = if_else(suitable_km2 > 0,
                                         current_km2_lower / suitable_km2 * 100, NA_real_),
    pct_suitable_current_upper = if_else(suitable_km2 > 0,
                                         current_km2_upper / suitable_km2 * 100, NA_real_),
    pct_suitable_add_caught = if_else(suitable_km2 > 0,
                                      add_caught_km2_median / suitable_km2 * 100, NA_real_),
    pct_suitable_add_caught_lower = if_else(suitable_km2 > 0,
                                            add_caught_km2_lower / suitable_km2 * 100, NA_real_),
    pct_suitable_add_caught_upper = if_else(suitable_km2 > 0,
                                            add_caught_km2_upper / suitable_km2 * 100, NA_real_),
    pct_suitable_add_realloc = if_else(suitable_km2 > 0,
                                       add_realloc_km2_median / suitable_km2 * 100, NA_real_),
    pct_suitable_add_realloc_lower = if_else(suitable_km2 > 0,
                                             add_realloc_km2_lower / suitable_km2 * 100, NA_real_),
    pct_suitable_add_realloc_upper = if_else(suitable_km2 > 0,
                                             add_realloc_km2_upper / suitable_km2 * 100, NA_real_))

# Same countries and order as fig3B_country: the first 40 rows are 20 countries,
# highest farmable catch at the top of the flipped axis.
# Domestic scenario only. Before is current production. After adds the farmable
# catch kept in the country that caught it. The point is the median yield. The bar
# runs from the high yield (smaller area) to the low yield (larger area).
fig3b_countries <- increase_farming_country[0:40, ] %>%
  mutate(fao_name = as.character(fao_name)) %>%
  distinct(iso3, fao_name)

suitable_top <- fig3b_countries %>%
  left_join(suitable_share, by = c("iso3" = "iso3c")) %>%
  mutate(
    before_mid = pct_suitable_current,
    before_ymin = pct_suitable_current_upper,
    before_ymax = pct_suitable_current_lower,
    after_mid = pct_suitable_current + pct_suitable_add_caught,
    after_ymin = pct_suitable_current_upper + pct_suitable_add_caught_upper,
    after_ymax = pct_suitable_current_lower + pct_suitable_add_caught_lower
  )

suitable_top_long <- bind_rows(
  suitable_top %>% transmute(
    fao_name,
    expansion = "Before",
    mid = before_mid, ymin = before_ymin, ymax = before_ymax),
  suitable_top %>% transmute(
    fao_name,
    expansion = "After",
    mid = after_mid, ymin = after_ymin, ymax = after_ymax)) %>%
  mutate(
    expansion = factor(expansion, levels = c( "After","Before")),
    fao_name = factor(fao_name, levels = rev(unique(fig3b_countries$fao_name))))

suitable_top_plot <- ggplot(suitable_top_long, aes(y = fao_name, x = mid, color = expansion)) +
  geom_errorbar(
    aes(xmin = pmin(ymin, mid), xmax = pmax(ymax, mid)),
    orientation = "y",
    position = position_dodge(width = 0.6),
    width = 0.25,
    linewidth = 0.4) +
  geom_point(position = position_dodge(width = 0.6), size = 2) +
  scale_color_manual(values = c("Before" = "#440154FF","After" = "#E69F00")) +
  scale_x_continuous(trans="sqrt")+
  theme_classic() +
  theme(axis.text = element_text(size = 11), legend.position = "bottom") +
  labs(x = "Suitable area occupied (%)", y = "", color = "")+ 
  coord_cartesian(xlim = c(NA, 60))  
suitable_top_plot

# Global share: summed farm area over summed suitable area, domestic scenario.
# One position on the y axis. Point is the median yield. The bar runs from the
# high yield (smaller area) to the low yield (larger area).
suitable_global <- suitable_share %>%
  summarise(
    suitable_km2 = sum(suitable_km2, na.rm = TRUE),
    before_mid = sum(current_km2_median, na.rm = TRUE),
    before_ymin = sum(current_km2_upper, na.rm = TRUE),
    before_ymax = sum(current_km2_lower, na.rm = TRUE),
    after_mid = sum(current_km2_median + add_caught_km2_median, na.rm = TRUE),
    after_ymin = sum(current_km2_upper + add_caught_km2_upper, na.rm = TRUE),
    after_ymax = sum(current_km2_lower + add_caught_km2_lower, na.rm = TRUE),
    .groups = "drop") %>%
  mutate(across(-suitable_km2, ~ .x / suitable_km2 * 100))

suitable_global_long <- bind_rows(
  suitable_global %>% transmute(
    expansion = "Before", mid = before_mid, ymin = before_ymin, ymax = before_ymax),
  suitable_global %>% transmute(
    expansion = "After", mid = after_mid, ymin = after_ymin, ymax = after_ymax)) %>%
  mutate(expansion = factor(expansion, levels = c("After", "Before")))

dodge <- position_dodge(width = 0.6, orientation = "y")

suitable_global_plot <- ggplot(suitable_global_long,
                               aes(y = "", x = mid, color = expansion)) +
  geom_errorbar(aes(xmin = pmin(ymin, mid), xmax = pmax(ymax, mid)),
                orientation = "y", width = 0.2, linewidth = 0.4,
                position = dodge) +
  geom_point(size = 2.5, position = dodge) +
  scale_color_manual(values = c("Before" = "#440154FF", "After" = "#E69F00")) +
  theme_classic() +
  theme(axis.text = element_text(size = 11),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        legend.position = "bottom") +
  labs(x = "Suitable area occupied (%)", y = NULL, color = NULL)
suitable_global_plot


##-------------fig 3B: map: % increase in suitable area occupied ---------------
suitable_share_map <- suitable_share %>%
  left_join(eez_by_iso, by = c("iso3c" = "ISO_Ter1"))

map_suitable_area_domestic_prod <- ggplot()+
  geom_sf(data=st_as_sf(suitable_share_map) ,
          aes(fill=na_if(pct_suitable_add_caught,0)),size=0.5,linewidth=0.1)+
  geom_sf(data = land_robin, fill = "grey92", color = "grey40", linewidth = 0.2) +
  scale_fill_viridis(option="magma", begin=1, end=0.2,
                     na.value = "white",trans="sqrt")+
  coord_sf(crs = "+proj=robin")+
  theme_classic()+
  labs(fill="additional % \n of suitable area \n occupied")+
  theme(legend.position = "bottom",
          legend.direction = "horizontal")
map_suitable_area_domestic_prod


map_suitable_area_realloc_prod <-ggplot()+
  geom_sf(data=st_as_sf(suitable_share_map %>% filter(country_territory!="Malta")) ,
          aes(fill=pct_suitable_add_realloc),size=0.5,linewidth=0.1)+
  scale_fill_viridis(option="magma", begin=1, end=0.2,
                     na.value = "white",trans="sqrt")+
  coord_sf(crs = "+proj=robin")+
  theme_classic()+
  labs(fill="% suitable area")
map_suitable_area_realloc_prod


## ---------- 4 panel map -----------
library(patchwork)

map_four_scenarios <- (map_coast1km_domestic + theme_void() +
                         theme(plot.margin = margin(0, 0, 0, 0)))/
  (map_coast1km_realloc + theme_void() +
     theme(plot.margin = margin(0, 0, 0, 0))) /
  (map_suitable_area_realloc_prod + theme_void() +
     theme(plot.margin = margin(0, 0, 0, 0))) /
  (map_suitable_area_domestic_prod + theme_void() +
     theme(plot.margin = margin(0, 0, 0, 0)))
map_four_scenarios

## ---------- 7.2. summary table -----------

mariculture_expansion_summary <- suitable_share %>%
  left_join(farm_areas_map %>% st_drop_geometry() %>%
              dplyr::select(iso3, coast_area_km2,
                            prop_coast_farmed_tot, prop_coast_farmed_current, prop_coast_farmed_increased,
                            tot_km2_lower, tot_km2_upper,
                            current_km2_lower_farm = current_km2_lower,
                            current_km2_upper_farm = current_km2_upper),
            by = c("iso3c" = "iso3")) %>%
  mutate(
    coast_area_km2 = parse_number(as.character(coast_area_km2)),
    # Same coastal shares as above, at the low yield (_lower) and the high yield (_upper).
    prop_coast_farmed_tot_lower = tot_km2_lower / coast_area_km2 * 100,
    prop_coast_farmed_tot_upper = tot_km2_upper / coast_area_km2 * 100,
    prop_coast_farmed_current_lower = current_km2_lower_farm / coast_area_km2 * 100,
    prop_coast_farmed_current_upper = current_km2_upper_farm / coast_area_km2 * 100,
    prop_coast_farmed_increased_lower = prop_coast_farmed_tot_lower - prop_coast_farmed_current_lower,
    prop_coast_farmed_increased_upper = prop_coast_farmed_tot_upper - prop_coast_farmed_current_upper
  ) %>%
  dplyr::select(-tot_km2_lower, -tot_km2_upper, -current_km2_lower_farm, -current_km2_upper_farm)

write.csv(mariculture_expansion_summary, "/home/jacquemont/aquaculture_replacing_fisheries/results/3_mariculture_expansion/R1_expansion_summary_table_Nov26.csv")
write.csv(mariculture_expansion_summary, "/home/jacquemont/aquaculture_replacing_fisheries/results/3_mariculture_expansion/R1_expansion_summary_species_all_farmable_R1.csv")

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/R1/fig3B_suitable_country_Nov26_R1.png",
       plot = suitable_top_plot, width = 6, height = 7, dpi = 300)
ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/R1/fig3B_suitable_global_Nov26_R1.png",
       plot = suitable_global_plot, width = 5, height = 2.2, dpi = 300)
ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/R1/fig3B_map_suitable_domestic_Nov26_R1.png",
       plot = map_suitable_area_domestic_prod, width = 7, height = 4, dpi = 300)
ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/R1/fig3B_map_suitable_realloc_Nov26_R1.png",
       plot = map_suitable_area_realloc_prod, width = 7, height = 4, dpi = 300)
ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/R1/fig3B_map_coast_domestic_Nov26_R1.png",
       plot = map_coast1km_domestic, width = 7, height = 4, dpi = 300)
ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/R1/fig3B_map_coast_realloc_Nov26_R1.png",
       plot = map_coast1km_realloc, width = 7, height = 4, dpi = 300)

## -------------- 7.3. Manuscript text numbers -------------

## low, high, midrange estimates of area expansion
sum(mariculture_expansion_summary %>% pull(add_caught_km2_median))
sum(mariculture_expansion_summary %>% pull(add_caught_km2_lower))
sum(mariculture_expansion_summary %>% pull(add_caught_km2_upper))


## global values of area estimates should be the same under both scenarios
sum(mariculture_expansion_summary %>% pull(add_realloc_km2_median))
sum(mariculture_expansion_summary %>% pull(add_realloc_km2_lower))
sum(mariculture_expansion_summary %>% pull(add_realloc_km2_upper))

## Pct of suitable coastal area
# 12.3 million km2 total
sum(mariculture_expansion_summary %>% pull(suitable_km2)) / 10^6

# global: additional farm area as a share of suitable area
sum(mariculture_expansion_summary %>% pull(add_caught_km2_median))/
  sum(mariculture_expansion_summary %>% pull(suitable_km2)) *100

sum(mariculture_expansion_summary %>% pull(add_caught_km2_upper))/
  sum(mariculture_expansion_summary %>% pull(suitable_km2)) *100

sum(mariculture_expansion_summary %>% pull(add_caught_km2_lower))/
  sum(mariculture_expansion_summary %>% pull(suitable_km2)) *100

# national increase, domestic self-suffiency
summary(mariculture_expansion_summary$pct_suitable_add_caught)
summary(mariculture_expansion_summary$prop_coast_farmed_increased)

# national increase, re-allocation based on current production
summary(mariculture_expansion_summary$pct_suitable_add_realloc)

## ---------- 8. Other substitution scenarios -----------
# Same expansion calculation as above, for the other readiness and taxonomic levels.
# Figures above stay on species-level substitution of all farmed taxa.

country_codes <- read_csv(
  "/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/country_codes/watson_country_to_code.csv",
  show_col_types = FALSE) %>%
  dplyr::select(watson_name, iso3 = group_with)

expansion_country_for <- function(scenario_name) {
  additional <- farmable_catch %>%
    filter(scenario == scenario_name) %>%
    transmute(fao_name, mapping_cat, drop_t_50 = farmable_t) %>%
    filter(fao_name != "Other nei") %>%
    left_join(country_codes, by = c("fao_name" = "watson_name")) %>%
    group_by(iso3, mapping_cat) %>%
    summarise(drop_t_50 = sum(drop_t_50), .groups = "drop")

  joined <- current_farming %>%
    full_join(additional, by = c("iso3", "mapping_cat")) %>%
    mutate(
      farmed_t = replace_na(farmed_t, 0),
      drop_t_50 = replace_na(drop_t_50, 0),
      mapping_cat = as.character(mapping_cat)) %>%
    filter(!is.na(mapping_cat), !is.na(iso3)) %>%
    group_by(mapping_cat) %>%
    mutate(
      prod_share = if (sum(farmed_t, na.rm = TRUE) > 0) farmed_t / sum(farmed_t, na.rm = TRUE) else 0,
      drop_t_50_realloc = prod_share * sum(drop_t_50)) %>%
    ungroup() %>%
    left_join(yields, by = c("mapping_cat" = "category")) %>%
    mutate(
      current_km2_median = farmed_t / (median * 100),
      current_km2_lower = farmed_t / (lower * 100),
      current_km2_upper = farmed_t / (upper * 100),
      add_caught_km2_median = drop_t_50 / (median * 100),
      add_caught_km2_lower = drop_t_50 / (lower * 100),
      add_caught_km2_upper = drop_t_50 / (upper * 100),
      add_realloc_km2_median = drop_t_50_realloc / (median * 100),
      add_realloc_km2_lower = drop_t_50_realloc / (lower * 100),
      add_realloc_km2_upper = drop_t_50_realloc / (upper * 100))

  joined %>%
    group_by(iso3) %>%
    summarise(
      farmed_t = sum(farmed_t),
      drop_t_50 = sum(drop_t_50),
      drop_t_50_realloc = sum(drop_t_50_realloc),
      current_km2_median = sum(current_km2_median, na.rm = TRUE),
      current_km2_lower = sum(current_km2_lower, na.rm = TRUE),
      current_km2_upper = sum(current_km2_upper, na.rm = TRUE),
      add_caught_km2_median = sum(add_caught_km2_median, na.rm = TRUE),
      add_caught_km2_lower = sum(add_caught_km2_lower, na.rm = TRUE),
      add_caught_km2_upper = sum(add_caught_km2_upper, na.rm = TRUE),
      add_realloc_km2_median = sum(add_realloc_km2_median, na.rm = TRUE),
      add_realloc_km2_lower = sum(add_realloc_km2_lower, na.rm = TRUE),
      add_realloc_km2_upper = sum(add_realloc_km2_upper, na.rm = TRUE),
      .groups = "drop")
}

expansion_summary_for <- function(scenario_name) {
  country <- expansion_country_for(scenario_name)
  additional <- farmable_catch %>%
    filter(scenario == scenario_name) %>%
    transmute(fao_name, mapping_cat, drop_t_50 = farmable_t) %>%
    filter(fao_name != "Other nei") %>%
    left_join(country_codes, by = c("fao_name" = "watson_name")) %>%
    group_by(iso3, mapping_cat) %>%
    summarise(drop_t_50 = sum(drop_t_50), .groups = "drop")

  joined <- current_farming %>%
    full_join(additional, by = c("iso3", "mapping_cat")) %>%
    mutate(
      farmed_t = replace_na(farmed_t, 0),
      drop_t_50 = replace_na(drop_t_50, 0),
      mapping_cat = as.character(mapping_cat)) %>%
    filter(!is.na(mapping_cat), !is.na(iso3)) %>%
    group_by(mapping_cat) %>%
    mutate(
      prod_share = if (sum(farmed_t, na.rm = TRUE) > 0) farmed_t / sum(farmed_t, na.rm = TRUE) else 0,
      drop_t_50_realloc = prod_share * sum(drop_t_50)) %>%
    ungroup() %>%
    left_join(yields, by = c("mapping_cat" = "category")) %>%
    mutate(
      current_km2_median = farmed_t / (median * 100),
      current_km2_lower = farmed_t / (lower * 100),
      current_km2_upper = farmed_t / (upper * 100),
      add_caught_km2_median = drop_t_50 / (median * 100),
      add_caught_km2_lower = drop_t_50 / (lower * 100),
      add_caught_km2_upper = drop_t_50 / (upper * 100),
      add_realloc_km2_median = drop_t_50_realloc / (median * 100),
      add_realloc_km2_lower = drop_t_50_realloc / (lower * 100),
      add_realloc_km2_upper = drop_t_50_realloc / (upper * 100))

  country <- joined %>%
    group_by(iso3) %>%
    summarise(
      farmed_t = sum(farmed_t),
      drop_t_50 = sum(drop_t_50),
      drop_t_50_realloc = sum(drop_t_50_realloc),
      current_km2_median = sum(current_km2_median, na.rm = TRUE),
      current_km2_lower = sum(current_km2_lower, na.rm = TRUE),
      current_km2_upper = sum(current_km2_upper, na.rm = TRUE),
      add_caught_km2_median = sum(add_caught_km2_median, na.rm = TRUE),
      add_caught_km2_lower = sum(add_caught_km2_lower, na.rm = TRUE),
      add_caught_km2_upper = sum(add_caught_km2_upper, na.rm = TRUE),
      add_realloc_km2_median = sum(add_realloc_km2_median, na.rm = TRUE),
      add_realloc_km2_lower = sum(add_realloc_km2_lower, na.rm = TRUE),
      add_realloc_km2_upper = sum(add_realloc_km2_upper, na.rm = TRUE),
      .groups = "drop")

  coast <- coastline_length %>%
    mutate(coast_area_km2 = parse_number(as.character(coastline_km))) %>%
    distinct(iso3c, coast_area_km2)

  suitable_area %>%
    left_join(country, by = c("iso3c" = "iso3")) %>%
    left_join(coast, by = "iso3c") %>%
    mutate(
      across(c(farmed_t, drop_t_50, drop_t_50_realloc,
               current_km2_median, current_km2_lower, current_km2_upper,
               add_caught_km2_median, add_caught_km2_lower, add_caught_km2_upper,
               add_realloc_km2_median, add_realloc_km2_lower, add_realloc_km2_upper),
             ~ replace_na(.x, 0)),
      pct_suitable_add_caught = if_else(suitable_km2 > 0, add_caught_km2_median / suitable_km2 * 100, NA_real_),
      pct_suitable_add_caught_lower = if_else(suitable_km2 > 0, add_caught_km2_lower / suitable_km2 * 100, NA_real_),
      pct_suitable_add_caught_upper = if_else(suitable_km2 > 0, add_caught_km2_upper / suitable_km2 * 100, NA_real_),
      pct_suitable_add_realloc = if_else(suitable_km2 > 0, add_realloc_km2_median / suitable_km2 * 100, NA_real_),
      pct_suitable_add_realloc_lower = if_else(suitable_km2 > 0, add_realloc_km2_lower / suitable_km2 * 100, NA_real_),
      pct_suitable_add_realloc_upper = if_else(suitable_km2 > 0, add_realloc_km2_upper / suitable_km2 * 100, NA_real_),
      prop_coast_farmed_increased = if_else(!is.na(coast_area_km2) & coast_area_km2 > 0,
                                            add_caught_km2_median / coast_area_km2 * 100, NA_real_),
      scenario = scenario_name)
}

other_scenarios <- c("species_established", "genus_all", "genus_established")
scenario_summaries <- list(species_all = mariculture_expansion_summary %>% mutate(scenario = "species_all"))
for (scenario_name in other_scenarios) {
  scenario_summaries[[scenario_name]] <- expansion_summary_for(scenario_name)
  write.csv(
    scenario_summaries[[scenario_name]],
    paste0("/home/jacquemont/aquaculture_replacing_fisheries/results/3_mariculture_expansion/R1_expansion_summary_",
           scenario_name, "_farmable_R1.csv"),
    row.names = FALSE)
}

# Global tonnes and area include every country with farmable catch.
# Country shares of suitable area and coastal area use the Gentry country list,
# which is the country set in the expansion summary tables.
global_by_scenario <- bind_rows(lapply(names(scenario_summaries), function(scenario_name) {
  country <- if (scenario_name == "species_all") {
    realloc_country
  } else {
    expansion_country_for(scenario_name)
  }
  country %>%
    summarise(
      scenario = scenario_name,
      farmable_t = sum(drop_t_50, na.rm = TRUE),
      farmed_t = sum(farmed_t, na.rm = TRUE),
      add_km2_median = sum(add_caught_km2_median, na.rm = TRUE),
      add_km2_intensive = sum(add_caught_km2_upper, na.rm = TRUE),
      add_km2_extensive = sum(add_caught_km2_lower, na.rm = TRUE))
}))

expansion_by_scenario <- bind_rows(scenario_summaries) %>%
  group_by(scenario) %>%
  summarise(
    suitable_km2 = sum(suitable_km2),
    domestic_suitable_q25 = quantile(pct_suitable_add_caught, 0.25, na.rm = TRUE),
    domestic_suitable_median = quantile(pct_suitable_add_caught, 0.50, na.rm = TRUE),
    domestic_suitable_q75 = quantile(pct_suitable_add_caught, 0.75, na.rm = TRUE),
    domestic_coast_q25 = quantile(prop_coast_farmed_increased, 0.25, na.rm = TRUE),
    domestic_coast_median = quantile(prop_coast_farmed_increased, 0.50, na.rm = TRUE),
    domestic_coast_q75 = quantile(prop_coast_farmed_increased, 0.75, na.rm = TRUE),
    realloc_suitable_median = quantile(pct_suitable_add_realloc, 0.50, na.rm = TRUE),
    .groups = "drop") %>%
  left_join(global_by_scenario, by = "scenario") %>%
  mutate(
    production_increase_pct = 100 * farmable_t / farmed_t,
    pct_suitable = 100 * add_km2_median / suitable_km2,
    pct_suitable_intensive = 100 * add_km2_intensive / suitable_km2,
    pct_suitable_extensive = 100 * add_km2_extensive / suitable_km2) %>%
  dplyr::select(
    scenario, farmable_t, farmed_t, production_increase_pct,
    add_km2_median, add_km2_intensive, add_km2_extensive, suitable_km2,
    pct_suitable, pct_suitable_intensive, pct_suitable_extensive,
    domestic_suitable_q25, domestic_suitable_median, domestic_suitable_q75,
    domestic_coast_q25, domestic_coast_median, domestic_coast_q75,
    realloc_suitable_median)

write_csv(
  expansion_by_scenario,
  "/home/jacquemont/aquaculture_replacing_fisheries/results/3_mariculture_expansion/R1_expansion_by_scenario_farmable_R1.csv")
print(expansion_by_scenario)




