
library(data.table)
library(janitor)
library(tidyverse)
library(raster)
library(RColorBrewer)
library(furrr)
library(rnaturalearth)
library(countrycode)

#------------------------ 0. Downloads -----------------------

# -------- 0.1. farms' climate ---------
## farm locations as synthesized in Clawson et al., 2022. 
# using this to determine the proportion of crustaceans and shrimps produced in tropical vs. temperate climates. 
farm_climate <- read_csv("/home/shares/food-systems/Food_footprint/all_food_systems/dataprep/aquaculture/marine/all_marine_aquaculture_farms_sources_final.csv") %>%
  mutate(climate=case_when(Y>33 ~ "temperate", Y < -33 ~ "temperate",
                           TRUE ~ "tropical")) %>%
  group_by(climate,species_group) %>%
  summarize(tonnes=sum(tonnes_per_farm,na.rm=T)) %>%
  group_by(species_group) %>%
  mutate(prop_climate=tonnes/sum(tonnes)*100) %>%
  ungroup() %>%
  # Clawson names to the seafood categories used in the yield, habitat, and vulnerability tables.
  mutate(species_group = case_when(
    species_group == "Bluefin tuna" ~ "Tunas",
    species_group == "General marine fish" ~ "Marine fishes",
    species_group == "Non-shrimp crustaceans" ~ "Crustaceans",
    species_group == "Salmonidae fish" ~ "Salmonids",
    species_group == "Shrimps and prawns" ~ "Shrimps",
    species_group == "Unfed or algae fed bivalve molluscs" ~ "Bivalves",
    TRUE ~ species_group))

tonnage_per_farms <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/aquaculture/Aquaculture_Clawson_22/tonnage_per_farm_category.csv")%>%
  dplyr::select(area_impact_ratio,species_group)

farm_habitat <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/mariculture_habitat.csv",
                         skip=1) 

habitat_vuln <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/mariculture_vuln.csv",
                             skip=1) 

##  yields by seafood categories (tonnes / ha / year).
## lower is the low yield, upper the high yield. 

farm_yields <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/yield_summary_Nov26_R1.csv") 


#### 1. Habitat disturbance ####
#### 1.1. Computing impacts scores ####
#### STEPS
# 1. assign tropical vs. temperate climate to each farm point
# 2. calculate total area impacted by each farm 
# 3. assign habitats to each farm category x climate
# 4. multiply by vulnerability score to obtain impact 
# 5. calculate total impact before and after expansion 
    # to obtain values of increases in impacts 

# --------- 1. Area of farm required for one tonne, by climate ------
# Yield is tonnes / ha / year. One division by yield gives ha per tonne;
# dividing by 100 once converts that to km2 per tonne.
# climate_share weights the two climates. Crustaceans and marine fishes are
# the groups whose habitat mix differs by climate; for the other groups the
# two rows are the same, so the weighted sum equals either row.
habitat_cols <- setdiff(names(farm_habitat), c("species_group", "climate"))

farm_area <- farm_climate %>%
  left_join(farm_yields, by = c("species_group" = "category")) %>%
  mutate(climate_share = prop_climate / 100,
    area_km2_mid = 1 / (median * 100),
    area_km2_lower = 1 / (upper * 100),
    area_km2_upper = 1 / (lower * 100))

# --------- 2. Habitat exposure per tonne --------------------
# Habitat fraction x km2 per tonne x impact ratio x climate share.
habitat_exposure <- function(area_col) {
  farm_habitat %>%
    left_join(farm_area %>%
        transmute(climate, species_group, climate_share,
                  area_km2 = .data[[area_col]]),
      by = c("climate", "species_group")) %>%
    left_join(tonnage_per_farms %>% dplyr::select(species_group, area_impact_ratio),
              by = "species_group") %>%
    mutate(across(all_of(habitat_cols),
                  ~ .x * area_km2 * area_impact_ratio * climate_share)) %>%
    group_by(species_group) %>%
    summarize(across(all_of(habitat_cols), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
}

habitat_exposure_mid <- habitat_exposure("area_km2_mid")
habitat_exposure_lower <- habitat_exposure("area_km2_lower")
habitat_exposure_upper <- habitat_exposure("area_km2_upper")

# --------- 3. Impact = exposure x vulnerability --------------------
habitat_impact <- function(exposure) {
  habitat_vuln %>%
    left_join(exposure, by = "species_group", suffix = c("_vuln", "_exp")) %>%
    mutate(across(ends_with("_vuln"),
                  ~ .x * get(sub("_vuln", "_exp", cur_column())),
                  .names = "{sub('_vuln', '_impact', .col)}")) %>%
    dplyr::select(species_group, ends_with("impact"))
}

habitat_impact_mid <- habitat_impact(habitat_exposure_mid)
habitat_impact_lower <- habitat_impact(habitat_exposure_lower)
habitat_impact_upper <- habitat_impact(habitat_exposure_upper)

#### 4. Figures ####
#-------- data prep -----------------
levels_mariculture <- c("Tunas","Marine fishes","Salmonids",
                        "Bivalves", "Crustaceans","Shrimps")

levels_habitat <- c("pelagic","pelagic deep","shallow soft","soft shelf","hard shelf","soft slope","hard slope","susp feeder reef","soft deep","hard deep","rocky reef",      
                    "rocky intertidal","intertidal mud","beach","coral","seamounts",     
                    "kelp forest","seagrass","salt marsh","mangroves")


habitat_impact_low <- habitat_impact_lower %>%
  rename_with(~ sub("_impact", "", .x), ends_with("_impact")) %>%
  pivot_longer(-species_group,
               names_to = "habitat",
               values_to = "score") %>%
  group_by(habitat) %>%
  mutate(score_hab_low=sum(score,na.rm=T)) %>%
  ungroup()

habitat_impact_high <- habitat_impact_upper %>%
  rename_with(~ sub("_impact", "", .x), ends_with("_impact")) %>%
  pivot_longer(-species_group,
               names_to = "habitat",
               values_to = "score") %>%
  group_by(habitat) %>%
  mutate(score_hab_high=sum(score,na.rm=T)) %>%
  ungroup()

habitat_impact_graph <- habitat_impact_mid %>%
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

habitat_impact_graph_summary <- habitat_impact_graph %>%
  group_by(species_group) %>%
  summarize(score_med=sum(score_med,na.rm=T),
            score_high=sum(score_high,na.rm=T),
            score_low=sum(score_low,na.rm=T)) %>%
  mutate(tot_score_high=sum(score_high,na.rm=T),
         tot_score_low=sum(score_low,na.rm=T))


## --------- R0: summary stacked barplot -----------
mariculture_disruption_stacked <- ggplot(habitat_impact_graph_summary, aes(y = 1, x = score_med, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,orientation = "y") +
  geom_errorbar(aes(xmin = tot_score_low, xmax = tot_score_high),
                width=0.1,linewidth = 0.3)+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  theme(axis.line.x = element_blank(),
        theme(text = element_text(family = "Arial"))) +
  #coord_flip()+
  coord_trans(x = "sqrt")+
  labs(x = "km2 per tonne", y = "",fill = "") 

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_disruption_stacked_16April26.png", 
       plot = mariculture_disruption_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)



## --------- R0: disruption per tonne: barplot by habitat -----------
# Scores are already km2 per tonne, so they are not divided by total production.
fig5A_farms <- ggplot(habitat_impact_graph, aes(x = score_med, y = habitat, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.9) +
  geom_errorbar(aes(xmin = score_hab_low, xmax = score_hab_high, y = habitat),
                width=0.1,linewidth = 0.3)+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  theme(axis.line.x = element_blank())+
  labs(x = "habitat disruption (km2 per tonne)", y = "",fill = "mariculture category")
fig5A_farms

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/fig5A_farms_28May26.png", 
       plot = fig5A_farms,
       width = 5, height = 5, units = "in", dpi = 300)


mariculture_pert_habitat_stacked <- ggplot(habitat_impact_graph_summary, aes(y = 1, x = score_med, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,orientation = "y") +
  geom_errorbar(aes(xmin = tot_score_low, xmax = tot_score_high),
                width=0.1,linewidth = 0.3)+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  theme(axis.line.x = element_blank(), axis.ticks.y = element_blank(),
        axis.line.y = element_blank(), 
        axis.text.y  = element_blank())+
  labs(x = "habitat disruption (km2 per tonne)", y = "",fill = "") 

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_pert_habitat_stacked_16April26.png", 
       plot = mariculture_pert_habitat_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)

#-------------- 5. Save in the per-tonne pressure table ------------- ####
# Rows with a habitat are km2 per tonne in that habitat. The "overall" row
# sums habitats, so overlapping habitats are counted more than once.

pressure_path <- file.path("/home/jacquemont/aquaculture_replacing_fisheries",
                           "results/4-fishing-pressures/pressure_per_tonne_R1.csv")
pressure_cols <- c("pressure", "seafood", "production", "grid", "component", "habitat", "taxon",
                   "unit", "mid", "low", "high")

by_habitat <- habitat_impact_graph %>%
  transmute(
    pressure = "habitat",
    seafood = as.character(species_group),
    production = "farming",
    grid = NA_character_,
    component = "total",
    habitat = as.character(habitat),
    taxon = NA_character_,
    unit = "km2 per tonne",
    mid = score_med,
    low = score_low,
    high = score_high)

overall <- by_habitat %>%
  group_by(seafood) %>%
  summarize(mid = sum(mid, na.rm = TRUE),
            low = sum(low, na.rm = TRUE),
            high = sum(high, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(pressure = "habitat",
    production = "farming",
    grid = NA_character_,
    component = "total",
    habitat = "overall",
    taxon = NA_character_,
    unit = "km2 per tonne") %>%
  dplyr::select(all_of(pressure_cols))

farming_rows <- bind_rows(by_habitat, overall) %>%
  mutate(across(c(habitat, taxon), as.character)) %>%
  dplyr::select(all_of(pressure_cols))

if (file.exists(pressure_path)) {
  old <- read_csv(pressure_path, show_col_types = FALSE) %>%
    mutate(across(c(habitat, taxon), as.character))
  old <- anti_join(old, farming_rows %>% distinct(pressure, production),
                   by = c("pressure", "production"))
  farming_rows <- bind_rows(old, farming_rows)
}

write_csv(farming_rows, pressure_path)
message("Wrote ", pressure_path)


