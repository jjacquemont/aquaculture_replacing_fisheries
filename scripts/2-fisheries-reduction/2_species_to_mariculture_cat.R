# Dropped catch by mariculture category, species level, all farmed taxa.
#
# Reads the species drop written by 1_Dropping_cells_R1.R. That file is the
# reallocated grid, species level, all farmed taxa, with three exit thresholds
# on each row:
#   drop_t_30  high estimate
#   drop_t_50  midpoint
#   drop_t_70  low estimate
# Forage fish are already excluded. Maps use the 50% midpoint.
#
# Run from the project root. The WoRMS helper reads relative paths.

library(tidyverse)
library(janitor)
library(sf)
library(viridis)
library(oharac)

source("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/disaggregation_Casey/common_fxns.R")
source("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/disaggregation_Casey/stressor_fxns.R")

drop_dir <- "/home/jacquemont/aquaculture_replacing_fisheries/results/2-fisheries-reduction"
out_cat <- "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture"
out_drop <- "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction"
fig_dir <- "/home/jacquemont/aquaculture_replacing_fisheries/graphs/fishing_reduction"
#dir.create(out_cat, recursive = TRUE, showWarnings = FALSE)
#dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

#### --------------- 0. Dropped catch and FAO categories -------------------- ####

# Categories are assigned from the 2026 FAO species list.
sp_info <- read_csv(
  "/home/jacquemont/transversal-data/FAO_production_2026/CL_FI_SPECIES_GROUPS.csv",
  show_col_types = FALSE) %>%
  dplyr::select("3A_Code", "Taxonomic_Code", "Identifier", "Name_En",
                "Scientific_Name", "Major_Group", "Yearbook_Group_En",
                "ISSCAAP_Group_En", "CPC_Class_En") %>%
  clean_names() %>%
  mutate(scientific_name = str_to_lower(str_squish(scientific_name)),
    x3a_code = str_squish(x3a_code))

species <- file.path(drop_dir, "species_catch_drop_species_all_thresholds_Nov26_R1.csv") %>%
  read_csv(show_col_types = FALSE)

expected_drop <- file.path(drop_dir, "drop_summary_Nov26_R1.csv") %>%
  read_csv(show_col_types = FALSE) %>%
  filter(grid == "reallocated", scenario == "species_all",
         exit_threshold %in% c(0.3, 0.5, 0.7)) %>%
  arrange(exit_threshold)

species %>%
  summarise(across(c(drop_t_30, drop_t_50, drop_t_70), sum)) %>%
  pivot_longer(everything(),
    names_to = "exit_threshold",
    values_to = "loaded_t",
    names_prefix = "drop_t_") %>%
  mutate(exit_threshold = as.numeric(exit_threshold) / 100) %>%
  left_join(
    expected_drop %>% dplyr::select(exit_threshold, species_drop_t),
    by = "exit_threshold") %>%
  mutate(gap_t = loaded_t - species_drop_t) %>%
  {
    message(paste(
      "Dropped catch, species / all farmed taxa:",
      paste0(.$exit_threshold * 100, "% ", round(.$loaded_t), " t", collapse = "; ")
    ))
    if (any(abs(.$gap_t) > 1)) {
      warning("Loaded species drop differs from drop_summary_Nov26_R1.csv by more than 1 t.")
    }
  }

#### --------------- 2. Mariculture category -------------------------------- ####

marine_fishes <- c(
  "Cods, hakes, haddocks", "Flounders, halibuts, soles",
  "Miscellaneous coastal fishes", "Miscellaneous demersal fishes",
  "Miscellaneous diadromous fishes", "Miscellaneous pelagic fishes",
  "Shads", "Sharks, rays, chimaeras", "River eels", "Miscellaneous",
  "Miscellaneous freshwater fishes", "Squids, cuttlefishes, octopuses",
  "Herrings, sardines, anchovies")

salmons <- "Salmons, trouts, smelts"
shrimps <- "Shrimps, prawns"
tunas <- "Tunas, bonitos, billfishes"
bivalves <- c(
  "Abalones, winkles, conchs", "Clams, cockles, arkshells", "Mussels",
  "Scallops, pectens", "Oysters", "Miscellaneous marine molluscs",
  "Pearls, mother-of-pearl, shells")
crustaceans <- c(
  "Crabs, sea-spiders", "Freshwater crustaceans", "King crabs, squat-lobsters",
  "Krill, planktonic crustaceans", "Lobsters, spiny-rock lobsters",
  "Miscellaneous marine crustaceans", "Sea-squirts and other tunicates",
  "Sea-urchins and other echinoderms", "Horseshoe crabs and other arachnoids")

worms_long <- assemble_worms(aspect = "long")

worms_phylum <- worms_long %>%
  filter(rank == "phylum") %>%
  distinct(spp, name) %>%
  group_by(spp) %>%
  summarise(name = name[1], .groups = "drop")

worms_family <- worms_long %>%
  filter(rank == "family") %>%
  distinct(spp, family = name) %>%
  group_by(spp) %>%
  summarise(
    family = if_else(n_distinct(family) == 1, first(family), NA_character_),
    .groups = "drop"
  )

# A genus or family is used only when every FAO species in it shares one ISSCAAP group.
isscaap_by_genus <- sp_info %>%
  filter(scientific_name != "", !is.na(isscaap_group_en), isscaap_group_en != "") %>%
  mutate(genus = word(scientific_name, 1)) %>%
  group_by(genus) %>%
  summarise(
    isscaap_genus = if_else(n_distinct(isscaap_group_en) == 1,
                            first(isscaap_group_en), NA_character_),
    .groups = "drop"
  )

isscaap_by_family <- sp_info %>%
  filter(scientific_name != "", !is.na(isscaap_group_en), isscaap_group_en != "") %>%
  left_join(worms_family, by = c("scientific_name" = "spp")) %>%
  filter(!is.na(family)) %>%
  group_by(family) %>%
  summarise(
    isscaap_family = if_else(n_distinct(isscaap_group_en) == 1,
                             first(isscaap_group_en), NA_character_),
    .groups = "drop"
  )

species_cat <- species %>%
  mutate(genus = str_to_lower(genus)) %>%
  left_join(sp_info %>% dplyr::select(x3a_code, isscaap_group_en), by = "x3a_code") %>%
  left_join(isscaap_by_genus, by = "genus") %>%
  left_join(worms_family, by = c("species_name" = "spp")) %>%
  left_join(isscaap_by_family, by = "family") %>%
  mutate(
    isscaap_source = case_when(
      !is.na(isscaap_group_en) & isscaap_group_en != "" ~ "x3a_code",
      !is.na(isscaap_genus) ~ "genus",
      !is.na(isscaap_family) ~ "family",
      TRUE ~ "none"
    ),
    isscaap_group_en = coalesce(na_if(isscaap_group_en, ""), isscaap_genus, isscaap_family)
  ) %>%
  dplyr::select(-isscaap_genus, -isscaap_family, -family) %>%
  left_join(worms_phylum, by = c("species_name" = "spp")) %>%
  mutate(
    mapping_cat = case_when(
      isscaap_group_en %in% marine_fishes ~ "Marine fishes",
      isscaap_group_en %in% salmons ~ "Salmonids",
      isscaap_group_en %in% shrimps ~ "Shrimps",
      isscaap_group_en %in% tunas ~ "Tunas",
      isscaap_group_en %in% bivalves ~ "Bivalves",
      isscaap_group_en %in% crustaceans ~ "Crustaceans",
      is.na(isscaap_group_en) & name %in% c("arthropoda", "echinodermata") ~ "Crustaceans",
      is.na(isscaap_group_en) & name %in% "mollusca" ~ "Bivalves",
      is.na(isscaap_group_en) & name %in% "chordata" ~ "Marine fishes",
      TRUE ~ NA_character_))

species_cat %>%
  group_by(isscaap_source) %>%
  summarise(drop_t_50 = sum(drop_t_50), .groups = "drop") %>%
  mutate(label = paste0(isscaap_source, " ", round(drop_t_50), " t")) %>%
  pull(label) %>%
  paste(collapse = "; ") %>%
  paste("ISSCAAP source at 50%:", .) %>%
  message()

species_to_cat <- species_cat %>%
  distinct(species_name, mapping_cat,isscaap_group_en)

species_to_cat %>%
  filter(duplicated(species_name)) %>%
  nrow() %>%
  { if (. > 0) warning("At least one species was assigned more than one mariculture category.") }

write_csv(species_to_cat,
  file.path(out_cat, "fished_sp_to_mariculture_cat_Nov26_R1.csv"))

# drop_t_30 is the high estimate, drop_t_70 the low estimate, drop_t_50 the midpoint.
seafood_isscaap_drop <- species_cat %>%
  group_by(isscaap_group_en, mapping_cat) %>%
  summarise(
    drop_t_30 = sum(drop_t_30),
    drop_t_50 = sum(drop_t_50),
    drop_t_70 = sum(drop_t_70),
    .groups = "drop") %>%
  group_by(mapping_cat) %>%
  mutate(across(starts_with("drop_t_"),
      ~ .x / sum(.x, na.rm = TRUE) * 100,
      .names = "share_{.col}")) %>%
  ungroup()

write_csv(seafood_isscaap_drop,
          file.path(out_cat, "dropped_catch_by_isscaap_R1.csv"))

seafood_cat_drop <- species_cat %>%
  group_by(fao_name, mapping_cat) %>%
  summarise(
    drop_t_30 = sum(drop_t_30),
    drop_t_50 = sum(drop_t_50),
    drop_t_70 = sum(drop_t_70),
    .groups = "drop")

write_csv(
  seafood_cat_drop,
  file.path(out_cat, "dropped_catch_by_seafood_country_R1.csv"))

seafood_group_drop <- seafood_cat_drop %>%
  group_by(mapping_cat) %>%
  summarise(
    drop_t_30 = sum(drop_t_30),
    drop_t_50 = sum(drop_t_50),
    drop_t_70 = sum(drop_t_70),
    .groups = "drop"
  ) %>%
  mutate(mapping_cat = factor(
    mapping_cat,
    levels = c("Marine fishes", "Salmonids", "Tunas", "Shrimps", "Bivalves", "Crustaceans")
  )) %>%
  arrange(mapping_cat)

write_csv(seafood_group_drop,
  file.path(out_drop, "dropped_catch_by_seafood_R1.csv"))

seafood_group_drop %>%
  filter(is.na(mapping_cat)) %>%
  summarise(drop_t_50 = sum(drop_t_50)) %>%
  pull(drop_t_50) %>%
  round() %>%
  paste("Unmapped dropped catch at 50%:", ., "t.") %>%
  message()

print(seafood_group_drop, n = Inf)

#### --------------- 3. Maps of the 50% midpoint ---------------------------- ####

seafood_drop <- species_cat %>%
  filter(drop_t_50 > 0) %>%
  group_by(new_lat, new_lon, mapping_cat) %>%
  summarise(catch_drop = sum(drop_t_50), .groups = "drop")

rm(species, species_cat)
gc()

land <- st_read(
  "/home/jacquemont/transversal-data/geography/NaturalEarth/ne_110m_land/ne_110m_land.shp",
  quiet = TRUE
)

map_drop <- function(dat, title, filename) {
  p <- ggplot() +
    geom_sf(data = land, fill = "#EEEEEE", color = "darkgrey", linewidth = 0.1) +
    geom_tile(
      data = dat,
      mapping = aes(x = new_lon, y = new_lat, fill = catch_drop),
      width = 1.1,
      height = 1.1
    ) +
    scale_fill_viridis(begin = 1, end = 0.1, trans = "sqrt") +
    theme_classic() +
    labs(fill = "catch (tonnes)", title = title)
  ggsave(file.path(fig_dir, filename), p, width = 7, height = 4, units = "in", dpi = 300)
  p
}

map_drop(filter(seafood_drop, mapping_cat == "Salmonids"),
         "Catch drop of salmonids, 50% exit",
         "seafood_drop_salmonids_Nov26_R1.png")
map_drop(filter(seafood_drop, mapping_cat == "Tunas"),
         "Catch drop of tunas, 50% exit",
         "seafood_drop_tunas_Nov26_R1.png")
map_drop(filter(seafood_drop, mapping_cat == "Bivalves"),
         "Catch drop of bivalves, 50% exit",
         "seafood_drop_bivalves_Nov26_R1.png")
map_drop(filter(seafood_drop, mapping_cat == "Shrimps"),
         "Catch drop of shrimps, 50% exit",
         "seafood_drop_shrimps_Nov26_R1.png")
map_drop(filter(seafood_drop, mapping_cat == "Marine fishes"),
         "Catch drop of other finfish, 50% exit",
         "seafood_drop_finfish_Nov26_R1.png")
map_drop(filter(seafood_drop, mapping_cat == "Crustaceans"),
         "Catch drop of other crustaceans, 50% exit",
         "seafood_drop_crustaceans_Nov26_R1.png")
