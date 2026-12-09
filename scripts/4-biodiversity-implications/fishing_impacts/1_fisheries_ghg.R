# GHG by seagood group, per tonne landed (kg CO2e per kg is the same number as
# t CO2e per t)


library(tidyverse)
library(janitor)

proj <- "/home/jacquemont/aquaculture_replacing_fisheries"
pressure_path <- file.path(proj, "results/4-fishing-pressures/pressure_per_tonne_R1.csv")
fig_dir <- file.path(proj, "graphs/impacts/R1")


seafood_levels <- c("Tunas", "Marine fishes", "Salmonids", "Bivalves", "Crustaceans", "Shrimps")
pressure_cols <- c(
  "pressure", "seafood", "production", "grid", "component", "habitat", "taxon",
  "unit", "mid", "low", "high")

## function to aggregate all pressure values by seafood group
write_pressure_rows <- function(rows) {
  rows <- rows %>%
    mutate(across(c(habitat, taxon), as.character)) %>%
    dplyr::select(all_of(pressure_cols))
  if (file.exists(pressure_path)) {
    old <- read_csv(pressure_path, show_col_types = FALSE) %>%
      mutate(across(c(habitat, taxon), as.character))
    keys <- rows %>% distinct(pressure, production)
    old <- anti_join(old, keys, by = c("pressure", "production"))
    rows <- bind_rows(old, rows)
  }
  write_csv(rows, pressure_path)
  message("Wrote ", pressure_path)
}

#-------------------- 0. Inputs ---------------------------------------------

w_gear <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_gear.csv",
  show_col_types = FALSE) %>%
  clean_names() %>%
  dplyr::select(f_gear_code, fleet_gear_name) %>%
  distinct()

species_gear_drop <- read_csv(file.path(
  proj, "results/2-fisheries-reduction/species_catch_drop_species_all_thresholds_Nov26_R1.csv"),
  show_col_types = FALSE) %>%
  group_by(species_name, f_gear_code) %>%
  summarise(catch_drop = sum(drop_t_50), .groups = "drop") %>%
  filter(catch_drop > 0) %>%
  left_join(w_gear, by = "f_gear_code")

species_to_cat <- read_csv(file.path(
  proj, "data/generated-data/3-expanding-aquaculture/fished_sp_to_mariculture_cat_Nov26_R1.csv"),
  show_col_types = FALSE)

ghg_species <- read_csv(file.path(proj, "data/raw-data/vulnerability/fisheries_emissions.csv"),
  show_col_types = FALSE) %>%
  clean_names() %>%
  filter(farmed_wild == "Wild") %>%
  dplyr::select(-farmed_wild) %>%
  mutate(scientific_name = tolower(scientific_name),
    ghg_midpoint = (ghg_low + ghg_high) / 2,
    genus = word(scientific_name, 1))

ghg_genera_gear <- ghg_species %>%
  group_by(genus, gear) %>%
  summarise(across(c(ghg_midpoint, ghg_low, ghg_high), mean), n = n(), .groups = "drop")

ghg_avg_species <- ghg_species %>%
  group_by(scientific_name) %>%
  summarise(across(c(ghg_midpoint, ghg_low, ghg_high), mean), n = n(), .groups = "drop")

ghg_avg_genera <- ghg_species %>%
  group_by(genus) %>%
  summarise(across(c(ghg_midpoint, ghg_low, ghg_high), mean), n = n(), .groups = "drop")

ghg_avg_gear <- ghg_species %>%
  group_by(gear) %>%
  summarise(across(c(ghg_midpoint, ghg_low, ghg_high), mean), n = n(), .groups = "drop")

gear_match <- tibble(gear_watson = unique(species_gear_drop$fleet_gear_name)) %>%
  mutate(gear_ghg = case_when(
    gear_watson == "Trawl" ~ "Bottom trawl",
    gear_watson == "Trawl midwater" ~ "Midwater trawl",
    gear_watson == "Other" ~ "Other",
    gear_watson == "Trap" ~ "Traps",
    gear_watson == "Dredge" ~ "Dredge",
    gear_watson %in% c("Seine", "Purse seine Non-tuna", "Purse seine Tuna") ~ "Purse seine",
    gear_watson == "Gillnet" ~ "Gillnets",
    gear_watson %in% c("Longline Non-tuna", "LonglineTuna") ~ "Longlines",
    gear_watson %in% c("Pole and Line Tuna", "Lines Non-tuna") ~ "Pole and line"))

#----------- 1. Match emission intensities, finest level first -----------------

fisheries_ghg1 <- species_gear_drop %>%
  left_join(gear_match, by = c("fleet_gear_name" = "gear_watson")) %>%
  left_join(
    ghg_species %>% dplyr::select(scientific_name, gear, ghg_midpoint, ghg_low, ghg_high),
    by = c("species_name" = "scientific_name", "gear_ghg" = "gear")) %>%
  mutate(match_level = "species_gear", n = 1)

fisheries_ghg2 <- fisheries_ghg1 %>%
  filter(is.na(ghg_midpoint)) %>%
  dplyr::select(-ghg_midpoint, -ghg_low, -ghg_high, -match_level, -n) %>%
  left_join(
    ghg_avg_species %>% dplyr::select(scientific_name, ghg_midpoint, ghg_low, ghg_high, n),
    by = c("species_name" = "scientific_name")
  ) %>%
  mutate(match_level = "species")

fisheries_ghg3 <- fisheries_ghg2 %>%
  filter(is.na(ghg_midpoint)) %>%
  dplyr::select(-ghg_midpoint, -ghg_low, -ghg_high, -match_level, -n) %>%
  mutate(genus = word(species_name, 1)) %>%
  left_join(ghg_genera_gear, by = c("genus", "gear_ghg" = "gear")) %>%
  dplyr::select(-genus) %>%
  mutate(match_level = "genus_gear")

fisheries_ghg4 <- fisheries_ghg3 %>%
  filter(is.na(ghg_midpoint)) %>%
  dplyr::select(-ghg_midpoint, -ghg_low, -ghg_high, -match_level, -n) %>%
  mutate(genus = word(species_name, 1)) %>%
  left_join(ghg_avg_genera, by = "genus") %>%
  dplyr::select(-genus) %>%
  mutate(match_level = "genus")

# Gear-average low and high are kept. Only "Other" is replaced by the
# Parker regional bounds. The midpoint for every other gear is already the
# gear average and is not changed.
fisheries_ghg5 <- fisheries_ghg4 %>%
  filter(is.na(ghg_midpoint)) %>%
  dplyr::select(-ghg_midpoint, -ghg_low, -ghg_high, -match_level, -n) %>%
  left_join(ghg_avg_gear, by = c("gear_ghg" = "gear")) %>%
  mutate(
    ghg_midpoint = if_else(gear_ghg == "Other", 2.2, ghg_midpoint),
    ghg_low = if_else(gear_ghg == "Other", 1, ghg_low),
    ghg_high = if_else(gear_ghg == "Other", 3.7, ghg_high),
    match_level = "gear")

fisheries_ghg <- bind_rows(
  fisheries_ghg1, fisheries_ghg2, fisheries_ghg3, fisheries_ghg4, fisheries_ghg5) %>%
  filter(!is.na(ghg_midpoint)) %>%
  left_join(species_to_cat, by = "species_name")

unmatched_t <- sum(species_gear_drop$catch_drop) - sum(fisheries_ghg$catch_drop)
message("Dropped catch with no emission factor: ", round(unmatched_t), " t.")

gear_only <- fisheries_ghg %>% filter(match_level == "gear")
message(
  "Gear-only matches: ", round(sum(gear_only$catch_drop)), " t (",
  round(100 * sum(gear_only$catch_drop) / sum(fisheries_ghg$catch_drop), 1),"%).")

unmapped_t <- sum(fisheries_ghg$catch_drop[is.na(fisheries_ghg$mapping_cat)])
message("Matched catch with no seafood category: ", round(unmapped_t), " t, left out.")

#-------------- 2. Per kilogram, by seafood group -----------------------------

ghg_per_tonne <- fisheries_ghg %>%
  filter(!is.na(mapping_cat)) %>%
  group_by(mapping_cat) %>%
  summarise(
    mid = weighted.mean(ghg_midpoint, w = catch_drop, na.rm = TRUE),
    low = weighted.mean(ghg_low, w = catch_drop, na.rm = TRUE),
    high = weighted.mean(ghg_high, w = catch_drop, na.rm = TRUE),
    .groups = "drop") %>%
  transmute(
    pressure = "ghg",
    seafood = factor(mapping_cat, levels = seafood_levels),
    production = "fishing",
    grid = "reallocated",
    component = "total",
    habitat = NA_character_,
    taxon = NA_character_,
    unit = "tonnes CO2e per tonne",
    mid, low, high) %>%
  arrange(seafood)

write_pressure_rows(ghg_per_tonne)

ghg_range <- ggplot(ghg_per_kg, aes(x = mid, y = seafood, xmin = low, xmax = high)) +
  geom_pointrange() +
  theme_classic() +
  labs(x = "kg CO2e per kg", y = "")

