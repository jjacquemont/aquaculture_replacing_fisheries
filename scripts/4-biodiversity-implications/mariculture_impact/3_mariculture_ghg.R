library(data.table)
library(janitor)
library(tidyverse)
library(raster)
library(RColorBrewer)
library(furrr)
library(rnaturalearth)

# ---------------- 0. Downloads -------------
# kg CO2e per kg equals tonnes CO2e per tonne. Values are stored in the latter unit.

proj <- "/home/jacquemont/aquaculture_replacing_fisheries"
pressure_path <- file.path(proj, "results/4-fishing-pressures/pressure_per_tonne_R1.csv")
fig_dir <- file.path(proj, "graphs/impacts/R1")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

pressure_cols <- c(
  "pressure", "seafood", "production", "grid", "component", "habitat", "taxon",
  "unit", "mid", "low", "high")

levels_mariculture <- c(
  "Tunas", "Marine fishes", "Salmonids", "Bivalves", "Crustaceans", "Shrimps")

seafood_colours <- c(
  "Salmonids" = "#01665e", "Marine fishes" = "#c7eae5", "Tunas" = "#80cdc1",
  "Crustaceans" = "#dfc27d", "Bivalves" = "#bf812d", "Shrimps" = "#8c510a")

# Flat denitrification term, added to every seafodod group
N20_emissions <- 0.791

# ---------- 1. Emissions per tonne ----------
# Raceways and recirculating tanks are dropped. Bottom culture is kept.
# Each species is averaged across its remaining systems, then species are
# averaged within a seafood group, so a species with several systems counts once.
# LCA totals are split with % Feed / % Energy before averaging; N2O is added
# to the on-farm (energy) component only.

seafood_emission <- read_csv(
  file.path(proj, "data/raw-data/vulnerability/mariculture_emissions.csv"),
  show_col_types = FALSE) %>%
  clean_names() %>%
  filter(!system %in% c("Raceway", "Recirculating tanks")) %>%
  mutate(
    ghg_midpoint = (ghg_low + ghg_high) / 2,
    feed_mid = ghg_midpoint * percent_feed / 100,
    feed_low = ghg_low * percent_feed / 100,
    feed_high = ghg_high * percent_feed / 100,
    farm_mid = ghg_midpoint * percent_energy / 100,
    farm_low = ghg_low * percent_energy / 100,
    farm_high = ghg_high * percent_energy / 100)

## avg emissions from mariculture by species
by_species <- seafood_emission %>%
  group_by(species_group, common_name) %>%
  summarise(
    across(c(feed_mid, feed_low, feed_high, farm_mid, farm_low, farm_high), mean),
    .groups = "drop")

## avg emissions from mariculture by seafood group
avg_emissions <- by_species %>%
  group_by(species_group) %>%
  summarise(
    across(c(feed_mid, feed_low, feed_high, farm_mid, farm_low, farm_high), mean),
    n = n(), .groups = "drop")

avg_emissions <- bind_rows(
  avg_emissions,
  avg_emissions %>%
    filter(species_group == "Shrimps") %>% # non-shrimp crustaceans use the shrimp value.
    mutate(species_group = "Crustaceans")) %>%
  mutate(
    farm_mid = farm_mid + N20_emissions,
    farm_low = farm_low + N20_emissions,
    farm_high = farm_high + N20_emissions,
    ghg_mean = farm_mid + feed_mid,
    ghg_low = farm_low + feed_low,
    ghg_high = farm_high + feed_high,
    species_group = factor(species_group, levels = levels_mariculture)) %>%
  arrange(species_group)

# ---------- 2. Pressure table ----------
# component = farms (on-farm energy + N2O), aquafeed, and total.
ghg_rows <- bind_rows(
  avg_emissions %>%
    transmute(
      pressure = "ghg", seafood = species_group, production = "farming",
      grid = NA_character_, component = "farms", habitat = NA_character_,
      taxon = NA_character_, unit = "tonnes CO2e per tonne",
      mid = farm_mid, low = farm_low, high = farm_high),
  avg_emissions %>%
    transmute(
      pressure = "ghg", seafood = species_group, production = "farming",
      grid = NA_character_, component = "aquafeed", habitat = NA_character_,
      taxon = NA_character_, unit = "tonnes CO2e per tonne",
      mid = feed_mid, low = feed_low, high = feed_high),
  avg_emissions %>%
    transmute(
      pressure = "ghg", seafood = species_group, production = "farming",
      grid = NA_character_, component = "total", habitat = NA_character_,
      taxon = NA_character_, unit = "tonnes CO2e per tonne",
      mid = ghg_mean, low = ghg_low, high = ghg_high)) %>%
  arrange(seafood, component)

if (file.exists(pressure_path)) {
  old <- read_csv(pressure_path, show_col_types = FALSE) %>%
    mutate(across(c(habitat, taxon), as.character))
  old <- anti_join(old,
    ghg_rows %>% distinct(pressure, production),
    by = c("pressure", "production"))
  pressure_out <- bind_rows(old, ghg_rows %>% dplyr::select(all_of(pressure_cols)))
} else {
  pressure_out <- ghg_rows %>% dplyr::select(all_of(pressure_cols))
}

write_csv(pressure_out, pressure_path)
message("Wrote ", pressure_path)

# ---------- 3. Dot and range, per tonne ----------

ghg_range <- ggplot(
  ghg_rows %>%
    mutate(component = factor(component, levels = c("farms", "aquafeed", "total"))),
  aes(x = mid, xmin = low, xmax = high, y = seafood, colour = component)) +
  geom_pointrange(position = position_dodge(width = 0.55)) +
  theme_classic() +
  labs(x = "tonnes CO2e per tonne", y = "", colour = "")
ghg_range

ggsave(
  file.path(fig_dir, "ghg_farming_range_per_tonne_R1.png"),
  ghg_range, width = 7, height = 3.5, units = "in", dpi = 300)

# ---------- 4. Total emissions for the replacement scenario ----------
# Species-level substitution, all farmed taxa, 50% fishery-exit threshold.
# drop_t_50 is tonnes of catch. Intensities are tonnes CO2e per tonne,
# so the product is tonnes CO2e.

species_to_cat <- read_csv(file.path(
  proj, "data/generated-data/3-expanding-aquaculture/fished_sp_to_mariculture_cat_Nov26_R1.csv"),
  show_col_types = FALSE) %>%
  distinct(species_name, mapping_cat)

catch_by_species <- data.table::fread(file.path(
  proj, "results/2-fisheries-reduction/species_catch_drop_species_all_thresholds_Nov26_R1.csv"),
  select = c("species_name", "drop_t_50")) %>%
  as_tibble() %>%
  group_by(species_name) %>%
  summarise(catch_drop = sum(drop_t_50), .groups = "drop") %>%
  left_join(species_to_cat, by = "species_name")

unmapped_t <- sum(catch_by_species$catch_drop[is.na(catch_by_species$mapping_cat)])
message("Dropped catch with no seafood category: ", round(unmapped_t), " t, left out.")

increased_emissions <- catch_by_species %>%
  filter(!is.na(mapping_cat)) %>%
  group_by(mapping_cat) %>%
  summarise(catch_drop = sum(catch_drop), .groups = "drop") %>%
  left_join(avg_emissions, by = c("mapping_cat" = "species_group")) %>%
  mutate(
    mid_mt = catch_drop * ghg_mean / 1e6,
    low_mt = catch_drop * ghg_low / 1e6,
    high_mt = catch_drop * ghg_high / 1e6,
    mapping_cat = factor(mapping_cat, levels = levels_mariculture))

stack_error <- increased_emissions %>%
  summarise(low = sum(low_mt), high = sum(high_mt), .groups = "drop")

ghg_stacked <- ggplot(increased_emissions, aes(x = mid_mt, y = 1, fill = mapping_cat)) +
  geom_bar(position = "stack", stat = "identity", color = "black",
           linewidth = 0.1, width = 0.6, orientation = "y") +
  geom_errorbar(
    data = stack_error,
    aes(xmin = low, xmax = high, y = 1),
    inherit.aes = FALSE, width = 0.15, linewidth = 0.3) +
  scale_fill_manual(values = seafood_colours) +
  theme_classic() +
  theme(
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.text.y = element_blank()) +
  labs(
    x = "Mt CO2e", y = "", fill = "",
    caption = "Species-level substitution of all farmed taxa, 50% fishery-exit threshold")

ggsave(
  file.path(fig_dir, "ghg_farming_total_stacked_R1.png"),
  ghg_stacked, width = 6.5, height = 1.6, units = "in", dpi = 300)
