# Habitat disruption and biomass removal from seeding (capture-based
# aquaculture), per tonne of farmed seafood.
#
# Seed ratios (t wild seed per t farmed) come from seed/seed_v2.Rmd
# Monte Carlo output:
#   seed/data/seed_ratio_quantiles.csv
# CBA/DA assignment is already inside those ratios — do not multiply by
# prop_cba again. Bounds: q50 = mid, q25 = low, q75 = high.
#
# Bycatch: seafood-group discard rates from fishing biomass in
#   results/4-fishing-pressures/pressure_per_tonne_R1.csv
# Applied as seed_ratio x bycatch_rate.
#
# Habitat: fishing habitat intensities (grid = reallocated) x seed_ratio.
# Bounds are paired: seed_q25 with fishing/bycatch low, seed_q75 with high.

library(tidyverse)

#------------------- 0. Setup -------------------------------------------------
## ----------------- 0.1. Helpers -----------------------
proj <- "/home/jacquemont/aquaculture_replacing_fisheries"
pressure_path <- file.path(proj, "results/4-fishing-pressures/pressure_per_tonne_R1.csv")
fig_dir <- file.path(proj, "graphs/impacts/R1")
ms_fig_dir <- file.path(proj, "graphs/manuscript_figures/R1")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(ms_fig_dir, recursive = TRUE, showWarnings = FALSE)

seafood_levels <- c("Tunas", "Marine fishes", "Salmonids", "Bivalves", "Crustaceans", "Shrimps")
levels_habitat <- rev(c(
  "mangroves", "salt-marsh", "coral-reef", "seagrass", "d-h-bottom", "beach",
  "inttidalmud", "seamounts", "rky-intidal", "hard-shelf", "hard-slope",
  "rocky-reef", "kelp", "d-s-benthic", "suspension-reef", "s-t-s-bottom",
  "soft-slope", "soft-shelf", "deep-waters", "surface-waters", "overall"))

seafood_colours <- c(
  "Salmonids" = "#01665e", "Marine fishes" = "#c7eae5", "Tunas" = "#80cdc1",
  "Crustaceans" = "#dfc27d", "Bivalves" = "#bf812d", "Shrimps" = "#8c510a")

pressure_cols <- c(
  "pressure", "seafood", "production", "grid", "component", "habitat", "taxon",
  "unit", "mid", "low", "high")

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

## --------- 0.2. Seed ratios: t wild juveniles per t farmed -------------------
seed_groups <- c("tunas" = "Tunas",
  "other marine finfish" = "Marine fishes","salmonids" = "Salmonids",
  "bivalves" = "Bivalves", "crustaceans" = "Crustaceans", "shrimps" = "Shrimps")

seed <- read_csv(file.path(
    proj, "scripts/4-biodiversity-implications/mariculture_impact/seed/data/seed_ratio_quantiles.csv"),
  show_col_types = FALSE) %>%
  transmute(
    seafood = unname(seed_groups[aquaculture_category]),
    seed_mid = q50, seed_low = q25, seed_high = q75) %>%
  mutate(seafood = factor(seafood, levels = seafood_levels)) %>%
  arrange(seafood)
stopifnot(!anyNA(seed$seafood), nrow(seed) == length(seafood_levels))

## --------- 0.3. Group-specific bycatch rates -------------------
# t discarded per t landed, calculated in biomass_extraction script
# low and high estimates based on high and low FAO region avgs
bycatch <- read_csv(pressure_path, show_col_types = FALSE) %>%
  filter(pressure == "biomass", production == "fishing",
    component == "bycatch", grid == "watson") %>%
  transmute(seafood = factor(seafood, levels = seafood_levels),
    bycatch_mid = mid, bycatch_low = low, bycatch_high = high) %>%
  arrange(seafood)
stopifnot(!anyNA(bycatch$seafood), nrow(bycatch) == length(seafood_levels))

seed_bycatch <- seed %>%
  left_join(bycatch, by = "seafood")

#------------------- 1. Habitat disruption ------------------------------------
## Habitat disruption = disruption from fishing one tonne of seafood group j x seed needed per t of farmed j.
# habitat disruption by seafood group calculated in habitat disruption script
fishing_habitat <- read_csv(pressure_path, show_col_types = FALSE) %>%
  filter(pressure == "habitat",production == "fishing",
    grid == "reallocated",component == "total") %>%
  transmute(seafood = factor(seafood, levels = seafood_levels),
    habitat, fish_mid = mid,fish_low = low, fish_high = high)

seeding_habitat <- fishing_habitat %>%
  left_join(seed, by = "seafood") %>%
  transmute(seafood, habitat,
    mid = fish_mid * seed_mid,
    low = fish_low * seed_low,
    high = fish_high * seed_high) %>%
  mutate(seafood = factor(seafood, levels = seafood_levels),
         habitat = factor(habitat, levels = levels_habitat))

seeding_habitat_overall <- seeding_habitat %>%
  filter(habitat == "overall")

## ---------- Figure: hab. disruption seeding, by seafood group (dot range) -------------
seeding_habitat_range <- ggplot(
  seeding_habitat_overall,
  aes(x = mid, xmin = low, xmax = high, y = seafood)) +
  geom_pointrange() +
  theme_classic() +
  labs(x = "habitat disruption - seeding (km2 per tonne)", y = "")
seeding_habitat_range

ggsave(
  file.path(fig_dir, "seeding_habitat_range_per_tonne_R1.png"),
  seeding_habitat_range, width = 6, height = 3.5, units = "in", dpi = 300)

## ---------- Figure: hab. disruption seeding, stacked by habitat ----------------------
seeding_habitat_by_hab <- seeding_habitat %>%
  filter(habitat != "overall") %>%
  group_by(habitat) %>%
  mutate(
    impact_mid_hab = sum(mid),
    impact_low_hab = sum(low),
    impact_high_hab = sum(high)) %>%
  ungroup()

fig5A_seeding <- ggplot(
  seeding_habitat_by_hab,
  aes(x = mid, y = habitat, fill = seafood)) +
  geom_bar(position = "stack", stat = "identity", color = "black",
           linewidth = 0.1, width = 0.9) +
  geom_errorbar(aes(xmax = impact_high_hab, xmin = impact_low_hab), width = 0.1) +
  scale_fill_manual(values = seafood_colours) +
  theme_classic() +
  theme(axis.line.x = element_blank()) +
  labs(x = "km2", y = "", fill = "")
fig5A_seeding

ggsave(
  file.path(ms_fig_dir, "fig5A_seeding_R1.png"),
  fig5A_seeding, width = 5, height = 5, units = "in", dpi = 300)

#------------------- 2. Biomass removal ---------------------------------------
## Total biomass removal for seeding = targeted seed + bycatch
# Seeded catch per tonne farmed = seed_ratio.
# Associated discards = seed_ratio x bycatch rate of seafood group
seeding_biomass <- seed_bycatch %>%
  mutate(
    mid = seed_mid * (1 + bycatch_mid),
    low = seed_low * (1 + bycatch_low),
    high = seed_high * (1 + bycatch_high))

# Catch and bycatch components, for optional stacked display.
seeding_biomass_parts <- bind_rows(
  seed_bycatch %>%
    transmute(seafood, component = "seed catch",
              mid = seed_mid, low = seed_low, high = seed_high),
  seed_bycatch %>%
    transmute(seafood, component = "bycatch",
              mid = seed_mid * bycatch_mid,
              low = seed_low * bycatch_low,
              high = seed_high * bycatch_high)) %>%
  mutate(seafood = factor(seafood, levels = seafood_levels))

## -------------- fig - dot and range --------------
seeding_biomass_range <- ggplot(seeding_biomass,
  aes(x = mid, xmin = low, xmax = high, y = seafood)) +
  geom_pointrange() +
  theme_classic() +
  labs(x = "biomass removal - seeding (t per t farmed)", y = "")
seeding_biomass_range

ggsave(
  file.path(fig_dir, "seeding_biomass_range_per_tonne_R1.png"),
  seeding_biomass_range, width = 6, height = 3.5, units = "in", dpi = 300)

## -------------- fig - stacked catch + bycatch by seafood group --------------
seeding_biomass_stacked <- ggplot(
  seeding_biomass_parts %>% filter(component == "seed catch" | mid > 0),
  aes(x = mid, y = seafood, fill = component)) +
  geom_bar(position = "stack", stat = "identity", color = "black",
           linewidth = 0.1, width = 0.9) +
  geom_errorbar(
    data = seeding_biomass,
    aes(x = mid, xmin = low, xmax = high, y = seafood),
    inherit.aes = FALSE, width = 0.1) +
  scale_fill_manual(values = c("seed catch" = "#80cdc1", "bycatch" = "grey70")) +
  theme_classic() +
  labs(x = "biomass removal - seeding (t per t farmed)", y = "", fill = "")
seeding_biomass_stacked

ggsave(
  file.path(fig_dir, "seeding_biomass_stacked_per_tonne_R1.png"),
  seeding_biomass_stacked, width = 6, height = 3.5, units = "in", dpi = 300)

#------------------- 3. Write pressure table ----------------------------------
seeding_habitat_rows <- seeding_habitat %>%
  transmute(
    pressure = "habitat_seeding",
    seafood = as.character(seafood),
    production = "farming",
    grid = "reallocated",
    component = "total",
    habitat = as.character(habitat),
    taxon = NA_character_,
    unit = "km2 per tonne",
    mid, low, high)

seeding_biomass_rows <- seeding_biomass %>%
  transmute(
    pressure = "biomass_seeding",
    seafood = as.character(seafood),
    production = "farming",
    grid = "watson",
    component = "total",
    habitat = NA_character_,
    taxon = NA_character_,
    unit = "t per t farmed",
    mid, low, high)

write_pressure_rows(bind_rows(seeding_habitat_rows, seeding_biomass_rows))

message(
  "Seeding habitat overall (km2/t):\n",
  paste(capture.output(print(
    seeding_habitat_overall %>%
      dplyr::select(seafood, mid, low, high) %>%
      arrange(seafood),
    n = Inf)), collapse = "\n"))
message(
  "Seeding biomass (t/t farmed):\n",
  paste(capture.output(print(
    seeding_biomass %>%
      dplyr::select(seafood, mid, low, high, seed_mid, bycatch_mid) %>%
      arrange(seafood),
    n = Inf)), collapse = "\n"))
