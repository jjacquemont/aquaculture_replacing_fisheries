# Land requirements per tonne of farmed seafood (km2 per tonne).
#
# Two components:
#   1. Land required for land-based aquafeed (crop), calculated in crop_pressure_v2.csv
#   2. Land required for mariculture farms (shrimps and crustaceans only):
#        land = (1 / yield) * land_siting_share
#      Yield is t/ha/year (yield_summary_Nov26_R1.csv). 1/yield is ha/t;
#      divide by 100 for km2/t. Land-siting share: 28–36% (mid 32%).
#
# Writes pressure = "land" into pressure_per_tonne_R1.csv
# (components: aquafeed, farms, total).

library(tidyverse)

#-------------------- 0. Setup -------------------------------------------------
proj <- "/home/jacquemont/aquaculture_replacing_fisheries"
pressure_path <- file.path(proj, "results/4-fishing-pressures/pressure_per_tonne_R1.csv")
fig_dir <- file.path(proj, "graphs/impacts/R1")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(pressure_path), recursive = TRUE, showWarnings = FALSE)

seafood_levels <- c("Tunas", "Marine fishes", "Salmonids", "Bivalves", "Crustaceans", "Shrimps")
seafood_colours <- c(
  "Salmonids" = "#01665e", "Marine fishes" = "#c7eae5", "Tunas" = "#80cdc1",
  "Crustaceans" = "#dfc27d", "Bivalves" = "#bf812d", "Shrimps" = "#8c510a")

# Share of shrimp/crustacean farm area sited on land.
land_share_low <- 0.28
land_share_mid <- 0.32
land_share_high <- 0.36

#-------------------- 1. land for aquafeed --------------------------
# crop_pressure_v2 stores in ha per t; /100 -> km2 per t.
crop_groups <- c(
  "tuna" = "Tunas",
  "marine-fish-general" = "Marine fishes",
  "salmon" = "Salmonids",
  "unfed" = "Bivalves",
  "crustaceans" = "Crustaceans",
  "shrimp" = "Shrimps")

land_aquafeed <- read_csv(file.path(
  proj, "scripts/4-biodiversity-implications/mariculture_impact/feed/data/crop_pressure_v2.csv"),
  show_col_types = FALSE) %>%
  filter(pressure == "land_ha_per_t") %>%
  transmute(
    seafood = factor(unname(crop_groups[group]), levels = seafood_levels),
    component = "aquafeed",
    mid = at_mid / 100,
    low = q25 / 100,
    high = q75 / 100) %>%
  arrange(seafood)


#-------------------- 2. land for farm siting land ----------------------------
# Only Shrimps and Crustaceans. Other groups: 0.
yields <- read_csv(file.path(
  proj, "data/generated-data/3-expanding-aquaculture/yield_summary_Nov26_R1.csv"),
  show_col_types = FALSE) %>%
  filter(category %in% c("Shrimps", "Crustaceans")) %>%
  transmute(
    seafood = factor(category, levels = seafood_levels),
    yield_low = lower,
    yield_mid = median,
    yield_high = upper)

land_farms <- yields %>%
  transmute(
    seafood,
    component = "farms",
    # 1/(t/ha) / 100 = km2/t of farm area, then x land-siting share.
    mid = (1 / (yield_mid * 100)) * land_share_mid,
    low = (1 / (yield_high * 100)) * land_share_low,
    high = (1 / (yield_low * 100)) * land_share_high) %>%
  
  # add values of 0 for other seafood groups
  bind_rows(
  tibble(seafood = factor(setdiff(seafood_levels, c("Shrimps", "Crustaceans")),
      levels = seafood_levels),
    component = "farms",
    mid = 0, low = 0, high = 0)) %>%
  arrange(seafood)


#-------------------- 3. Total and pressure rows -------------------------------
# total land requirements by seafood group (aquafeed + farm siting)
land_total <- bind_rows(land_aquafeed, land_farms) %>%
  group_by(seafood) %>%
  summarise(mid = sum(mid), low = sum(low), high = sum(high), .groups = "drop") %>%
  mutate(component = "total")

# combine the three lines (aquafeed, farm siting, and total)
land_rows <- bind_rows(land_aquafeed, land_farms, land_total) %>%
  mutate(
    pressure = "land",
    production = "farming",
    grid = NA_character_,
    habitat = NA_character_,
    taxon = NA_character_,
    unit = "km2 per tonne",
    seafood = factor(seafood, levels = seafood_levels),
    component = factor(component, levels = c("aquafeed", "farms", "total"))) %>%
  arrange(component, seafood)

if (file.exists(pressure_path)) {
  old <- read_csv(pressure_path, show_col_types = FALSE) %>%
    mutate(across(c(habitat, taxon), as.character))
  old <- anti_join(
    old,
    land_rows %>% distinct(pressure, production),
    by = c("pressure", "production"))
  pressure_out <- bind_rows(old, land_rows)
} else {
  pressure_out <- land_rows
}

write_csv(pressure_out, pressure_path)
message("Wrote ", pressure_path)

message(
  "Land aquafeed (km2/t):\n",
  paste(capture.output(print(
    land_aquafeed %>% arrange(seafood), n = Inf)), collapse = "\n"))
message(
  "Land farms shrimp/crustaceans (km2/t):\n",
  paste(capture.output(print(
    land_farms %>% arrange(seafood), n = Inf)), collapse = "\n"))
message(
  "Land total (km2/t):\n",
  paste(capture.output(print(
    land_total %>% arrange(seafood), n = Inf)), collapse = "\n"))

#-------------------- 4. Figures ----------------------------------------------
## Dot + range by component
land_range <- ggplot(
  land_rows,
  aes(x = mid, xmin = low, xmax = high, y = seafood)) +
  geom_vline(xintercept = 0, linewidth = 0.2, colour = "grey70") +
  geom_pointrange(size = 0.35) +
  facet_wrap(~ component, scales = "free_x", nrow = 1) +
  theme_classic() +
  theme(strip.background = element_blank()) +
  labs(x = "land requirement (km2 per tonne)", y = "")
land_range

ggsave(
  file.path(fig_dir, "land_range_per_tonne_R1.png"),
  land_range, width = 9, height = 3.5, units = "in", dpi = 300)

## Per-seafood stacked aquafeed + farms
land_stacked_seafood <- ggplot(
  land_rows %>% filter(component!="total"),
  aes(x = mid, y = seafood, fill = component)) +
  geom_bar(position = "stack", stat = "identity",
           color = "black", linewidth = 0.1, width = 0.75) +
  geom_errorbar(
    data = land_total,
    aes(xmin = low, xmax = high, y = seafood),
    inherit.aes = FALSE, width = 0.15, linewidth = 0.3) +
  scale_fill_manual(values = c(farms = "#bf812d", aquafeed = "#80cdc1")) +
  theme_classic() +
  labs(x = "land requirement (km2 per tonne)", y = "", fill = "")
land_stacked_seafood

ggsave(
  file.path(fig_dir, "land_stacked_by_seafood_R1.png"),
  land_stacked_seafood, width = 6.5, height = 3.5, units = "in", dpi = 300)

message("Wrote land figures to ", fig_dir)
