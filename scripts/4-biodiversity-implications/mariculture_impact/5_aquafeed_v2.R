# Habitat disruption and biomass removal from aquafeed, per tonne of farmed
# seafood.
#
# Forage fishing impacts per tonne of forage fish come from:
#   results/4-fishing-pressures/forage_habitat_per_tonne_R1.csv
#     (section 4 of fishing_impacts/3_habitat_impacts.R)
#   results/4-fishing-pressures/forage_bycatch_per_tonne_R1.csv
#     (section 3 of fishing_impacts/2_wild_biomass_extraction.R)
# Multiply by fifo (tonnes of forage fish per tonne of farmed seafood).
# Bounds are paired: fifo_q25 with the forage low, fifo_q75 with the forage high.
#
# Bycatch composition is unknown (Watson reports discards associated with the
# catch, not the discarded species), so biomass is a total only. Forage catch
# itself is ray-finned fishes.

library(tidyverse)

#------------------- 0. Setup -------------------------------------------------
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

# fifo: tonnes of forage fish per tonne of farmed seafood.
fifo_groups <- c(
  "tuna" = "Tunas", "marine-fish-general" = "Marine fishes", "salmon" = "Salmonids",
  "unfed" = "Bivalves", "crustaceans" = "Crustaceans", "shrimp" = "Shrimps")

fifo <- read_csv(
  file.path(proj, "scripts/4-biodiversity-implications/mariculture_impact/feed/data/fifo_values_v2.csv"),
  show_col_types = FALSE) %>%
  transmute(
    seafood = unname(fifo_groups[taxa]),
    fifo_mid = fifo_at_mid,
    fifo_low = fifo_q25,
    fifo_high = fifo_q75) %>%
  mutate(seafood = factor(seafood, levels = seafood_levels)) %>%
  arrange(seafood)
stopifnot(!anyNA(fifo$seafood), nrow(fifo) == length(seafood_levels))

#------------------- 1. Habitat disruption ------------------------------------
# km2 per tonne of forage fish, then fifo x that for each farmed group.
forage_habitat <- read_csv(
  file.path(proj, "results/4-fishing-pressures/forage_habitat_per_tonne_R1.csv"),
  show_col_types = FALSE)

aquafeed_habitat <- forage_habitat %>%
  dplyr::select(habitat, forage_mid = mid, forage_low = low, forage_high = high) %>%
  cross_join(fifo) %>%
  transmute(
    seafood,
    habitat,
    mid = forage_mid * fifo_mid,
    low = forage_low * fifo_low,
    high = forage_high * fifo_high) %>%
  mutate(
    seafood = factor(seafood, levels = seafood_levels),
    habitat = factor(habitat, levels = levels_habitat))

aquafeed_habitat_overall <- aquafeed_habitat %>%
  filter(habitat == "overall")

## ---------- Figure: hab. disruption aquafeed, by seafood group (dot range) --------------
aquafeed_habitat_range <- ggplot(
  aquafeed_habitat_overall,
  aes(x = mid, xmin = low, xmax = high, y = seafood)) +
  geom_pointrange() +
  theme_classic() +
  labs(x = "habitat disruption - aquafeed (km2 per tonne)", y = "")
aquafeed_habitat_range

ggsave(
  file.path(fig_dir, "aquafeed_habitat_range_per_tonne_R1.png"),
  aquafeed_habitat_range, width = 6, height = 3.5, units = "in", dpi = 300)

## ---------- Figure: hab. disruption aquafeed, stacked by habitat --------------
aquafeed_habitat_by_hab <- aquafeed_habitat %>%
  filter(habitat != "overall") %>%
  group_by(habitat) %>%
  mutate(
    impact_mid_hab = sum(mid),
    impact_low_hab = sum(low),
    impact_high_hab = sum(high)) %>%
  ungroup()

fig5A_aquafeed <- ggplot(
  aquafeed_habitat_by_hab,
  aes(x = mid, y = habitat, fill = seafood)) +
  geom_bar(position = "stack", stat = "identity", color = "black",
           linewidth = 0.1, width = 0.9) +
  geom_errorbar(
    aes(xmax = impact_high_hab, xmin = impact_low_hab),
    width = 0.1) +
  scale_fill_manual(values = seafood_colours) +
  theme_classic() +
  theme(axis.line.x = element_blank()) +
  labs(x = "km2", y = "", fill = "")
fig5A_aquafeed

ggsave(
  file.path(ms_fig_dir, "fig5A_aquafeed_R1.png"),
  fig5A_aquafeed, width = 5, height = 5, units = "in", dpi = 300)

#------------------- 2. Biomass removal ---------------------------------------
# Forage catch per tonne farmed = fifo.
# Associated discards = fifo x forage bycatch rate.
# Composition of discards is unknown, so biomass is a total only.
forage_bycatch <- read_csv(
  file.path(proj, "results/4-fishing-pressures/forage_bycatch_per_tonne_R1.csv"),
  show_col_types = FALSE)
forage_bycatch # by catch rate: 7 % (1-30 %)

aquafeed_biomass <- fifo %>%
  mutate(
    mid = fifo_mid * (1 + forage_bycatch$mid),
    low = fifo_low * (1 + forage_bycatch$low),
    high = fifo_high * (1 + forage_bycatch$high))

# Catch and bycatch components, for optional stacked display.
aquafeed_biomass_parts <- bind_rows(
  fifo %>%
    transmute(seafood, component = "forage catch",
              mid = fifo_mid, low = fifo_low, high = fifo_high),
  fifo %>%
    transmute(seafood, component = "bycatch",
              mid = fifo_mid * forage_bycatch$mid,
              low = fifo_low * forage_bycatch$low,
              high = fifo_high * forage_bycatch$high)) %>%
  mutate(seafood = factor(seafood, levels = seafood_levels))

aquafeed_biomass_range <- ggplot(
  aquafeed_biomass,
  aes(x = mid, xmin = low, xmax = high, y = seafood)) +
  geom_pointrange() +
  theme_classic() +
  labs(x = "biomass removal - aquafeed (t per t farmed)", y = "")
aquafeed_biomass_range

ggsave(
  file.path(fig_dir, "aquafeed_biomass_range_per_tonne_R1.png"),
  aquafeed_biomass_range, width = 6, height = 3.5, units = "in", dpi = 300)

#------------------- 3. Write pressure table ----------------------------------
# Distinct pressure names so farming habitat/ghg rows are not overwritten.
aquafeed_habitat_rows <- aquafeed_habitat %>%
  transmute(
    pressure = "habitat_aquafeed",
    seafood = as.character(seafood),
    production = "farming",
    grid = "reallocated",
    component = "total",
    habitat = as.character(habitat),
    taxon = NA_character_,
    unit = "km2 per tonne",
    mid, low, high)

aquafeed_biomass_rows <- aquafeed_biomass %>%
  transmute(
    pressure = "biomass_aquafeed",
    seafood = as.character(seafood),
    production = "farming",
    grid = "watson",
    component = "total",
    habitat = NA_character_,
    taxon = NA_character_,
    unit = "t per t farmed",
    mid, low, high)

write_pressure_rows(bind_rows(aquafeed_habitat_rows, aquafeed_biomass_rows))

message(
  "Aquafeed habitat overall (km2/t), mid:\n",
  paste(capture.output(print(
    aquafeed_habitat_overall %>%
      dplyr::select(seafood, mid, low, high) %>%
      arrange(seafood),
    n = Inf)), collapse = "\n"))
message(
  "Aquafeed biomass (t/t farmed), mid:\n",
  paste(capture.output(print(
    aquafeed_biomass %>%
      dplyr::select(seafood, mid, low, high) %>%
      arrange(seafood),
    n = Inf)), collapse = "\n"))
