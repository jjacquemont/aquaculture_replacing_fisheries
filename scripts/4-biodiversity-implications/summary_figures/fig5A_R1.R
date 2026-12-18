# Fig 5A (R1): habitat-disruption heatmaps
# Main: Capture fisheries | Mariculture (on-farm) | Mariculture (aquafeed)
# SI: four panels including Mariculture (seeding)
# Habitats ordered shallow -> deep (shallow at top).
# Display names use "surface waters" / "deep waters" (not pelagic / pelagic deep).

library(tidyverse)
library(patchwork)

#-------------------- 0. Setup -------------------------------------------------
proj <- "/home/jacquemont/aquaculture_replacing_fisheries"
pressure_path <- file.path(proj, "results/4-fishing-pressures/pressure_per_tonne_R1.csv")
fig_dir <- file.path(proj, "graphs/impacts/R1/summary")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

seafood_levels <- c(
  "Tunas", "Marine fishes", "Salmonids", "Bivalves", "Crustaceans", "Shrimps")

# Farming labels -> Watson / forage codes
habitat_crosswalk <- c(
  "beach" = "beach",
  "coral" = "coral-reef",
  "hard deep" = "d-h-bottom",
  "hard shelf" = "hard-shelf",
  "hard slope" = "hard-slope",
  "intertidal mud" = "inttidalmud",
  "kelp forest" = "kelp",
  "mangroves" = "mangroves",
  "overall" = "overall",
  "pelagic" = "surface-waters",
  "pelagic deep" = "deep-waters",
  "rocky intertidal" = "rky-intidal",
  "rocky reef" = "rocky-reef",
  "salt marsh" = "salt-marsh",
  "seagrass" = "seagrass",
  "seamounts" = "seamounts",
  "shallow soft" = "s-t-s-bottom",
  "soft deep" = "d-s-benthic",
  "soft shelf" = "soft-shelf",
  "soft slope" = "soft-slope",
  "susp feeder reef" = "suspension-reef")

# Watson codes -> display names (surface / deep waters kept)
habitat_labels <- setNames(names(habitat_crosswalk), unname(habitat_crosswalk))
habitat_labels[["surface-waters"]] <- "surface waters"
habitat_labels[["deep-waters"]] <- "deep waters"

# Shallow -> deep (first = shallow). Plot with rev() so shallow is at top.
habitat_name_levels <- c(
  "mangroves", "salt marsh", "beach", "rocky intertidal", "intertidal mud",
  "seagrass", "kelp forest", "coral", "rocky reef", "susp feeder reef",
  "shallow soft", "soft shelf", "hard shelf",
  "soft slope", "hard slope", "seamounts",
  "soft deep", "hard deep",
  "surface waters", "deep waters")

clean_lab <- \(x) sub(
  "^(-?)0\\.", "\\1.",
  format(x, drop0trailing = TRUE, trim = TRUE, scientific = FALSE))

pressure <- read_csv(pressure_path, show_col_types = FALSE) %>%
  mutate(
    seafood = factor(seafood, levels = seafood_levels),
    across(c(habitat, taxon, grid, component), as.character))

#-------------------- 1. Habitat tables ---------------------------------------
hab_fish <- pressure %>%
  filter(pressure == "habitat", production == "fishing",
         grid == "reallocated", !is.na(habitat), habitat != "overall") %>%
  transmute(seafood, habitat, mid) %>%
  mutate(
    habitat = coalesce(unname(habitat_labels[habitat]), habitat),
    seafood = factor(seafood, levels = seafood_levels),
    habitat = factor(habitat, levels = habitat_name_levels)) %>%
  complete(
    seafood = factor(seafood_levels, levels = seafood_levels),
    habitat = factor(habitat_name_levels, levels = habitat_name_levels),
    fill = list(mid = 0)) %>%
  mutate(panel = "Capture fisheries")

hab_farms <- pressure %>%
  filter(pressure == "habitat", production == "farming",
         !is.na(habitat), habitat != "overall") %>%
  transmute(
    seafood,
    habitat = ifelse(habitat %in% names(habitat_crosswalk),
                     unname(habitat_crosswalk[habitat]), habitat),
    mid) %>%
  mutate(
    habitat = coalesce(unname(habitat_labels[habitat]), habitat),
    seafood = factor(seafood, levels = seafood_levels),
    habitat = factor(habitat, levels = habitat_name_levels)) %>%
  complete(
    seafood = factor(seafood_levels, levels = seafood_levels),
    habitat = factor(habitat_name_levels, levels = habitat_name_levels),
    fill = list(mid = 0)) %>%
  mutate(panel = "Mariculture (on-farm)")

hab_aqua <- pressure %>%
  filter(pressure == "habitat_aquafeed",
         !is.na(habitat), habitat != "overall") %>%
  transmute(seafood, habitat, mid) %>%
  mutate(
    habitat = coalesce(unname(habitat_labels[habitat]), habitat),
    seafood = factor(seafood, levels = seafood_levels),
    habitat = factor(habitat, levels = habitat_name_levels)) %>%
  complete(
    seafood = factor(seafood_levels, levels = seafood_levels),
    habitat = factor(habitat_name_levels, levels = habitat_name_levels),
    fill = list(mid = 0)) %>%
  mutate(panel = "Mariculture (aquafeed)")

hab_seed <- pressure %>%
  filter(pressure == "habitat_seeding",
         !is.na(habitat), habitat != "overall") %>%
  transmute(seafood, habitat, mid) %>%
  mutate(
    habitat = coalesce(unname(habitat_labels[habitat]), habitat),
    seafood = factor(seafood, levels = seafood_levels),
    habitat = factor(habitat, levels = habitat_name_levels)) %>%
  complete(
    seafood = factor(seafood_levels, levels = seafood_levels),
    habitat = factor(habitat_name_levels, levels = habitat_name_levels),
    fill = list(mid = 0)) %>%
  mutate(panel = "Mariculture (seeding)")

#-------------------- 2. Fig 5A: one panel each, independent fill legends -----
# Separate plots so each panel has its own fill scale; combine with patchwork.
# Main order: fishing | on-farm | aquafeed
theme_hab_heat <- theme_classic() +
  theme(
    axis.text.x = element_text(angle = 40, hjust = 0),
    axis.line.y = element_blank(),
    axis.line.x = element_blank(),
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 10, hjust = 0.5))

plot_hab_heat_fish <- ggplot(hab_fish, aes(x = seafood, y = habitat, fill = na_if(mid, 0))) +
  geom_tile(color = "white") +
  scale_fill_viridis_c(
    name = expression(km^2~eq~tonne^-1), option = "magma",
    begin = 1, end = 0.15,
    trans = "sqrt", na.value = "grey92", labels = clean_lab) +
  scale_y_discrete(limits = rev(habitat_name_levels)) +
  scale_x_discrete(position = "top") +
  theme_hab_heat +
  labs(x = "", y = "", title = "Capture fisheries")

plot_hab_heat_farms <- ggplot(hab_farms, aes(x = seafood, y = habitat, fill = na_if(mid, 0))) +
  geom_tile(color = "white") +
  scale_fill_viridis_c(
    name = expression(km^2~eq~tonne^-1),
    option = "magma", begin = 1, end = 0.15,
    trans = "sqrt", na.value = "grey92", labels = clean_lab) +
  scale_y_discrete(limits = rev(habitat_name_levels)) +
  scale_x_discrete(position = "top") +
  theme_hab_heat +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank()) +
  labs(x = "", y = "", title = "Mariculture (on-farm)")

plot_hab_heat_aquafeed <- ggplot(hab_aqua, aes(x = seafood, y = habitat, fill = na_if(mid, 0))) +
  geom_tile(color = "white") +
  scale_fill_viridis_c(
    name = expression(km^2~eq~tonne^-1),
    option = "magma", begin = 1, end = 0.15,
    trans = "sqrt", na.value = "grey92", labels = clean_lab) +
  scale_y_discrete(limits = rev(habitat_name_levels)) +
  scale_x_discrete(position = "top") +
  theme_hab_heat +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank()) +
  labs(x = "", y = "", title = "Mariculture (aquafeed)")

plot_hab_heat_seeding <- ggplot(hab_seed, aes(x = seafood, y = habitat, fill = na_if(mid, 0))) +
  geom_tile(color = "white") +
  scale_fill_viridis_c(
    name = expression(km^2~eq~tonne^-1),
    option = "magma", begin = 1, end = 0.15,
    trans = "sqrt", na.value = "grey92", labels = clean_lab) +
  scale_y_discrete(limits = rev(habitat_name_levels)) +
  scale_x_discrete(position = "top") +
  theme_hab_heat +
  labs(x = "", y = "", title = "Mariculture (seeding)")

fig5A <- plot_hab_heat_fish + plot_hab_heat_farms + plot_hab_heat_aquafeed +
  plot_layout(nrow = 1)
fig5A

ggsave(
  file.path(fig_dir, "fig5A_habitat_heatmap_R1.png"),
  fig5A, width = 14, height = 6.5, units = "in", dpi = 300)

#-------------------- 3. SI: four panels (+ seeding) --------------------------
fig5A_si <- plot_hab_heat_fish + plot_hab_heat_farms +
  plot_hab_heat_aquafeed + plot_hab_heat_seeding +
  plot_layout(nrow = 1)
fig5A_si

ggsave(
  file.path(fig_dir, "fig5A_SI_four_panels_R1.png"),
  fig5A_si, width = 18, height = 6.5, units = "in", dpi = 300)

message("Wrote Fig 5A (+ SI four panels) to ", fig_dir)
