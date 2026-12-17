# Summary figures: farming vs fishery pressures per tonne (R1).
#
# (i) Dot + range for the five main pressures
#     - summed subelements vs subelements + total
#     - facet by seafood, and facet by pressure
# (ii) Habitat disruption (by habitat) and biomass extraction (by taxa)
#     - heatmap panels (fishing | farming), difference heatmap
#     - stacked bars filled by seafood
#
# Inputs:
#   results/4-fishing-pressures/pressure_per_tonne_R1.csv
#   (land from mariculture_impact/4_land_requirements.R: aquafeed + farms)
# Fishing habitat uses grid = reallocated only.
# Range aggregation for summed subelements: sum of mids / lows / highs.

library(tidyverse)
library(cowplot)

#-------------------- 0. Setup -------------------------------------------------
proj <- "/home/jacquemont/aquaculture_replacing_fisheries"
pressure_path <- file.path(proj, "results/4-fishing-pressures/pressure_per_tonne_R1.csv")
fig_dir <- file.path(proj, "graphs/impacts/R1/summary")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

seafood_levels <- c("Tunas", "Marine fishes", "Salmonids", "Bivalves", "Crustaceans", "Shrimps")
pressure_levels <- c("ghg", "nutrients", "land", "biomass","habitat")
pressure_labels <- c(
  habitat = "Habitat disruption", biomass = "Biomass extraction", ghg = "GHG",
  nutrients = "Nutrient pollution", land = "Land use")
pressure_units <- c(
  habitat = "km2 per t", biomass = "t per t",
  ghg = "t CO2e per t", nutrients = "kg per t",
  land = "km2 per t")

# Habitat name crosswalk: farming on-farm labels -> Watson / forage codes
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

habitat_levels <- c(
  "mangroves", "salt-marsh", "coral-reef", "seagrass", "d-h-bottom", "beach",
  "inttidalmud", "seamounts", "rky-intidal", "hard-shelf", "hard-slope",
  "rocky-reef", "kelp", "d-s-benthic", "suspension-reef", "s-t-s-bottom",
  "soft-slope", "soft-shelf", "deep-waters", "surface-waters")

# Watson / forage codes -> readable farming-style names (inverse of crosswalk).
habitat_labels <- setNames(names(habitat_crosswalk), unname(habitat_crosswalk))
habitat_name_levels <- unname(habitat_labels[habitat_levels])

seafood_colours <- c(
  "Salmonids" = "#01665e", "Marine fishes" = "#c7eae5", "Tunas" = "#80cdc1",
  "Crustaceans" = "#dfc27d", "Bivalves" = "#bf812d", "Shrimps" = "#8c510a")

# Same palette as substitution Fig1C (farmed = steelblue, fished = tan).
production_colours <- c(fishing = "steelblue", farming = "#bf812d")

## load pressure summary table
pressure <- read_csv(pressure_path, show_col_types = FALSE) %>%
  mutate(seafood = factor(seafood, levels = seafood_levels),
    across(c(habitat, taxon, grid, component), as.character)) %>%
  
  ## keep only N+P for nutrient pollution and attribute it to on-farm
  filter(!component %in% c("N", "P")) %>%
  mutate(component = case_when(
    pressure == "nutrients" & component == "N+P" ~ "farms",
    TRUE ~ component))

## level 1 of sensitivity analyses: reallocated grid
pressure_s1 <- pressure %>% filter(grid=="reallocated")

#-------------------- 1. Re-arrange pressure table to fit graphical needs ------------------------
# Overall habitat intensities (one value per seafood x source).
habitat_overall <- bind_rows(
  pressure %>%
    filter(pressure == "habitat", production == "fishing",
           grid == "reallocated", habitat == "overall") %>%
    transmute(seafood, production, subelement = "total",
              mid, low, high),
  pressure %>%
    filter(pressure == "habitat", production == "farming",
           habitat == "overall") %>%
    transmute(seafood, production, subelement = "farms",
              mid, low, high),
  pressure %>%
    filter(pressure == "habitat_aquafeed", production == "farming",
           habitat == "overall") %>%
    transmute(seafood, production, subelement = "aquafeed",
              mid, low, high),
  pressure %>%
    filter(pressure == "habitat_seeding", production == "farming",
           habitat == "overall") %>%
    transmute(seafood, production, subelement = "seeding",
              mid, low, high)) %>%
  mutate(pressure = "habitat")

# Fishing has no farms/aquafeed/seeding rows; farming total = sum of three.
habitat_farm_total <- habitat_overall %>%
  filter(production == "farming", subelement != "total") %>%
  group_by(seafood, production, pressure) %>%
  summarise(mid = sum(mid), low = sum(low), high = sum(high), .groups = "drop") %>%
  mutate(subelement = "total")

habitat_fish_parts <- habitat_overall %>%
  filter(production == "fishing") %>%
  # Mirror farming subelement rows at 0 so dodge layout stays aligned.
  bind_rows(
    crossing(
      seafood = factor(seafood_levels, levels = seafood_levels),
      production = "fishing",
      pressure = "habitat",
      subelement = c("farms", "aquafeed", "seeding"),
      mid = 0, low = 0, high = 0))

habitat_dot <- bind_rows(
  habitat_fish_parts,
  habitat_overall %>% filter(production == "farming", subelement != "total"),
  habitat_farm_total,
  habitat_overall %>% filter(production == "fishing", subelement == "total"))

# Biomass: fishing = landed (1 t/t) + bycatch; farming = aquafeed + seeding.
biomass_fish <- pressure %>%
  filter(pressure == "biomass", production == "fishing") %>%
  filter(
    (component == "landed" & is.na(taxon)) |
      (component == "bycatch")) %>%
  group_by(seafood, production) %>%
  summarise(mid = sum(mid), low = sum(low), high = sum(high), .groups = "drop") %>%
  mutate(pressure = "biomass", subelement = "total")

biomass_fish_landed <- pressure %>%
  filter(pressure == "biomass", production == "fishing",
         component == "landed", is.na(taxon)) %>%
  transmute(seafood, production, pressure = "biomass",
            subelement = "targeted", mid, low, high)

biomass_fish_bycatch <- pressure %>%
  filter(pressure == "biomass", production == "fishing",
         component == "bycatch") %>%
  transmute(seafood, production, pressure = "biomass",
            subelement = "bycatch", mid, low, high)

biomass_aquafeed <- pressure %>%
  filter(pressure == "biomass_aquafeed") %>%
  transmute(seafood, production, pressure = "biomass",
            subelement = "aquafeed", mid, low, high)

biomass_seeding <- pressure %>%
  filter(pressure == "biomass_seeding") %>%
  transmute(seafood, production, pressure = "biomass",
            subelement = "seeding", mid, low, high)

biomass_farm_total <- bind_rows(biomass_aquafeed, biomass_seeding) %>%
  group_by(seafood, production, pressure) %>%
  summarise(mid = sum(mid), low = sum(low), high = sum(high), .groups = "drop") %>%
  mutate(subelement = "total")

# Align subelements across productions for dodged display.
biomass_dot <- bind_rows(
  biomass_fish,
  biomass_fish_landed,
  biomass_fish_bycatch,
  biomass_aquafeed,
  biomass_seeding,
  biomass_farm_total,
  # Zeros so farming shows targeted/bycatch/farms and fishing shows aquafeed/seeding.
  crossing(
    seafood = factor(seafood_levels, levels = seafood_levels),
    production = "farming", pressure = "biomass",
    subelement = c("targeted", "bycatch", "farms"),
    mid = 0, low = 0, high = 0),
  crossing(
    seafood = factor(seafood_levels, levels = seafood_levels),
    production = "fishing", pressure = "biomass",
    subelement = c("aquafeed", "seeding", "farms"),
    mid = 0, low = 0, high = 0))

# GHG: farms + aquafeed from pressure table; seeding absent (0); keep total.
ghg_dot <- bind_rows(
  pressure %>%
    filter(pressure == "ghg", component %in% c("farms", "aquafeed", "total")) %>%
    transmute(seafood, production, pressure = "ghg",
              subelement = component, mid, low, high),
  crossing(
    seafood = factor(seafood_levels, levels = seafood_levels),
    production = "farming", pressure = "ghg",
    subelement = "seeding", mid = 0, low = 0, high = 0),
  crossing(
    seafood = factor(seafood_levels, levels = seafood_levels),
    production = "fishing", pressure = "ghg",
    subelement = c("farms", "aquafeed", "seeding"),
    mid = 0, low = 0, high = 0))

# Nutrients: on-farm only; aquafeed/seeding = 0; total = farms.
nutrients_farm <- pressure %>%
  filter(pressure == "nutrients", production == "farming", component == "farms")

nutrients_dot <- bind_rows(
  nutrients_farm %>%
    transmute(seafood, production, pressure = "nutrients",
              subelement = "farms", mid, low, high),
  nutrients_farm %>%
    transmute(seafood, production, pressure = "nutrients",
              subelement = "total", mid, low, high),
  crossing(
    seafood = factor(seafood_levels, levels = seafood_levels),
    production = "farming", pressure = "nutrients",
    subelement = c("aquafeed", "seeding"),
    mid = 0, low = 0, high = 0),
  crossing(
    seafood = factor(seafood_levels, levels = seafood_levels),
    production = "fishing", pressure = "nutrients",
    subelement = c("farms", "aquafeed", "seeding", "total"),
    mid = 0, low = 0, high = 0))

land_farming <- pressure %>%
  filter(pressure == "land", production == "farming") %>%
  transmute(
    seafood, production, pressure = "land",
    subelement = component, mid, low, high)

land_dot <- bind_rows(
  land_farming,
  # seeding absent for land use
  crossing(
    seafood = factor(seafood_levels, levels = seafood_levels),
    production = "farming", pressure = "land",
    subelement = "seeding", mid = 0, low = 0, high = 0),
  crossing(
    seafood = factor(seafood_levels, levels = seafood_levels),
    production = "fishing", pressure = "land",
    subelement = c("aquafeed", "farms", "seeding", "total"),
    mid = 0, low = 0, high = 0))

dot_all <- bind_rows(habitat_dot, biomass_dot, ghg_dot, nutrients_dot, land_dot) %>%
  mutate(
    seafood = factor(seafood, levels = seafood_levels),
    production = factor(production, levels = c("fishing", "farming")),
    pressure = factor(pressure, levels = pressure_levels),
    pressure_lab = factor(
      unname(pressure_labels[as.character(pressure)]),
      levels = unname(pressure_labels)),
    unit = unname(pressure_units[as.character(pressure)]))

# Summed version: one row per pressure x seafood x production.
dot_summed <- dot_all %>%
  filter(subelement == "total") %>%
  distinct(seafood, production, pressure, pressure_lab, unit, mid, low, high) %>%
  # flag pressures that are not generated by a production type to represent them differently
   mutate(
    is_absent = production == "fishing" & pressure %in% c("nutrients", "land"),
    fill_key = if_else(is_absent, "absent", as.character(production)))


# Subelement display levels (labels appear as strip / y labels).
farm_share_levels <- c("farms", "aquafeed", "seeding")
habitat_sub_levels <- c("farms", "aquafeed", "seeding", "total")
biomass_sub_levels <- c("targeted", "bycatch", "farms", "aquafeed", "seeding", "total")
land_sub_levels <- c("aquafeed", "farms", "seeding", "total")
ghg_sub_levels <- c("farms", "aquafeed", "seeding", "total")
nutrients_sub_levels <- c("farms", "aquafeed", "seeding", "total")

dot_sub <- bind_rows(
  dot_all %>%
    filter(pressure == "habitat", subelement %in% habitat_sub_levels) %>%
    mutate(subelement = factor(subelement, levels = habitat_sub_levels)),
  dot_all %>%
    filter(pressure == "biomass", subelement %in% biomass_sub_levels) %>%
    mutate(subelement = factor(subelement, levels = biomass_sub_levels)),
  dot_all %>%
    filter(pressure == "land", subelement %in% land_sub_levels) %>%
    mutate(subelement = factor(subelement, levels = land_sub_levels)),
  dot_all %>%
    filter(pressure == "ghg", subelement %in% ghg_sub_levels) %>%
    mutate(subelement = factor(subelement, levels = ghg_sub_levels)),
  dot_all %>%
    filter(pressure == "nutrients", subelement %in% nutrients_sub_levels) %>%
    mutate(subelement = factor(subelement, levels = nutrients_sub_levels))) %>%
  mutate(sub_lab = as.character(subelement))

#-------------------- 2. Dot + range plots ------------------------------------
##------------------- data prep ----------------------
dot_summed <- bind_rows(
  # Habitat fishing: already an overall total
  pressure %>%
    filter(pressure == "habitat", production == "fishing",
           grid == "reallocated", habitat == "overall") %>%
    transmute(seafood, production, pressure = "habitat", mid, low, high),
  # Habitat farming: farms + aquafeed + seeding overall
  pressure %>%
    filter(
      (pressure == "habitat" & production == "farming" & habitat == "overall") |
        (pressure == "habitat_aquafeed" & habitat == "overall") |
        (pressure == "habitat_seeding" & habitat == "overall")) %>%
    group_by(seafood) %>%
    summarise(mid = sum(mid), low = sum(low), high = sum(high), .groups = "drop") %>%
    mutate(production = "farming", pressure = "habitat"),
  # Biomass fishing: landed (no taxon) + bycatch
  pressure %>%
    filter(pressure == "biomass", production == "fishing",
           (component == "landed" & is.na(taxon)) | component == "bycatch") %>%
    group_by(seafood) %>%
    summarise(mid = sum(mid), low = sum(low), high = sum(high), .groups = "drop") %>%
    mutate(production = "fishing", pressure = "biomass"),
  # Biomass farming: aquafeed + seeding
  pressure %>%
    filter(pressure %in% c("biomass_aquafeed", "biomass_seeding")) %>%
    group_by(seafood) %>%
    summarise(mid = sum(mid), low = sum(low), high = sum(high), .groups = "drop") %>%
    mutate(production = "farming", pressure = "biomass"),
  # GHG: already total
  pressure %>%
    filter(pressure == "ghg", component == "total") %>%
    transmute(seafood, production, pressure = "ghg", mid, low, high),
  # Nutrients: farming on-farm only; fishing absent
  pressure %>%
    filter(pressure == "nutrients", component == "farms") %>%
    transmute(seafood, production, pressure = "nutrients", mid, low, high),
  crossing(seafood = seafood_levels, production = "fishing",
           pressure = "nutrients", mid = 0, low = 0, high = 0),
  # Land: farming total; fishing absent
  pressure %>%
    filter(pressure == "land", component == "total") %>%
    transmute(seafood, production, pressure = "land", mid, low, high),
  crossing(seafood = seafood_levels, production = "fishing",
           pressure = "land", mid = 0, low = 0, high = 0)) %>%
  mutate(
    seafood = factor(seafood, levels = seafood_levels),
    production = factor(production, levels = c("fishing", "farming")),
    pressure = factor(pressure, levels = pressure_levels),
    pressure_lab = unname(pressure_labels[as.character(pressure)]),
    unit = unname(pressure_units[as.character(pressure)]),
    is_absent = production == "fishing" & pressure %in% c("nutrients", "land"),
    fill_key = if_else(is_absent, "absent", as.character(production)),
    facet_lab = factor(
      paste0(as.character(pressure_lab), "\n(", unit, ")"),
      levels = paste0(
        unname(pressure_labels[pressure_levels]),
        "\n(", unname(pressure_units[pressure_levels]), ")")))

dodge_summed <- position_dodge(width = 0.6, orientation = "y", reverse = TRUE)

theme_summary <- theme_classic() +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(face = "bold", size = 10),
    legend.position = "bottom",
    axis.ticks.y = element_blank())

## ------------- figure 4A --------------------
plot_summed_by_seafood <- ggplot(dot_summed , # remove non-existing pressures
  aes(x = mid, xmin = low, xmax = high, y = seafood,
      group = production, fill = production)) +
  geom_vline(xintercept = 0, linewidth = 0.1,  colour = "black",linetype="dashed") +
  geom_linerange(position = dodge_summed,colour="black") +
  geom_point(size = 2, position = dodge_summed,shape=21) +
  scale_y_discrete(limits = rev(seafood_levels)) +
  scale_x_continuous(labels = \(x) sub("^(-?)0\\.", "\\1.",
                                       format(x, drop0trailing = TRUE, trim = TRUE, scientific = FALSE))) +
  scale_colour_manual(values = c(production_colours, absent = NA),
    guide = "none") +
  scale_fill_manual(values = c(production_colours, absent = NA)) +
  #scale_shape_manual(values = c(21,24)) +
  facet_wrap(~ facet_lab, scales = "free_x", nrow = 1, axes = "all", axis.labels = "all") +
  theme_classic() +
  theme(strip.background = element_blank(),
        strip.text = element_text(size = 10),
        #axis.line.y = element_blank(),
        axis.text.y  = element_text(size = 10),
        legend.text     = element_text(size = 12),   # labels
        legend.key.size = unit(1, "cm")) +
  labs(x = NULL, y = "", colour = "",fill="")
plot_summed_by_seafood

ggsave(
  file.path(fig_dir, "summary_range_summed_by_seafood_R1.png"),
  plot_summed_by_seafood, width = 14, height = 4.5, units = "in", dpi = 300)

#--------- 4. One facet per pressure with sub pressure elements ---------
# One facet per main pressure. Within each facet: one row per subelement,
# grouped by seafood (seafood major groups on y). Hollow dots when fishing
# has no real pressure for that element.
dodge_y <- position_dodge(width = 0.6, orientation = "y", reverse = TRUE)

row_levels_for <- function(sub_levels) {
  rev(as.vector(t(outer(seafood_levels, sub_levels, paste, sep = " | "))))
}

make_sub_rows <- function(df, sub_levels) {
  df %>%
    mutate(
      row_id = factor(
        paste(seafood, sub_lab, sep = " | "),
        levels = row_levels_for(sub_levels)))
}

dot_sub_display <- bind_rows(
  make_sub_rows(
    dot_sub %>% filter(pressure == "habitat", subelement %in% habitat_sub_levels),
    habitat_sub_levels),
  make_sub_rows(
    dot_sub %>% filter(pressure == "biomass", subelement %in% biomass_sub_levels),
    biomass_sub_levels),
  make_sub_rows(
    dot_sub %>% filter(pressure == "land", subelement %in% land_sub_levels),
    land_sub_levels),
  make_sub_rows(
    dot_sub %>% filter(pressure %in% c("ghg", "nutrients"), subelement == "total"),
    "total")) %>%
  mutate(
    is_absent = production == "fishing" & (
      pressure %in% c("nutrients", "land") |
        (pressure == "habitat" & sub_lab %in% c("farms", "aquafeed", "seeding")) |
        (pressure == "biomass" & sub_lab %in% c("aquafeed", "seeding")) |
        (pressure == "land")),
    fill_key = if_else(is_absent, "absent", as.character(production)),
    pressure_lab = factor(pressure_lab, levels = unname(pressure_labels)),
    # character so each pressure facet only keeps its own y rows
    row_id = as.character(row_id))

# Build one panel per pressure so y-order stays seafood-grouped within that pressure.
plot_pressure_panel <- function(press_lab, sub_levels) {
  df <- dot_sub_display %>%
    filter(pressure_lab == press_lab) %>%
    mutate(
      row_id = factor(row_id, levels = row_levels_for(sub_levels)),
      prod_dodge = factor(production, levels = c("fishing", "farming")))
  ggplot(
    df,
    aes(x = mid, xmin = low, xmax = high, y = row_id,
        group = prod_dodge, colour = production, fill = fill_key)) +
    geom_vline(xintercept = 0, linewidth = 0.2, colour = "grey70") +
    geom_linerange(position = dodge_y) +
    geom_point(shape = 21, size = 1.8, position = dodge_y) +
    scale_colour_manual(
      values = production_colours,
      breaks = c("fishing", "farming")) +
    scale_fill_manual(
      values = c(production_colours, absent = NA),
      guide = "none") +
    theme_summary +
    theme(
      axis.ticks.y = element_blank(),
      axis.text.y = element_text(size = 6),
      legend.position = "none") +
    labs(x = NULL, y = "", title = press_lab)
}

plot_sub_by_pressure_facets <- plot_grid(
  plot_pressure_panel("Habitat disruption", habitat_sub_levels),
  plot_pressure_panel("Biomass extraction", biomass_sub_levels),
  plot_pressure_panel("GHG", "total"),
  plot_pressure_panel("Nutrient pollution", "total"),
  plot_pressure_panel("Land use", land_sub_levels),
  nrow = 1, align = "h", axis = "tb",
  rel_widths = c(1.35, 1.35, 0.85, 0.85, 1.1))

legend_sub <- get_legend(
  plot_pressure_panel("GHG", "total") +
    theme(legend.position = "bottom") +
    labs(colour = ""))

plot_sub_by_pressure_facets <- plot_grid(
  plot_sub_by_pressure_facets, legend_sub,
  ncol = 1, rel_heights = c(1, 0.06))
plot_sub_by_pressure_facets

ggsave(
  file.path(fig_dir, "summary_range_subelements_by_pressure_facets_R1.png"),
  plot_sub_by_pressure_facets, width = 16, height = 9, units = "in", dpi = 300)

# Habitat/biomass subelements: one row each so labels stay with the right pressure.
range_hab_bio <- function(df) {
  ggplot(
    df,
    aes(x = mid, xmin = low, xmax = high, y = seafood, colour = production)) +
    geom_vline(xintercept = 0, linewidth = 0.2, colour = "grey70") +
    geom_pointrange(position = position_dodge(width = 0.55), size = 0.3) +
    facet_wrap(~ panel, scales = "free_x", nrow = 1) +
    scale_colour_manual(values = production_colours) +
    theme_summary +
    labs(x = NULL, y = "", colour = "")
}

dot_sub_hab <- dot_sub %>%
  filter(pressure == "habitat", subelement %in% habitat_sub_levels) %>%
  mutate(panel = factor(
    paste("Habitat:", subelement),
    levels = paste("Habitat:", habitat_sub_levels)))

dot_sub_bio <- dot_sub %>%
  filter(pressure == "biomass", subelement %in% biomass_sub_levels) %>%
  mutate(panel = factor(
    paste("Biomass:", subelement),
    levels = paste("Biomass:", biomass_sub_levels)))

plot_sub_hab_bio <- plot_grid(
  range_hab_bio(dot_sub_hab) + theme(legend.position = "none"),
  range_hab_bio(dot_sub_bio) + labs(x = "impact per tonne"),
  ncol = 1, rel_heights = c(1, 1.05), align = "v")

ggsave(
  file.path(fig_dir, "summary_range_subelements_habitat_biomass_R1.png"),
  plot_sub_hab_bio, width = 13, height = 7, units = "in", dpi = 300)

# Subelements x seafood: one panel per seafood x pressure, y = subelement label.
dot_sub_seafood <- bind_rows(
  dot_sub %>%
    filter(pressure == "habitat") %>%
    mutate(row_id = factor(as.character(sub_lab), levels = rev(habitat_sub_levels))),
  dot_sub %>%
    filter(pressure == "biomass") %>%
    mutate(row_id = factor(as.character(sub_lab), levels = rev(biomass_sub_levels))),
  dot_sub %>%
    filter(pressure == "land") %>%
    mutate(row_id = factor(as.character(sub_lab), levels = rev(land_sub_levels))),
  dot_sub %>%
    filter(pressure %in% c("ghg", "nutrients"), subelement == "total") %>%
    mutate(row_id = factor("total", levels = "total"))) %>%
  mutate(pressure_lab = factor(pressure_lab, levels = unname(pressure_labels)))

dot_sub_seafood_panels <- dot_sub_seafood %>%
  mutate(
    panel = factor(
      paste(pressure_lab, seafood, sep = " | "),
      levels = as.vector(t(outer(
        unname(pressure_labels), seafood_levels, paste, sep = " | ")))))

plot_sub_facet_seafood <- ggplot(
  dot_sub_seafood_panels,
  aes(x = mid, xmin = low, xmax = high, y = row_id, colour = production)) +
  geom_vline(xintercept = 0, linewidth = 0.2, colour = "grey70") +
  geom_pointrange(position = position_dodge(width = 0.55), size = 0.28) +
  facet_wrap(~ panel, scales = "free", ncol = 6) +
  scale_colour_manual(values = production_colours) +
  theme_summary +
  labs(x = "impact per tonne", y = "", colour = "")
plot_sub_facet_seafood

ggsave(
  file.path(fig_dir, "summary_range_subelements_by_seafood_R1.png"),
  plot_sub_facet_seafood, width = 14, height = 10, units = "in", dpi = 300)

# One panel per pressure x relevant subelement (no empty columns).
dot_sub_pressure <- bind_rows(
  dot_sub %>%
    filter(pressure == "habitat", subelement %in% habitat_sub_levels) %>%
    mutate(panel = factor(
      paste(pressure_lab, subelement, sep = " | "),
      levels = paste("Habitat disruption", habitat_sub_levels, sep = " | "))),
  dot_sub %>%
    filter(pressure == "biomass", subelement %in% biomass_sub_levels) %>%
    mutate(panel = factor(
      paste(pressure_lab, subelement, sep = " | "),
      levels = paste("Biomass extraction", biomass_sub_levels, sep = " | "))),
  dot_sub %>%
    filter(pressure == "land", subelement %in% land_sub_levels) %>%
    mutate(panel = factor(
      paste(pressure_lab, subelement, sep = " | "),
      levels = paste("Land use", land_sub_levels, sep = " | "))),
  dot_sub %>%
    filter(pressure %in% c("ghg", "nutrients"), subelement == "total") %>%
    mutate(panel = factor(
      paste(pressure_lab, "total", sep = " | "),
      levels = paste(unname(pressure_labels[c("ghg", "nutrients")]),
                     "total", sep = " | "))))

plot_sub_facet_pressure <- ggplot(
  dot_sub_pressure,
  aes(x = mid, xmin = low, xmax = high, y = seafood, colour = production)) +
  geom_vline(xintercept = 0, linewidth = 0.2, colour = "grey70") +
  geom_pointrange(position = position_dodge(width = 0.55), size = 0.3) +
  facet_wrap(~ panel, scales = "free_x", ncol = 5) +
  scale_colour_manual(values = production_colours) +
  theme_summary +
  labs(x = "impact per tonne", y = "", colour = "")

ggsave(
  file.path(fig_dir, "summary_range_subelements_by_pressure_R1.png"),
  plot_sub_facet_pressure, width = 14, height = 9, units = "in", dpi = 300)

#--------- 5. Fig 4B: stacked farms / aquafeed / seeding by pressure ---------
## ------------- data prep ------------
sub_colours <- c(
  farms = "#704214",
  aquafeed = "#bf812d",
  seeding = "#E97441")

stack_df_farming <- dot_sub %>%
  filter(production == "farming", sub_lab %in% farm_share_levels) %>%
  mutate(
    seafood = factor(seafood, levels = rev(seafood_levels)),
    sub_lab = factor(sub_lab, levels = rev(farm_share_levels)),
    facet_lab = factor(
      paste0(as.character(pressure_lab), "\n(", unit, ")"),
      levels = paste0(
        unname(pressure_labels[pressure_levels]),
        "\n(", unname(pressure_units[pressure_levels]), ")")))

## ------------- fig 4B (farming shares only) ------------
plot_stack_hab_bio <- ggplot(
  stack_df_farming,
  aes(y = seafood, x = mid, fill = sub_lab)) +
  geom_col(width = 0.4, color = "black", linewidth = 0.12) +
  facet_grid(~ facet_lab, scales = "free_x", switch = "y") +
  scale_fill_manual(values = sub_colours, name = "") +
  theme_classic() +
  scale_x_continuous(labels = \(x) sub("^(-?)0\\.", "\\1.",
                                       format(x, drop0trailing = TRUE, trim = TRUE, scientific = FALSE))) +
  theme(
    strip.background = element_blank(),
    strip.placement = "outside",
    strip.text = element_text(size = 10),
    axis.line.y = element_blank()) +
  labs(y = "", x = "impact per tonne")
plot_stack_hab_bio

ggsave(
  file.path(fig_dir, "summary_stacked_habitat_biomass_R1.png"),
  plot_stack_hab_bio, width = 12, height = 5, units = "in", dpi = 300)

## ------------- fig 4B variant: fishing total + farming stack ------------
# Fishing = single unstacked bar; farming = farms/aquafeed/seeding stack.
# Dodged via nudge (geom_col cannot dodge and stack in one layer).
fill_levels_both <- c("fishing", farm_share_levels)
fill_colours_both <- c(
  fishing = unname(production_colours[["fishing"]]),
  sub_colours)

stack_df_both <- bind_rows(
  stack_df_farming %>%
    mutate(
      production = "farming",
      sub_lab = factor(as.character(sub_lab), levels = fill_levels_both)),
  dot_summed %>%
    filter(production == "fishing") %>%
    transmute(
      seafood = factor(seafood, levels = rev(seafood_levels)),
      production = "fishing",
      sub_lab = factor("fishing", levels = fill_levels_both),
      mid,
      facet_lab))

plot_stack_fish_farm <- ggplot(
  stack_df_both,
  aes(y = seafood, x = mid, fill = sub_lab)) +
  geom_col(
    data = ~ filter(.x, production == "fishing"),
    width = 0.35, position = position_nudge(y = 0.18),
    color = "black", linewidth = 0.12) +
  geom_col(
    data = ~ filter(.x, production == "farming"),
    width = 0.35, position = position_nudge(y = -0.18),
    color = "black", linewidth = 0.12) +
  facet_grid(~ facet_lab, scales = "free_x", switch = "y") +
  scale_fill_manual(values = fill_colours_both, name = "") +
  theme_classic() +
  scale_x_continuous(labels = \(x) sub("^(-?)0\\.", "\\1.",
                                       format(x, drop0trailing = TRUE, trim = TRUE, scientific = FALSE))) +
  theme(
    strip.background = element_blank(),
    strip.placement = "outside",
    strip.text = element_text(size = 10),
    axis.line.y = element_blank(),
    legend.position = "bottom") +
  labs(y = "", x = "impact per tonne")
plot_stack_fish_farm

ggsave(
  file.path(fig_dir, "summary_stacked_fish_farm_shares_R1.png"),
  plot_stack_fish_farm, width = 12, height = 5.5, units = "in", dpi = 300)

#-------------------- 6. Habitat heatmaps + stacked ---------------------------
clean_lab <- \(x) sub("^(-?)0\\.", "\\1.",
                      format(x, drop0trailing = TRUE, trim = TRUE, scientific = FALSE))

scale_fill_viridis_c(labels = clean_lab) 
## ---------- fisheries: habitat pressures -----------
hab_fish <- pressure %>%
  filter(pressure == "habitat", production == "fishing",
         grid == "reallocated", !is.na(habitat), habitat != "overall") %>%
  transmute(seafood, production, subelement = "fishing",
            habitat, mid, low, high) %>%
  mutate(
    seafood = factor(seafood, levels = seafood_levels),
    habitat = factor(
      coalesce(unname(habitat_labels[as.character(habitat)]), as.character(habitat)),
      levels = habitat_name_levels))

## ---------- mariculture: habitat pressures by component and in total -----------
hab_farms <- pressure %>%
  filter(pressure == "habitat", production == "farming", !is.na(habitat),
         habitat != "overall") %>%
  transmute(
    seafood, production, subelement = "farms",
    habitat = ifelse(habitat %in% names(habitat_crosswalk),
                     unname(habitat_crosswalk[habitat]), habitat),
    mid, low, high) %>%
  mutate(
    seafood = factor(seafood, levels = seafood_levels),
    habitat = factor(
      coalesce(unname(habitat_labels[as.character(habitat)]), as.character(habitat)),
      levels = habitat_name_levels))

hab_aqua <- pressure %>%
  filter(pressure == "habitat_aquafeed", !is.na(habitat), habitat != "overall") %>%
  transmute(seafood, production, subelement = "aquafeed",
            habitat, mid, low, high) %>%
  mutate(
    seafood = factor(seafood, levels = seafood_levels),
    habitat = factor(
      coalesce(unname(habitat_labels[as.character(habitat)]), as.character(habitat)),
      levels = habitat_name_levels))

hab_seed <- pressure %>%
  filter(pressure == "habitat_seeding", !is.na(habitat), habitat != "overall") %>%
  transmute(seafood, production, subelement = "seeding",
            habitat, mid, low, high) %>%
  mutate(
    seafood = factor(seafood, levels = seafood_levels),
    habitat = factor(
      coalesce(unname(habitat_labels[as.character(habitat)]), as.character(habitat)),
      levels = habitat_name_levels))

hab_farm_by_habitat <- bind_rows(hab_farms, hab_aqua, hab_seed) %>%
  group_by(seafood, habitat) %>%
  summarise(mid = sum(mid), low = sum(low), high = sum(high), .groups = "drop") %>%
  mutate(
    production = "farming", subelement = "total",
    seafood = factor(seafood, levels = seafood_levels),
    habitat = factor(habitat, levels = habitat_name_levels))

# Shared fill scale across fishing / farming panels.
hab_fill_max <- max(c(hab_farm_by_habitat$mid, hab_fish$mid), na.rm = TRUE)

## ---------- heatmap for all mariculture components-----------
plot_hab_heat_farm <- ggplot(
  hab_farm_by_habitat, aes(x = seafood, y = habitat, fill = mid)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c(
    name = "km2 per tonne", option = "magma",
    begin = 0.95, end = 0.2, limits = c(0, hab_fill_max),
    trans = "sqrt",labels = clean_lab) +
  scale_y_discrete(limits = rev(habitat_name_levels)) +
  scale_x_discrete(position = "top") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 40, hjust = 0)) +
  labs(x = "", y = "", title = "Farming (farms + aquafeed + seeding)")
plot_hab_heat_farm

## ---------- heatmap for all fishery components-----------
plot_hab_heat_fish <- ggplot(
  hab_fish, aes(x = seafood, y = habitat, fill = mid)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c(
    name = expression(km^2~eq~tonne^-1), option = "magma",
    begin = 0.95, end = 0.2,
    trans = "sqrt",labels = clean_lab) +
  scale_y_discrete(limits = rev(habitat_name_levels)) +
  scale_x_discrete(position = "top") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 40, hjust = 0),
        axis.line.y = element_blank(),
        axis.line.x = element_blank(),
        legend.position = "bottom") +
  labs(x = "", y = "", title = "Capture Fisheries")
plot_hab_heat_fish


## ------------ heatmap, on-farm habitat disruption only ------------
plot_hab_heat_farms <- ggplot(
  hab_farms, aes(x = seafood, y = habitat, fill = mid)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c(
    name = expression(km^2~eq~tonne^-1), option = "magma",
    begin = 0.95, end = 0.2,
    trans = "sqrt",labels = clean_lab) +
  scale_y_discrete(limits = rev(habitat_name_levels)) +
  scale_x_discrete(position = "top") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 40, hjust = 0),
        axis.line.y = element_blank(),
        axis.line.x = element_blank(),
        legend.position = "bottom") +
  labs(x = "", y = "", title = "Mariculture (on-farm)")
plot_hab_heat_farms

ggsave(
  file.path(fig_dir, "habitat_heatmap_farms_only_R1.png"),
  plot_hab_heat_farms_only, width = 6.5, height = 6.5, units = "in", dpi = 300)

## ------------ heatmap, aquafeed habitat disruption only ------------
plot_hab_heat_aquafeed <- ggplot(
  hab_aqua, aes(x = seafood, y = habitat, fill = mid)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c(
    name = expression(km^2~eq~tonne^-1), option = "magma",
    begin = 0.95, end = 0.2,
    trans = "sqrt",labels = clean_lab) +
  scale_y_discrete(limits = rev(habitat_name_levels)) +
  scale_x_discrete(position = "top") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 40, hjust = 0),
        axis.line.y = element_blank(),
        axis.line.x = element_blank(),
        legend.position = "bottom") +
  labs(x = "", y = "", title = "Mariculture (aquafeed)")
plot_hab_heat_aquafeed


fig5_heatmap_hab <- plot_hab_heat_fish + plot_hab_heat_farms + plot_hab_heat_aquafeed 
fig5_heatmap_hab

ggsave(
  file.path(fig_dir, "fig5_heatmap_hab_R1.png"),
  plot_hab_heat_aquafeed, width = 6.5, height = 6.5, units = "in", dpi = 300)

## ------------ Stacked by seafood (detail habitats only) -----------
hab_stack_fish <- hab_fish %>%
  mutate(habitat = factor(habitat, levels = rev(habitat_name_levels)))

hab_stack_farm <- hab_farm_by_habitat %>%
  mutate(habitat = factor(habitat, levels = rev(habitat_name_levels)))

stack_error <- function(df) {
  df %>%
    group_by(habitat) %>%
    summarise(error_low = sum(low), error_high = sum(high), .groups = "drop")
}

plot_hab_stack <- function(df, title, outfile) {
  err <- stack_error(df)
  p <- ggplot(df, aes(x = mid, y = habitat, fill = seafood)) +
    geom_bar(position = "stack", stat = "identity",
             color = "black", linewidth = 0.1, width = 0.8) +
    geom_errorbar(
      data = err,
      aes(xmin = error_low, xmax = error_high, y = habitat),
      inherit.aes = FALSE, width = 0.1, linewidth = 0.3) +
    scale_fill_manual(values = seafood_colours) +
    theme_classic() +
    labs(x = "habitat disruption (km2 per tonne)", y = "", fill = "",
         title = title)
  ggsave(file.path(fig_dir, outfile), p, width = 6, height = 5.5,
         units = "in", dpi = 300)
  p
}

plot_hab_stack(hab_stack_fish, "Fishing (reallocated)",
               "habitat_stacked_fishing_R1.png")
plot_hab_stack(hab_stack_farm, "Farming (farms + aquafeed + seeding)",
               "habitat_stacked_farming_R1.png")

hab_stack_farms_only <- hab_farms %>%
  mutate(habitat = factor(habitat, levels = rev(habitat_name_levels)))
plot_hab_stack(hab_stack_farms_only, "Farming (farms only)",
               "habitat_stacked_farms_only_R1.png")

hab_stack_aqua_only <- hab_aqua %>%
  mutate(habitat = factor(habitat, levels = rev(habitat_name_levels)))
plot_hab_stack(hab_stack_aqua_only, "Farming (aquafeed only)",
               "habitat_stacked_aquafeed_only_R1.png")


#-------------------- 8. Done -------------------------------------------------
message("Wrote summary figures to ", fig_dir)
print(list.files(fig_dir, pattern = "R1\\.png$"))
