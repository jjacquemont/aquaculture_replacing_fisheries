# Fig 4A and Fig 4B (R1): farming vs fishery pressures per tonne.
#
# 4A: summed totals, fishing vs farming (dot + range), facet by pressure.
# 4B: farming shares (farms / aquafeed / seeding) stacked by pressure;
#     plus variant with fishing total bar beside the farming stack.
#
# Inputs: results/4-fishing-pressures/pressure_per_tonne_R1.csv
# Fishing habitat uses grid = reallocated only.

library(tidyverse)

#-------------------- 0. Setup -------------------------------------------------
proj <- "/home/jacquemont/aquaculture_replacing_fisheries"
pressure_path <- file.path(proj, "results/4-fishing-pressures/pressure_per_tonne_R1.csv")
fig_dir <- file.path(proj, "graphs/impacts/R1/summary")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

seafood_levels <- c(
  "Tunas", "Marine fishes", "Salmonids", "Bivalves", "Crustaceans", "Shrimps")
pressure_levels <- c("ghg", "nutrients", "land", "biomass", "habitat")
pressure_labels <- c(
  habitat = "Habitat disruption", biomass = "Biomass extraction", ghg = "GHG",
  nutrients = "Nutrient pollution", land = "Land use")
pressure_units <- c(
  habitat = "km²e t⁻¹", biomass = "t t⁻¹",
  ghg = "t CO₂e t⁻¹", nutrients = "kg t⁻¹",
  land = "km² t⁻¹")

production_colours <- c(fishing = "steelblue", farming = "#bf812d")
farm_share_levels <- c("farms", "aquafeed", "seeding")
sub_colours <- c(
  farms = "#704214",
  aquafeed = "#bf812d",
  seeding = "#E97441")

axis_lab <- \(x) sub(
  "^(-?)0\\.", "\\1.",
  format(x, drop0trailing = TRUE, trim = TRUE, scientific = FALSE))

facet_levels <- paste0(
  unname(pressure_labels[pressure_levels]),
  "\n(", unname(pressure_units[pressure_levels]), ")")

pressure <- read_csv(pressure_path, show_col_types = FALSE) %>%
  mutate(
    seafood = factor(seafood, levels = seafood_levels),
    across(c(habitat, taxon, grid, component), as.character)) %>%
  filter(!component %in% c("N", "P")) %>%
  mutate(component = case_when(
    pressure == "nutrients" & component == "N+P" ~ "farms",
    TRUE ~ component))

#-------------------- 1. Fig 4A data: summed totals ---------------------------
dot_summed <- bind_rows(
  # Habitat fishing
  pressure %>%
    filter(pressure == "habitat", production == "fishing",
           grid == "reallocated", habitat == "overall") %>%
    transmute(seafood, production, pressure = "habitat", mid, low, high),
  # Habitat farming: farms + aquafeed + seeding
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
  # GHG totals
  pressure %>%
    filter(pressure == "ghg", component == "total") %>%
    transmute(seafood, production, pressure = "ghg", mid, low, high),
  # Nutrients: farming on-farm; fishing absent
  pressure %>%
    filter(pressure == "nutrients", component == "farms") %>%
    transmute(seafood, production, pressure = "nutrients", mid, low, high),
  crossing(
    seafood = seafood_levels, production = "fishing",
    pressure = "nutrients", mid = 0, low = 0, high = 0),
  # Land: farming total; fishing absent
  pressure %>%
    filter(pressure == "land", component == "total") %>%
    transmute(seafood, production, pressure = "land", mid, low, high),
  crossing(
    seafood = seafood_levels, production = "fishing",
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
      levels = facet_levels))

dodge_summed <- position_dodge(width = 0.6, orientation = "y", reverse = TRUE)

#-------------------- 2. Fig 4A -----------------------------------------------
fig4A <- ggplot(
  dot_summed,
  aes(x = mid, xmin = low, xmax = high, y = seafood,
      group = production, fill = production)) +
  geom_vline(xintercept = 0, linewidth = 0.1, colour = "black", linetype = "dashed") +
  geom_linerange(position = dodge_summed, colour = "black") +
  geom_point(size = 2, position = dodge_summed, shape = 21) +
  scale_y_discrete(limits = rev(seafood_levels)) +
  scale_x_continuous(labels = axis_lab) +
  scale_fill_manual(values = c(production_colours, absent = NA)) +
  facet_wrap(~ facet_lab, scales = "free_x", nrow = 1,
             axes = "all", axis.labels = "all") +
  theme_classic() +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(size = 10),
    axis.text.y = element_text(size = 10),
    legend.text = element_text(size = 12),
    legend.key.size = unit(1, "cm"),
    legend.position = "bottom") +
  labs(x = NULL, y = "", fill = "")
fig4A

ggsave(
  file.path(fig_dir, "fig4A_summed_by_seafood_R1.png"),
  fig4A, width = 14, height = 4.5, units = "in", dpi = 300)

#-------------------- 2. Fig 4B data prep --------------------------
# Habitat: farms / aquafeed / seeding overall
hab_shares <- bind_rows(
  pressure %>%
    filter(pressure == "habitat", production == "farming", habitat == "overall") %>%
    transmute(seafood, pressure = "habitat", sub_lab = "farms", mid, low, high),
  pressure %>%
    filter(pressure == "habitat_aquafeed", habitat == "overall") %>%
    transmute(seafood, pressure = "habitat", sub_lab = "aquafeed", mid, low, high),
  pressure %>%
    filter(pressure == "habitat_seeding", habitat == "overall") %>%
    transmute(seafood, pressure = "habitat", sub_lab = "seeding", mid, low, high))

# Biomass: aquafeed + seeding; farms = 0
bio_shares <- bind_rows(
  pressure %>%
    filter(pressure == "biomass_aquafeed") %>%
    transmute(seafood, pressure = "biomass", sub_lab = "aquafeed", mid, low, high),
  pressure %>%
    filter(pressure == "biomass_seeding") %>%
    transmute(seafood, pressure = "biomass", sub_lab = "seeding", mid, low, high),
  crossing(
    seafood = factor(seafood_levels, levels = seafood_levels),
    pressure = "biomass", sub_lab = "farms", mid = 0, low = 0, high = 0))

# GHG: farms + aquafeed; seeding = 0
ghg_shares <- bind_rows(
  pressure %>%
    filter(pressure == "ghg", production == "farming",
           component %in% c("farms", "aquafeed")) %>%
    transmute(seafood, pressure = "ghg", sub_lab = component, mid, low, high),
  crossing(
    seafood = factor(seafood_levels, levels = seafood_levels),
    pressure = "ghg", sub_lab = "seeding", mid = 0, low = 0, high = 0))

# Nutrients: farms only; aquafeed/seeding = 0
nut_shares <- bind_rows(
  pressure %>%
    filter(pressure == "nutrients", production == "farming", component == "farms") %>%
    transmute(seafood, pressure = "nutrients", sub_lab = "farms", mid, low, high),
  crossing(
    seafood = factor(seafood_levels, levels = seafood_levels),
    pressure = "nutrients", sub_lab = c("aquafeed", "seeding"),
    mid = 0, low = 0, high = 0))

# Land: aquafeed + farms; seeding = 0
land_shares <- bind_rows(
  pressure %>%
    filter(pressure == "land", production == "farming",
           component %in% c("aquafeed", "farms")) %>%
    transmute(seafood, pressure = "land", sub_lab = component, mid, low, high),
  crossing(
    seafood = factor(seafood_levels, levels = seafood_levels),
    pressure = "land", sub_lab = "seeding", mid = 0, low = 0, high = 0))

stack_df_farming <- bind_rows(
  hab_shares, bio_shares, ghg_shares, nut_shares, land_shares) %>%
  mutate(
    seafood = factor(seafood, levels = rev(seafood_levels)),
    pressure = factor(pressure, levels = pressure_levels),
    pressure_lab = unname(pressure_labels[as.character(pressure)]),
    unit = unname(pressure_units[as.character(pressure)]),
    sub_lab = factor(sub_lab, levels = rev(farm_share_levels)),
    facet_lab = factor(
      paste0(as.character(pressure_lab), "\n(", unit, ")"),
      levels = facet_levels),
    production = "farming")

#-------------------- 2.1. Fig 4B (farming shares only) -------------------------
fig4B <- ggplot(
  stack_df_farming,
  aes(y = seafood, x = mid, fill = sub_lab)) +
  geom_col(width = 0.4, color = "black", linewidth = 0.12) +
  facet_grid(~ facet_lab, scales = "free_x", switch = "y") +
  scale_fill_manual(values = sub_colours, name = "") +
  scale_x_continuous(labels = axis_lab) +
  theme_classic() +
  theme(
    strip.background = element_blank(),
    strip.placement = "outside",
    strip.text = element_text(size = 10),
    axis.line.y = element_blank(),
    legend.position = "bottom") +
  labs(y = "", x = "impact per tonne")
fig4B

ggsave(
  file.path(fig_dir, "fig4B_farming_shares_R1.png"),
  fig4B, width = 12, height = 5, units = "in", dpi = 300)

#-------------------- 2.2. Fig 4B variant: fishing + farming --------------------
# Use numeric y + position_stack for farming so shares actually stack.
# (position_nudge replaces stack and only overlaps segments.)
fill_levels_both <- c("fishing", farm_share_levels)
fill_colours_both <- c(
  fishing = unname(production_colours[["fishing"]]),
  sub_colours)

nudge_fish <- 0.15
nudge_farm <- -0.22
seafood_y_levels <- rev(seafood_levels)

stack_df_both <- bind_rows(
  stack_df_farming %>%
    mutate(sub_lab = factor(as.character(sub_lab), levels = fill_levels_both)),
  dot_summed %>%
    filter(production == "fishing") %>%
    transmute(
      seafood = factor(seafood, levels = seafood_y_levels),
      production = "fishing",
      sub_lab = factor("fishing", levels = fill_levels_both),
      mid,
      facet_lab)) %>%
  mutate(
    seafood = factor(seafood, levels = seafood_y_levels),
    y = as.numeric(seafood) + if_else(production == "fishing", nudge_fish, nudge_farm))

bars_fish <- stack_df_both %>% filter(production == "fishing")
bars_farm <- stack_df_both %>% filter(production == "farming")

fig4B_fish_farm <- ggplot() +
  geom_col(
    data = bars_fish,
    aes(y = y, x = mid, fill = sub_lab),
    width = 0.34, position = "identity", orientation = "y",
    color = "black", linewidth = 0.12) +
  geom_col(
    data = bars_farm,
    aes(y = y, x = mid, fill = sub_lab),
    width = 0.32, position = "stack", orientation = "y",
    color = "black", linewidth = 0.12) +
  facet_grid(~ facet_lab, scales = "free_x", switch = "y") +
  scale_y_continuous(
    breaks = seq_along(seafood_y_levels),
    labels = seafood_y_levels) +
  scale_fill_manual(values = fill_colours_both, name = "") +
  scale_x_continuous(labels = axis_lab) +
  theme_classic() +
  theme(
    strip.background = element_blank(),
    strip.placement = "outside",
    strip.text = element_text(size = 10),
    axis.line.y = element_blank(),
    legend.position = "bottom") +
  labs(y = "", x = "impact per tonne")
fig4B_fish_farm

ggsave(
  file.path(fig_dir, "fig4B_fish_farm_shares_R1.png"),
  fig4B_fish_farm, width = 12, height = 5.5, units = "in", dpi = 300)

#-------------------- 2.3. Fig 4B bars + Fig 4A points/ranges ----------------
# Same numeric-y bars as 2.2; overlay summed mid ± range from 4A.
dot_overlay <- dot_summed %>%
  mutate(
    seafood = factor(seafood, levels = seafood_y_levels),
    y = as.numeric(seafood) + if_else(
      production == "fishing", nudge_fish, nudge_farm))

fig4B_bars_with_4A <- ggplot() +
  geom_col(
    data = bars_fish,
    aes(y = y, x = mid, fill = sub_lab),
    width = 0.34, position = "identity", orientation = "y",
    color = "black", linewidth = 0.12) +
  geom_col(
    data = bars_farm,
    aes(y = y, x = mid, fill = sub_lab),
    width = 0.32, position = "stack", orientation = "y",
    color = "black", linewidth = 0.12) +
  geom_linerange(
    data = dot_overlay %>% filter(production == "fishing"),
    aes(y = y, xmin = low, xmax = high),
    inherit.aes = FALSE,
    colour = "black", linewidth = 0.35) +
  geom_point(
    data = dot_overlay %>% filter(production == "fishing"),
    aes(y = y, x = mid),
    inherit.aes = FALSE,
    shape = 21, size = 1.7, fill = "white", colour = "black", stroke = 0.4) +
  geom_linerange(
    data = dot_overlay %>% filter(production == "farming"),
    aes(y = y, xmin = low, xmax = high),
    inherit.aes = FALSE,
    colour = "black", linewidth = 0.35) +
  geom_point(
    data = dot_overlay %>% filter(production == "farming"),
    aes(y = y, x = mid),
    inherit.aes = FALSE,
    shape = 21, size = 1.7, fill = "white", colour = "black", stroke = 0.4) +
  facet_wrap(~ facet_lab, ncol = 3, scales = "free_x")+
  scale_y_continuous(
    breaks = seq_along(seafood_y_levels),
    labels = seafood_y_levels) +
  scale_fill_manual(values = fill_colours_both, name = "") +
  scale_x_continuous(labels = axis_lab) +
  theme_classic() +
  theme(
    strip.background = element_blank(),
    strip.placement = "outside",
    strip.text = element_text(size = 10),
    axis.line.y = element_blank(),
    legend.position = "bottom") +
  labs(y = "", x = "impact per tonne")
fig4B_bars_with_4A

ggsave(
  file.path(fig_dir, "fig4B_bars_with_4A_ranges_R1.png"),
  fig4B_bars_with_4A, width = 12, height = 5.5, units = "in", dpi = 300)

