# Taxon-resolved biomass extraction heatmaps (R1).
# Layout: seafood on x, taxon on y (plus one "unknown (bycatch mix)" row).
# "other" and "other invertebrates" are pooled as "other".
#
# Fishing: landed by taxon from pressure table; bycatch as its own row.
# Aquafeed: forage catch -> ray-finned fishes; bycatch separate
#   (fifo x forage bycatch rate; same as 5_aquafeed_v2.R).
# Seeding: seed catch -> taxon of seeded seafood group; bycatch separate
#   (seed_ratio x group bycatch rate; same as 6_seeding_impact.R).
#
# Seafood -> seeding taxon:
#   Tunas / Marine fishes / Salmonids -> ray-finned fishes
#   Bivalves -> bivalves
#   Crustaceans / Shrimps -> crustaceans & arthropods

library(tidyverse)
library(patchwork)

#-------------------- 0. Setup -------------------------------------------------
proj <- "/home/jacquemont/aquaculture_replacing_fisheries"
pressure_path <- file.path(proj, "results/4-fishing-pressures/pressure_per_tonne_R1.csv")
fig_dir <- file.path(proj, "graphs/impacts/R1/summary")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

seafood_levels <- c(
  "Tunas", "Marine fishes", "Salmonids", "Bivalves", "Crustaceans", "Shrimps")

taxon_levels <- c(
  "ray-finned fishes", "elasmobranch", "bivalves",
  "crustaceans & arthropods", "other",
  "unknown (bycatch mix)")

seafood_to_taxon <- c(
  "Tunas" = "ray-finned fishes",
  "Marine fishes" = "ray-finned fishes",
  "Salmonids" = "ray-finned fishes",
  "Bivalves" = "bivalves",
  "Crustaceans" = "crustaceans & arthropods",
  "Shrimps" = "crustaceans & arthropods")

pressure <- read_csv(pressure_path, show_col_types = FALSE) %>%
  mutate(across(c(habitat, taxon, grid, component), as.character))

#-------------------- 1. Fishing biomass by taxon -----------------------------
bio_fish_landed <- pressure %>%
  filter(pressure == "biomass", production == "fishing",
         component == "landed", !is.na(taxon)) %>%
  mutate(
    taxon = if_else(taxon %in% c("other", "other invertebrates"), "other", taxon)) %>%
  group_by(seafood, taxon) %>%
  summarise(mid = sum(mid), low = sum(low), high = sum(high), .groups = "drop") %>%
  transmute(
    seafood = factor(seafood, levels = seafood_levels),
    taxon = factor(taxon, levels = taxon_levels),
    source = "fishing",
    mid, low, high)

bio_fish_bycatch <- pressure %>%
  filter(pressure == "biomass", production == "fishing",
         component == "bycatch") %>%
  transmute(
    seafood = factor(seafood, levels = seafood_levels),
    taxon = factor("unknown (bycatch mix)", levels = taxon_levels),
    source = "fishing",
    mid, low, high)

bio_fish <- bind_rows(bio_fish_landed, bio_fish_bycatch)

#-------------------- 2. Aquafeed: catch + bycatch ----------------------------
fifo_groups <- c(
  "tuna" = "Tunas", "marine-fish-general" = "Marine fishes", "salmon" = "Salmonids",
  "unfed" = "Bivalves", "crustaceans" = "Crustaceans", "shrimp" = "Shrimps")

fifo <- read_csv(
  file.path(proj,
    "scripts/4-biodiversity-implications/mariculture_impact/feed/data/fifo_values_v2.csv"),
  show_col_types = FALSE) %>%
  transmute(
    seafood = unname(fifo_groups[taxa]),
    fifo_mid = fifo_at_mid,
    fifo_low = fifo_q25,
    fifo_high = fifo_q75) %>%
  mutate(seafood = factor(seafood, levels = seafood_levels)) %>%
  arrange(seafood)

forage_bycatch <- read_csv(
  file.path(proj, "results/4-fishing-pressures/forage_bycatch_per_tonne_R1.csv"),
  show_col_types = FALSE)

bio_aqua_landed <- fifo %>%
  transmute(
    seafood,
    taxon = factor("ray-finned fishes", levels = taxon_levels),
    source = "aquafeed",
    mid = fifo_mid, low = fifo_low, high = fifo_high)

bio_aqua_bycatch <- fifo %>%
  transmute(
    seafood,
    taxon = factor("unknown (bycatch mix)", levels = taxon_levels),
    source = "aquafeed",
    mid = fifo_mid * forage_bycatch$mid,
    low = fifo_low * forage_bycatch$low,
    high = fifo_high * forage_bycatch$high)

bio_aqua <- bind_rows(bio_aqua_landed, bio_aqua_bycatch)

#-------------------- 3. Seeding: catch + bycatch -----------------------------
seed_groups <- c(
  "tunas" = "Tunas",
  "other marine finfish" = "Marine fishes",
  "salmonids" = "Salmonids",
  "bivalves" = "Bivalves",
  "crustaceans" = "Crustaceans",
  "shrimps" = "Shrimps")

seed <- read_csv(file.path(
  proj,
  "scripts/4-biodiversity-implications/mariculture_impact/seed/data/seed_ratio_quantiles.csv"),
  show_col_types = FALSE) %>%
  transmute(
    seafood = unname(seed_groups[aquaculture_category]),
    seed_mid = q50, seed_low = q25, seed_high = q75) %>%
  mutate(seafood = factor(seafood, levels = seafood_levels)) %>%
  arrange(seafood)

# Group discard rates (t discarded per t landed) from fishing biomass.
fish_bycatch_rate <- pressure %>%
  filter(pressure == "biomass", production == "fishing",
         component == "bycatch", grid == "watson") %>%
  transmute(
    seafood = factor(seafood, levels = seafood_levels),
    bycatch_mid = mid, bycatch_low = low, bycatch_high = high)

seed_bycatch <- seed %>%
  left_join(fish_bycatch_rate, by = "seafood")

bio_seed_landed <- seed_bycatch %>%
  transmute(
    seafood,
    taxon = factor(unname(seafood_to_taxon[as.character(seafood)]),
                   levels = taxon_levels),
    source = "seeding",
    mid = seed_mid, low = seed_low, high = seed_high)

bio_seed_bycatch <- seed_bycatch %>%
  transmute(
    seafood,
    taxon = factor("unknown (bycatch mix)", levels = taxon_levels),
    source = "seeding",
    mid = seed_mid * bycatch_mid,
    low = seed_low * bycatch_low,
    high = seed_high * bycatch_high)

bio_seed <- bind_rows(bio_seed_landed, bio_seed_bycatch)

#-------------------- 4. Farming totals (aquafeed + seeding) ------------------
bio_farm <- bind_rows(bio_aqua, bio_seed) %>%
  group_by(seafood, taxon) %>%
  summarise(mid = sum(mid), low = sum(low), high = sum(high), .groups = "drop") %>%
  mutate(
    source = "farming",
    seafood = factor(seafood, levels = seafood_levels),
    taxon = factor(taxon, levels = taxon_levels))

# Full seafood x taxon grid so every tile is drawn (zeros for missing combos).
bio_fish <- bio_fish %>%
  complete(seafood = factor(seafood_levels, levels = seafood_levels),
           taxon = factor(taxon_levels, levels = taxon_levels),
           fill = list(mid = 0, low = 0, high = 0, source = "fishing"))
bio_aqua <- bio_aqua %>%
  complete(seafood = factor(seafood_levels, levels = seafood_levels),
           taxon = factor(taxon_levels, levels = taxon_levels),
           fill = list(mid = 0, low = 0, high = 0, source = "aquafeed"))
bio_seed <- bio_seed %>%
  complete(seafood = factor(seafood_levels, levels = seafood_levels),
           taxon = factor(taxon_levels, levels = taxon_levels),
           fill = list(mid = 0, low = 0, high = 0, source = "seeding"))
bio_farm <- bio_farm %>%
  complete(seafood = factor(seafood_levels, levels = seafood_levels),
           taxon = factor(taxon_levels, levels = taxon_levels),
           fill = list(mid = 0, low = 0, high = 0, source = "farming"))

# Shared fill max only for optional two-panel combined farming view.
bio_fill_max <- max(
  c(bio_fish$mid, bio_farm$mid, bio_aqua$mid, bio_seed$mid),
  na.rm = TRUE)

#-------------------- 5. Heatmaps ---------------------------------------------
# Individual panels + fig5B facet_wrap: fishing | seeding | aquafeed.
theme_taxon_heat <- theme_classic() +
  theme(
    axis.text.x = element_text(angle = 40, hjust = 0),
    axis.line.y = element_blank(),
    axis.line.x = element_blank(),
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 10, hjust = 0.5))

plot_bio_heat_fish <- ggplot(
  bio_fish, aes(x = seafood, y = taxon, fill = mid)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c(
    name = expression(t~tonne^-1), option = "magma",
    begin = 0.95, end = 0.2,
    limits = c(0, max(bio_fish$mid, na.rm = TRUE)),
    trans = "sqrt") +
  scale_y_discrete(limits = rev(taxon_levels), labels = scales::label_wrap(15)) +
  scale_x_discrete(position = "top") +
  theme_taxon_heat +
  labs(x = "", y = "", title = "Capture fisheries")
plot_bio_heat_fish

plot_bio_heat_seed <- ggplot(
  bio_seed, aes(x = seafood, y = taxon, fill = mid)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c(
    name = expression(t~tonne^-1), option = "magma",
    begin = 0.95, end = 0.2,
    limits = c(0, max(bio_seed$mid, na.rm = TRUE)),
    trans = "sqrt") +
  scale_y_discrete(limits = rev(taxon_levels), labels = scales::label_wrap(15)) +
  scale_x_discrete(position = "top") +
  theme_taxon_heat +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank()) +
  labs(x = "", y = "", title = "Mariculture (seeding)")
plot_bio_heat_seed

plot_bio_heat_aqua <- ggplot(
  bio_aqua, aes(x = seafood, y = taxon, fill = mid)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c(
    name = expression(t~tonne^-1), option = "magma",
    begin = 0.95, end = 0.2,
    limits = c(0, max(bio_aqua$mid, na.rm = TRUE)),
    trans = "sqrt") +
  scale_y_discrete(limits = rev(taxon_levels), labels = scales::label_wrap(15)) +
  scale_x_discrete(position = "top") +
  theme_taxon_heat +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank()) +
  labs(x = "", y = "", title = "Mariculture (aquafeed)")
plot_bio_heat_aqua

ggsave(file.path(fig_dir, "biomass_heatmap_fishing_R1.png"),
       plot_bio_heat_fish, width = 6.5, height = 5.5, units = "in", dpi = 300)
ggsave(file.path(fig_dir, "biomass_heatmap_seeding_R1.png"),
       plot_bio_heat_seed, width = 6.5, height = 5.5, units = "in", dpi = 300)
ggsave(file.path(fig_dir, "biomass_heatmap_aquafeed_R1.png"),
       plot_bio_heat_aqua, width = 6.5, height = 5.5, units = "in", dpi = 300)

##----------- Three panels: fishing | seeding | aquafeed (facet_wrap) -----------
bio_fig5B <- bind_rows(
  bio_fish %>% mutate(panel = "Capture fisheries"),
  bio_seed %>% mutate(panel = "Mariculture (seeding)"),
  bio_aqua %>% mutate(panel = "Mariculture (aquafeed)")) %>%
  mutate(panel = factor(
    panel,
    levels = c(
      "Capture fisheries",
      "Mariculture (seeding)",
      "Mariculture (aquafeed)")))

fig5B_taxon <- ggplot(bio_fig5B, aes(x = seafood, y = taxon, fill = na_if(mid, 0))) +
  geom_tile(color = "white") +
  facet_wrap(~ panel, nrow = 1) +
  scale_fill_viridis_c(
    name = expression(t~tonne^-1), option = "magma",
    breaks=c(0,1,4,7.5),
    begin = 0.95, end = 0.2, limits = c(0, bio_fill_max),
    trans = "sqrt", na.value = "grey92") +
  scale_y_discrete(limits = rev(taxon_levels), labels = scales::label_wrap(15)) +
  scale_x_discrete(position = "top") +
  facet_wrap(~ panel, nrow = 1) +
  theme_classic() +
  theme(
    axis.text.x = element_text(angle = 40, hjust = 0),
    axis.line.y = element_blank(),
    axis.line.x = element_blank(),
    legend.position = "bottom",
    strip.background = element_blank(),
    strip.text = element_blank()) +
  labs(x = "", y = "")
fig5B_taxon

ggsave(file.path(fig_dir, "biomass_heatmap_panels_R1.png"),
       fig5B_taxon, width = 14, height = 5.5, units = "in", dpi = 300)
ggsave(file.path(fig_dir, "fig5B_taxon_heatmap_R1.png"),
       fig5B_taxon, width = 14, height = 5.5, units = "in", dpi = 300)

##----------- Two panels: fisheries | mariculture (aquafeed + seeding) ---------
plot_bio_heat_farm <- ggplot(
  bio_farm, aes(x = seafood, y = taxon, fill = mid)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c(
    name = expression(t~tonne^-1), option = "magma",
    begin = 0.95, end = 0.2,
    limits = c(0, max(bio_farm$mid, na.rm = TRUE)),
    trans = "sqrt") +
  scale_y_discrete(limits = rev(taxon_levels), labels = scales::label_wrap(15)) +
  scale_x_discrete(position = "top") +
  theme_taxon_heat +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank()) +
  labs(x = "", y = "", title = "Mariculture")

plot_bio_heat_panels_2 <- plot_bio_heat_fish + plot_bio_heat_farm +
  plot_layout(nrow = 1)
plot_bio_heat_panels_2

ggsave(file.path(fig_dir, "biomass_heatmap_panels_fish_mari_R1.png"),
       plot_bio_heat_panels_2, width = 10, height = 5.5, units = "in", dpi = 300)

message("Wrote taxon biomass heatmaps to ", fig_dir)
message(
  "Aquafeed catch check (ray-finned + bycatch vs fifo*(1+rate)):\n",
  paste(capture.output(print(
    bio_aqua %>%
      group_by(seafood) %>%
      summarise(parts = sum(mid), .groups = "drop") %>%
      left_join(
        fifo %>% transmute(seafood, total = fifo_mid * (1 + forage_bycatch$mid)),
        by = "seafood"),
    n = Inf)), collapse = "\n"))
