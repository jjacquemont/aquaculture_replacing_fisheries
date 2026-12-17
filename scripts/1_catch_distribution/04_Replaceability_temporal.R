library(tidyverse)

#### SCRIPT FULLY CREATED WITH CURSOR, GROK 4.7 ###
'Prompt: 
- creating a script "04_Replaceability_temporal.R" that would follow the coding style of 
03_Replaceability, but which would compute the % of catch replaceability using only data 
from Global_production_quantity, and would compare for each year the % that is farmable 
at the species and genus level, under a 1 tonne per year threshold
-Remove the catches that are NEI and higher than genus levels when calculating % of 
catches that are farmable, as these can not be assigned to any species or genus
- also create a plot showing how the proportion of catch that is farmable, at the
species and genus level, changes temporally. Make one that is global, and one per
seafood category ("major group")'

# Share of marine capture that is farmable, by year.
# Capture and farming both come from FAO Global_production_quantity.
# A species is farmable in a year when its marine and brackish farming that year
# exceeds 1 tonne. A genus is farmable when at least one of its species is.
# Catch reported as NEI above genus (family, order, class, and multi-species
# aggregates) is dropped: it cannot be assigned to a species or a genus.
# Genus-level rows ("Genus spp") stay in the total and in the genus share only.


# ------------ 0. Data download ------------
species_info <- read_csv("/home/jacquemont/transversal-data/FAO_production_2026/CL_FI_SPECIES_GROUPS.csv") %>%
  janitor::clean_names() %>%
  dplyr::select(species_alpha_3_code = x3a_code,
                common = name_en,
                species = scientific_name,
                taxonomic_code,
                major_group)

area <- read_csv("/home/jacquemont/transversal-data/FAO_production_2026/CL_FI_WATERAREA_GROUPS.csv") %>%
  janitor::clean_names() %>%
  dplyr::select(area_code = code,
                inland_marine = inland_marine_group_en)

# FAO taxonomic code, first 12 characters:
#   all digits            = species
#   digits then "XX"      = one genus ("Genus spp")
#   earlier "X"           = family or higher
# A 15-character code is a hybrid or a multi-species aggregate.
# Two all-digit exceptions are genus or family records stored without "X".
species_info <- species_info %>%
  mutate(code_core = str_sub(taxonomic_code, 1, 12),
         taxon_rank = case_when(
           str_detect(str_sub(code_core, 1, 10), "X") ~ "above_genus",
           str_detect(str_sub(code_core, 11, 12), "X") & nchar(taxonomic_code) == 12 ~ "genus",
           nchar(taxonomic_code) > 12 ~ "aggregate",
           str_detect(species, regex("\\sspp\\b", ignore_case = TRUE)) ~ "genus",
           str_detect(species, regex("idae$|iformes$|oidei$|oidea$", ignore_case = TRUE)) ~ "above_genus",
           TRUE ~ "species"),
         genus = str_to_lower(word(species, 1)))

seafood_groups <- c("PISCES", "MOLLUSCA", "CRUSTACEA", "INVERTEBRATA AQUATICA")

prod <- read_csv("/home/jacquemont/transversal-data/FAO_production_2026/Global_production_quantity.csv") %>%
  janitor::clean_names() %>%
  filter(measure == "Q_tlw",
         value > 0) %>%
  left_join(species_info, by = "species_alpha_3_code") %>%
  left_join(area, by = "area_code") %>%
  filter(inland_marine == "Marine areas",
         major_group %in% seafood_groups) %>%
  mutate(period = as.integer(period))

# ------------ 1. Farming above 1 t in each year ------------
farmable_species_year <- prod %>%
  filter(production_source_det_code %in% c("MARINE", "BRACKISHWATER"),
         taxon_rank == "species") %>%
  group_by(period, species_alpha_3_code, genus) %>%
  summarise(farmed_t = sum(value), .groups = "drop") %>%
  filter(farmed_t > 1)

farmable_genus_year <- farmable_species_year %>%
  distinct(period, genus)

# ------------ 2. Marine capture that can be assigned ------------
# Species rows can enter both shares. Genus rows enter the genus share only.
capture_assigned <- prod %>%
  filter(production_source_det_code == "CAPTURE",
         taxon_rank %in% c("species", "genus")) %>%
  group_by(period, major_group, taxon_rank, species_alpha_3_code, genus) %>%
  summarise(catch_t = sum(value), .groups = "drop")

capture_year <- capture_assigned %>%
  left_join(farmable_species_year %>%
              distinct(period, species_alpha_3_code) %>%
              mutate(farmable_species = TRUE),
            by = c("period", "species_alpha_3_code")) %>%
  left_join(farmable_genus_year %>%
              mutate(farmable_genus = TRUE),
            by = c("period", "genus")) %>%
  mutate(farmable_species_t = if_else(taxon_rank == "species" & !is.na(farmable_species),
                                      catch_t, 0),
         farmable_genus_t = if_else(!is.na(farmable_genus), catch_t, 0))

# A genus name shared by two major groups would duplicate catch rows.
stopifnot(nrow(capture_year) == nrow(capture_assigned))

share_by_group <- capture_year %>%
  group_by(period, major_group) %>%
  summarise(catch_t = sum(catch_t),
            farmable_species_t = sum(farmable_species_t),
            farmable_genus_t = sum(farmable_genus_t),
            .groups = "drop") %>%
  mutate(prop_species = farmable_species_t / catch_t * 100,
         prop_genus = farmable_genus_t / catch_t * 100,
         major_group = factor(major_group, levels = seafood_groups))

share_global <- capture_year %>%
  group_by(period) %>%
  summarise(catch_t = sum(catch_t),
            farmable_species_t = sum(farmable_species_t),
            farmable_genus_t = sum(farmable_genus_t),
            .groups = "drop") %>%
  mutate(prop_species = farmable_species_t / catch_t * 100,
         prop_genus = farmable_genus_t / catch_t * 100)

dir.create("/home/jacquemont/aquaculture_replacing_fisheries/results/1-Replaceability",
           recursive = TRUE, showWarnings = FALSE)
write_csv(share_global,
          "/home/jacquemont/aquaculture_replacing_fisheries/results/1-Replaceability/farmable_share_by_year_1t.csv")
write_csv(share_by_group,
          "/home/jacquemont/aquaculture_replacing_fisheries/results/1-Replaceability/farmable_share_by_year_major_group_1t.csv")

# ------------ 3. Plots ------------
level_colours <- c("Species" = "lightblue3", "Genus" = "steelblue")

share_global_long <- share_global %>%
  pivot_longer(cols = c(prop_species, prop_genus),
               names_to = "level", values_to = "prop") %>%
  mutate(level = recode(level,
                        prop_species = "Species",
                        prop_genus = "Genus"),
         level = factor(level, levels = c("Species", "Genus")))

share_group_long <- share_by_group %>%
  pivot_longer(cols = c(prop_species, prop_genus),
               names_to = "level", values_to = "prop") %>%
  mutate(level = recode(level,
                        prop_species = "Species",
                        prop_genus = "Genus"),
         level = factor(level, levels = c("Species", "Genus")))

fig_global <- ggplot(share_global_long, aes(x = period, y = prop, colour = level)) +
  geom_line(linewidth = 0.7) +
  scale_colour_manual(values = level_colours, name = "") +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  theme_classic() +
  theme(legend.position = "bottom") +
  labs(x = "", y = "Farmable catch (%)")
fig_global

fig_group <- ggplot(share_group_long, aes(x = period, y = prop, colour = level)) +
  geom_line(linewidth = 0.6) +
  facet_wrap(~ major_group, ncol = 2) +
  scale_colour_manual(values = level_colours, name = "") +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  theme_classic() +
  theme(legend.position = "bottom") +
  labs(x = "", y = "Farmable catch (%)")
fig_group

dir.create("/home/jacquemont/aquaculture_replacing_fisheries/graphs/replaceability",
           recursive = TRUE, showWarnings = FALSE)
ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/replaceability/farmable_share_global_temporal.png",
       plot = fig_global, width = 7, height = 3.6, dpi = 300)
ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/replaceability/farmable_share_major_group_temporal.png",
       plot = fig_group, width = 8, height = 6, dpi = 300)
