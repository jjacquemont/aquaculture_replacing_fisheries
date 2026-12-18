# Biomass removal per tonne of seafood landed.
#
# Landed rows with a taxon are shares of that group's landed tonne (they sum
# to 1). The landed row with taxon blank is that tonne, so its value is 1.
# Sum the taxon rows or the blank row, not both.
#
# Bycatch is one total row per seafood group (taxon blank). Watson reports
# discards associated with the catch, not the discarded species, so the
# composition of bycatch is unknown and is not reported by taxon.
#
# Rates and landed composition use all industrial catch of strict ISSCAAP
# members of each seafood group (catches_disaggregated_R1.csv). Forage fish
# are left out of the seafood groups and handled in section 3 for aquafeed.
# Non-strict leftovers (e.g. squids mapped to Marine fishes) are left out.
#
# Bycatch rate for a group = discards on that group's own rows / landings on
# those rows. Low and high are the minimum and maximum across FAO regions
# with more than 1,000 t/year landed.

library(tidyverse)
library(data.table)
library(janitor)
library(oharac)

#------------------- 0. Setup -------------------------------------------------
proj <- "/home/jacquemont/aquaculture_replacing_fisheries"
pressure_path <- file.path(proj, "results/4-fishing-pressures/pressure_per_tonne_R1.csv")
bycatch_table_path <- file.path(proj, "results/4-fishing-pressures/bycatch_rates_fao_R1.csv")
forage_bycatch_path <- file.path(proj, "results/4-fishing-pressures/forage_bycatch_per_tonne_R1.csv")
fig_dir <- file.path(proj, "graphs/impacts/R1")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

fao_regions <- tibble(
  fao_code = as.character(c(18, 21, 27, 31, 34, 37, 41, 47, 48, 51, 57, 58, 61, 67, 71, 77, 81, 87, 88)),
  fao_region = c(
    "Arctic Sea", "Northwest Atlantic", "Northeast Atlantic", "Western Central Atlantic",
    "Eastern Central Atlantic", "Mediterranean and Black Sea", "Southwest Atlantic",
    "Southeast Atlantic", "Antarctic Atlantic", "Western Indian Ocean",
    "Eastern Indian Ocean", "Antarctic Indian Ocean", "Northwest Pacific",
    "Northeast Pacific", "Western Central Pacific", "Eastern Central Pacific",
    "Southwest Pacific", "Southeast Pacific", "Antarctic Pacific"))

seafood_levels <- c("Tunas", "Marine fishes", "Salmonids", "Bivalves", "Crustaceans", "Shrimps")
taxon_levels <- c(
  "ray-finned fishes", "crustaceans & arthropods", "bivalves", "cephalopods",
  "elasmobranch", "molluscs", "echinoderms", "other invertebrates", "other")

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

fao_synonym <- c(
  "pagrus auratus" = "chrysophrys auratus",
  "thyrsites atun" = "leionura atun",
  "ammodytes hexapterus" = "ammodytes personatus",
  "arius latiscutatus" = "carlarius latiscutatus",
  "sciades sona" = "hemiarius sona",
  "limanda ferruginea" = "myzopsetta ferruginea",
  "pleuroncodes monodon" = "grimothea monodon",
  "carangoides bajad" = "flavocaranx bajad",
  "secutor insidiator" = "deveximentum insidiator",
  "secutor ruconius" = "deveximentum ruconius",
  "bathyraja parmifera" = "arctoraja parmifera",
  "cervimunida johni" = "grimothea johni",
  "raja velezi" = "rostroraja velezi",
  "raja texana" = "rostroraja texana",
  "raja equatorialis" = "rostroraja equatorialis",
  "stegostoma fasciatum" = "stegostoma tigrinum",
  "metasepia tullbergi" = "ascarosepion tullbergi",
  "arca imbricata" = "lamarcka imbricata",
  "arca ventricosa" = "lamarcka ventricosa",
  "zearaja nasuta" = "dipturus nasutus",
  "hemiramphus convexus" = "oxyporhamphus convexus"
)

taxon_of <- function(class) {
  class <- tolower(class)
  case_when(
    class == "actinopterygii" ~ "ray-finned fishes",
    class %in% c("ascidiacea", "maxillopoda") ~ "other invertebrates",
    class %in% c("asteroidea", "echinoidea", "holothuroidea") ~ "echinoderms",
    class == "bivalvia" ~ "bivalves",
    class == "cephalopoda" ~ "cephalopods",
    class %in% c("elasmobranchii", "holocephali") ~ "elasmobranch",
    class %in% c("gastropoda", "polyplacophora", "scaphopoda", "caudofoveata") ~ "molluscs",
    class %in% c("malacostraca", "merostomata", "monoplacophora") ~ "crustaceans & arthropods",
    TRUE ~ "other"
  )
}

#------------------- 0.2. Species assignment ----------------------------------
# ISSCAAP groups that are the seafood group, rather than a leftover assignment
# such as unmatched molluscs placed in Bivalves, or squids placed in Marine fishes.
strict_isscaap <- list(
  "Bivalves" = c("Clams, cockles, arkshells", "Mussels", "Scallops, pectens", "Oysters"),
  "Crustaceans" = c(
    "Crabs, sea-spiders", "Lobsters, spiny-rock lobsters", "King crabs, squat-lobsters",
    "Miscellaneous marine crustaceans", "Freshwater crustaceans", "Krill, planktonic crustaceans"),
  "Shrimps" = "Shrimps, prawns",
  "Salmonids" = "Salmons, trouts, smelts",
  "Tunas" = "Tunas, bonitos, billfishes",
  "Marine fishes" = c(
    "Cods, hakes, haddocks", "Flounders, halibuts, soles",
    "Miscellaneous coastal fishes", "Miscellaneous demersal fishes",
    "Miscellaneous diadromous fishes", "Miscellaneous pelagic fishes",
    "Shads", "Sharks, rays, chimaeras", "Herrings, sardines, anchovies")
)

strict_pairs <- imap_dfr(strict_isscaap, function(groups, cat) {
  tibble(mapping_cat = cat, isscaap_group_en = groups)
})

species_to_cat <- read_csv(file.path(
  proj, "data/generated-data/3-expanding-aquaculture/fished_sp_to_mariculture_cat_Nov26_R1.csv"),
  show_col_types = FALSE) %>%
  distinct(species_name, mapping_cat, isscaap_group_en) %>%
  left_join(
    strict_pairs %>% mutate(strict = TRUE),
    by = c("mapping_cat", "isscaap_group_en")) %>%
  mutate(strict = replace_na(strict, FALSE)) %>%
  # Prefer the strict ISSCAAP mapping when a species is listed more than once.
  group_by(species_name) %>%
  arrange(desc(strict)) %>%
  slice(1) %>%
  ungroup()

## Forage fish: ISSCAAP herrings/sardines/anchovies plus the Catch_Spp_Grps list.
sp_info <- read_csv(
  "/home/jacquemont/transversal-data/FAO_production_2026/CL_FI_SPECIES_GROUPS.csv",
  show_col_types = FALSE) %>%
  clean_names() %>%
  mutate(scientific_name = str_to_lower(str_squish(scientific_name)))

forage_fao <- sp_info %>%
  filter(isscaap_group_en == "Herrings, sardines, anchovies", scientific_name != "")

forage_list <- read_csv(
  file.path(proj, "data/raw-data/fisheries/Catch_Spp_Grps.csv"),
  show_col_types = FALSE) %>%
  filter(Forage_fish == "yes") %>%
  mutate(taxon = str_to_lower(str_squish(TaxonName))) %>%
  filter(taxon != "")

forage_species <- unique(c(forage_fao$scientific_name, forage_list$taxon))
forage_genera <- unique(c(
  sub(" .*", "", forage_fao$scientific_name),
  forage_list$taxon[!str_detect(forage_list$taxon, " ")]))

## Taxonomy for landed composition.
source(file.path(proj, "data/raw-data/disaggregation_Casey/common_fxns.R"))
spp_class <- assemble_worms(aspect = "short") %>%
  mutate(species = tolower(species), class = tolower(class)) %>%
  group_by(species) %>%
  summarise(class = class[1], .groups = "drop")

#------------------- 0.3. Catch and FAO cells ---------------------------------
# fread for the large catch file, then dplyr throughout.
watson <- fread(file.path(
  proj, "data/generated-data/1-tidying-data/catches_disaggregated_R1.csv"),
  select = c("species_name", "loiczid", "c_number", "f_gear_code", "reported_ind", "discards_ind")) %>%
  as_tibble() %>%
  filter(reported_ind > 0 | discards_ind > 0) %>%
  mutate(
    species_name = tolower(str_replace_all(species_name, "_", " ")),
    species_name = recode(species_name, !!!fao_synonym),
    genus = sub(" .*", "", species_name),
    loiczid = as.integer(loiczid),
    c_number = as.integer(c_number),
    reported_t = replace_na(reported_ind / 3, 0),
    discards_t = replace_na(discards_ind / 3, 0),
    forage = species_name %in% forage_species | genus %in% forage_genera) %>%
  left_join(spp_class, by = c("species_name" = "species")) %>%
  left_join(
    species_to_cat %>% dplyr::select(species_name, mapping_cat, strict),
    by = "species_name") %>%
  mutate(
    taxon = taxon_of(class),
    # Strict seafood groups only. Forage is its own section.
    grp = if_else(forage | !replace_na(strict, FALSE), NA_character_, mapping_cat))

message("FAO area of each Watson cell")
cells <- fread(
  "/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv",
  select = c("Cell", "LatCentre", "LonCentre")) %>%
  as_tibble() %>%
  clean_names() %>%
  transmute(
    cell = as.integer(cell),
    lat = floor(lat_centre * 2) / 2 + 0.5,
    lon = floor(lon_centre * 2) / 2 + 0.5)

geo <- fread(
  "/home/jacquemont/transversal-data/geography/geographic_info_compiled_0.1.csv",
  select = c("lat", "lon", "fao")) %>%
  as_tibble() %>%
  mutate(
    lat = floor(lat * 2) / 2 + 0.5,
    lon = floor(lon * 2) / 2 + 0.5) %>%
  group_by(lat, lon) %>%
  summarise(fao = fao[!is.na(fao)][1], .groups = "drop")

cells <- cells %>%
  left_join(geo, by = c("lat", "lon")) %>%
  dplyr::select(cell, fao)
rm(geo)

watson <- watson %>%
  left_join(cells, by = c("loiczid" = "cell")) %>%
  mutate(fao_code = sub("\\..*", "", as.character(fao))) %>%
  left_join(fao_regions, by = "fao_code") %>%
  mutate(fao_region = replace_na(fao_region, "Outside FAO regions"))

# -------------- 1. Landed composition and bycatch per tonne -------------------
group_tonnes <- watson %>%
  filter(!is.na(grp)) %>%
  group_by(mapping_cat = grp) %>%
  summarise(group_t = sum(reported_t), .groups = "drop")

message(
  "Strict seafood landings: ", round(sum(group_tonnes$group_t) / 1e6, 2), " Mt. ",
  "Non-strict / forage / unmapped left out of rates: ",
  round(sum(watson$reported_t[is.na(watson$grp)]) / 1e6, 2), " Mt.")

landed_taxon <- watson %>%
  filter(!is.na(grp)) %>%
  group_by(mapping_cat = grp, taxon) %>%
  summarise(landed_t = sum(reported_t), .groups = "drop") %>%
  left_join(group_tonnes, by = "mapping_cat") %>%
  mutate(mid = landed_t / group_t, low = mid, high = mid)

# Own-row discards / own-row landings. Composition of discards is unknown.
bycatch_group <- watson %>%
  filter(!is.na(grp)) %>%
  group_by(mapping_cat = grp) %>%
  summarise(
    landed_t = sum(reported_t),
    bycatch_t = sum(discards_t),
    .groups = "drop") %>%
  mutate(mid = bycatch_t / landed_t, low = mid, high = mid)

regional <- watson %>%
  filter(!is.na(grp)) %>%
  group_by(fao_region, fao_code, mapping_cat = grp) %>%
  summarise(
    landed_t = sum(reported_t),
    bycatch_t = sum(discards_t),
    .groups = "drop") %>%
  mutate(rate = bycatch_t / landed_t)

global_rates <- bycatch_group %>%
  transmute(
    mapping_cat, landed_t, bycatch_t, rate = mid,
    fao_region = "Global", fao_code = NA_character_)

# Low and high: min and max across FAO regions with > 1,000 t/year landed.
region_bounds <- regional %>%
  filter(fao_region != "Outside FAO regions", landed_t > 1000) %>%
  group_by(mapping_cat) %>%
  summarise(low = min(rate), high = max(rate), .groups = "drop")

bycatch_table <- bind_rows(
  global_rates %>%
    left_join(region_bounds, by = "mapping_cat") %>%
    transmute(
      seafood = mapping_cat, fao_region, fao_code, landed_t, bycatch_t,
      rate, low, high),
  regional %>%
    transmute(
      seafood = mapping_cat, fao_region, fao_code, landed_t, bycatch_t,
      rate, low = NA_real_, high = NA_real_)) %>%
  mutate(
    seafood = factor(seafood, levels = seafood_levels),
    fao_region = factor(
      fao_region,
      levels = c("Global", fao_regions$fao_region, "Outside FAO regions"))) %>%
  arrange(seafood, fao_region)

write_csv(bycatch_table, bycatch_table_path)
message("Wrote ", bycatch_table_path)

bycatch_group %>%
  transmute(mapping_cat, bycatch_rate = mid * 100) %>%
  print()

blank_landed <- function(df) {
  bind_rows(
    df %>%
      transmute(
        seafood = mapping_cat, taxon, component = "landed",
        unit = "share of landed tonne",
        mid, low, high, habitat = NA_character_),
    df %>%
      group_by(mapping_cat) %>%
      summarise(mid = sum(mid), low = sum(low), high = sum(high), .groups = "drop") %>%
      transmute(
        seafood = mapping_cat, taxon = NA_character_,
        component = "landed", unit = "share of landed tonne",
        mid, low, high, habitat = NA_character_))
}

biomass_rows <- bind_rows(
  blank_landed(landed_taxon),
  bycatch_group %>%
    left_join(
      region_bounds %>% rename(bound_low = low, bound_high = high),
      by = "mapping_cat") %>%
    transmute(
      seafood = mapping_cat, taxon = NA_character_,
      component = "bycatch", unit = "t discarded per t landed",
      mid, low = bound_low, high = bound_high, habitat = NA_character_)) %>%
  mutate(
    pressure = "biomass",
    production = "fishing",
    grid = if_else(component == "bycatch", "watson", "reallocated"),
    seafood = factor(seafood, levels = seafood_levels),
    taxon = factor(taxon, levels = taxon_levels)) %>%
  arrange(component, seafood, taxon)

write_pressure_rows(biomass_rows)

#---------------- 2. Figures --------------------------------------------------
plot_taxon <- biomass_rows %>%
  filter(component == "landed", !is.na(taxon))

landed_heatmap <- ggplot(plot_taxon, aes(x = seafood, y = taxon, fill = mid)) +
  geom_tile() +
  scale_fill_viridis_c(name = "share of tonne") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 40, hjust = 1)) +
  labs(x = "", y = "")
landed_heatmap

ggsave(
  file.path(fig_dir, "biomass_taxon_heatmap_landed_R1.png"),
  landed_heatmap, width = 6, height = 5, units = "in", dpi = 300)

bycatch_range <- ggplot(
  biomass_rows %>% filter(component == "bycatch"),
  aes(x = mid, xmin = low, xmax = high, y = seafood)) +
  geom_pointrange() +
  theme_classic() +
  labs(x = "t discarded per t landed", y = "")

ggsave(
  file.path(fig_dir, "biomass_bycatch_per_tonne_R1.png"),
  bycatch_range, width = 6, height = 4, units = "in", dpi = 300)

# Taxon cells are landed share only. Summary rows: targeted, bycatch, total.
taxon_cells <- plot_taxon %>%
  dplyr::select(seafood, taxon, mid)

component_totals <- bind_rows(
  plot_taxon %>%
    group_by(seafood) %>%
    summarise(mid = sum(mid), .groups = "drop") %>%
    mutate(taxon = "total targeted"),
  biomass_rows %>%
    filter(component == "bycatch") %>%
    transmute(seafood, taxon = "total bycatch", mid))

extracted_total <- component_totals %>%
  group_by(seafood) %>%
  summarise(mid = sum(mid), .groups = "drop") %>%
  mutate(taxon = "total extracted")

present_taxa <- taxon_levels[taxon_levels %in% as.character(taxon_cells$taxon)]
row_levels <- c(present_taxa, "total extracted", "total bycatch", "total targeted")

heatmap_df <- bind_rows(taxon_cells, extracted_total, component_totals) %>%
  mutate(
    seafood = factor(seafood, levels = seafood_levels),
    taxon = factor(taxon, levels = row_levels))

biomass_heatmap <- ggplot(heatmap_df, aes(y = taxon, x = seafood, fill = mid)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c(name = "t per t", option = "magma", begin = 0.95, end = 0.2) +
  scale_y_discrete(limits = rev(row_levels)) +
  scale_x_discrete(position = "top") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 40, hjust = 0)) +
  labs(x = "", y = "")
biomass_heatmap

ggsave(
  file.path(fig_dir, "biomass_heatmap_R1.png"),
  biomass_heatmap, width = 6, height = 6, units = "in", dpi = 300)

#---------------- 3. Forage fish for aquafeed ---------------------------------
# Same method: discards on forage rows / forage landings. Own file; does not
# touch pressure_per_tonne_R1.csv.

forage_global <- watson %>%
  filter(forage) %>%
  summarise(
    landed_t = sum(reported_t),
    bycatch_t = sum(discards_t),
    .groups = "drop") %>%
  mutate(rate = bycatch_t / landed_t)

message(
  "Forage landings: ", round(forage_global$landed_t), " t. ",
  "Associated discards: ", round(forage_global$bycatch_t), " t. ",
  "Rate: ", round(forage_global$rate, 4), ".")

forage_bounds <- watson %>%
  filter(forage) %>%
  group_by(fao_region, fao_code) %>%
  summarise(
    landed_t = sum(reported_t),
    bycatch_t = sum(discards_t),
    .groups = "drop") %>%
  mutate(rate = bycatch_t / landed_t) %>%
  filter(fao_region != "Outside FAO regions", landed_t > 1000) %>%
  summarise(low = min(rate), high = max(rate), .groups = "drop")

forage_bycatch_rows <- tibble(
  seafood = "Forage fish",
  grid = "watson",
  component = "bycatch",
  unit = "t discarded per t landed",
  mid = forage_global$rate,
  low = forage_bounds$low,
  high = forage_bounds$high)

write_csv(forage_bycatch_rows, forage_bycatch_path)
message("Wrote ", forage_bycatch_path)
