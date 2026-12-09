# Biomass spared per tonne of seafood landed, species-level replacement, 50% exit.
#
# Landed rows with a taxon are shares of that group's landed tonne (they sum to 1).
# The landed row with taxon blank is that tonne, so its value is 1.
# Bycatch rows with a taxon are discarded tonnes assigned to that group's taxa,
# per tonne landed. The bycatch row with taxon blank is their sum.
# Sum the taxon rows or the blank row, not both.
#
# Bycatch rates use the Watson industrial catch, not the exit scenario. In each
# cell, country, and gear, non-forage discards are split across seafood groups
# in proportion to each group's landings divided by all reported landings,
# forage included. Forage is removed from the group's landings and from the
# discards. Hagfish and lampreys are removed from the strict set and from the
# discard numerator. The overall low and high are the minimum and maximum of
# FAO regions with more than 1,000 t/year landed. Taxon rows keep a single rate.

library(tidyverse)
library(data.table)
library(janitor)
library(oharac)

#------------------- 0. Downloads -------------------------------------------------
## ----------------- 0.1. Helpers---------------------
proj <- "/home/jacquemont/aquaculture_replacing_fisheries"
pressure_path <- file.path(proj, "results/4-fishing-pressures/pressure_per_tonne_R1.csv")
bycatch_table_path <- file.path(proj, "results/4-fishing-pressures/bycatch_rates_fao_R1.csv")
fig_dir <- file.path(proj, "graphs/impacts/R1")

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

## function to aggregate all pressure values by seafood group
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


##------------------ 0.2. Files -------------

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
strict_pairs <- purrr::imap_dfr(strict_isscaap, function(groups, cat) {
  tibble(mapping_cat = cat, isscaap_group_en = groups, strict_member = TRUE)
})

species_to_cat <- read_csv(file.path(
  proj, "data/generated-data/3-expanding-aquaculture/fished_sp_to_mariculture_cat_Nov26_R1.csv"), show_col_types = FALSE) %>%
  distinct(species_name, mapping_cat, isscaap_group_en) %>%
  left_join(strict_pairs, by = c("mapping_cat", "isscaap_group_en")) %>%
  mutate(strict = !is.na(strict_member)) %>%
  group_by(species_name) %>%
  arrange(desc(strict)) %>%
  slice(1) %>%
  ungroup() %>%
  dplyr::select(-strict_member)

landed <- fread(file.path(
  proj, "results/2-fisheries-reduction/species_catch_drop_species_all_thresholds_Nov26_R1.csv"),
  select = c("species_name", "drop_t_50")) %>%
  as_tibble() %>%
  filter(drop_t_50 > 0) %>%
  group_by(species_name) %>%
  ## Landed shares use the 50% exit drop. Bycatch rates do not.
  summarise(landed_t = sum(drop_t_50), .groups = "drop") %>%
  left_join(species_to_cat, by = "species_name")

## species info
sp_info <- read_csv(
  file.path(proj, "data/raw-data/aquaculture/FAO_2025/CL_FI_SPECIES_GROUPS.csv"),
  show_col_types = FALSE) %>%
  clean_names() %>%
  mutate(scientific_name = str_to_lower(str_squish(scientific_name)))

## ------------- forage fish ------------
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

## Watson industrial catch, 2015–2017 total. Divide by 3 for the annual mean.
## A fishery is one Watson cell, fishing country, and gear.
watson <- fread(file.path(
  proj, "data/generated-data/1-tidying-data/catches_disaggregated_R1.csv"),
  select = c("species_name", "loiczid", "c_number", "f_gear_code", "reported_ind", "discards_ind"))
watson <- watson[reported_ind > 0 | discards_ind > 0]
watson[, species_name := tolower(gsub("_", " ", species_name, fixed = TRUE))]
syn <- data.table(old = names(fao_synonym), new = unname(fao_synonym))
watson[syn, on = .(species_name = old), species_name := i.new]
watson[, `:=`(
  genus = sub(" .*", "", species_name),
  loiczid = as.integer(loiczid),
  c_number = as.integer(c_number),
  reported_t = reported_ind / 3,
  discards_t = discards_ind / 3
)]
watson[, forage := species_name %chin% forage_species | genus %chin% forage_genera]

source(file.path(proj, "data/raw-data/disaggregation_Casey/common_fxns.R"))
spp_class <- assemble_worms(aspect = "short") %>%
  mutate(species = tolower(species), class = tolower(class)) %>%
  group_by(species) %>%
  summarise(class = class[1], .groups = "drop")

# Lampreys often sit in "Miscellaneous diadromous fishes", which is otherwise
# a strict marine-fish group. Hagfish and lampreys are not strict members.
jawless_species <- spp_class$species[spp_class$class %in% c("myxini", "petromyzonti")]
n_jawless_strict <- sum(species_to_cat$strict & species_to_cat$species_name %in% jawless_species)
species_to_cat <- species_to_cat %>%
  mutate(strict = strict & !species_name %in% jawless_species)
landed <- landed %>%
  mutate(strict = if_else(species_name %in% jawless_species, FALSE, strict))
message("Hagfish and lamprey species removed from the strict set: ", n_jawless_strict, ".")

# -------------- 1. Landed composition and bycatch per tonne -------------------

## double check that all reported species have been attributed to a seafood group
landed_mapped <- landed %>% filter(!is.na(mapping_cat))
unmapped_landed <- sum(landed$landed_t[is.na(landed$mapping_cat)])
message("Landed drop with no seafood category: ", round(unmapped_landed), " t, left out.")

## 9.6 Mt of dropped catch OK
group_tonnes <- landed_mapped %>%
  group_by(mapping_cat) %>%
  summarise(group_t = sum(landed_t), .groups = "drop")

landed_taxon <- landed_mapped %>%
  left_join(spp_class, by = c("species_name" = "species")) %>%
  mutate(taxon = taxon_of(class)) %>%
  group_by(mapping_cat, taxon) %>%
  summarise(landed_t = sum(landed_t), .groups = "drop") %>%
  left_join(group_tonnes, by = "mapping_cat") %>%
  mutate(mid = landed_t / group_t, low = mid, high = mid)

# Forage stays in the fishery total. It is removed from group landings and from
# discards. Hagfish and lampreys are removed from discards only. Unmatched
# classes stay and are labelled "other".
class_dt <- as.data.table(spp_class)
watson <- merge(watson, class_dt, by.x = "species_name", by.y = "species", all.x = TRUE)
map_dt <- as.data.table(species_to_cat)[, .(species_name, mapping_cat)]
watson <- merge(watson, map_dt, by = "species_name", all.x = TRUE)
watson[forage == TRUE, mapping_cat := NA_character_]
jawless_discards_t <- watson[class %in% c("myxini", "petromyzonti"), sum(discards_t, na.rm = TRUE)]
message("Hagfish and lamprey discards removed: ", round(jawless_discards_t), " t.")
message("Forage discards removed from the numerator: ", round(watson[forage == TRUE, sum(discards_t, na.rm = TRUE)]), " t.")
message("Forage landings kept in the fishery total: ", round(watson[forage == TRUE, sum(reported_t, na.rm = TRUE)]), " t.")
watson[, discards_keep := discards_t]
watson[forage == TRUE | class %in% c("myxini", "petromyzonti"), discards_keep := 0]
watson[, taxon := taxon_of(class)]

message("FAO area of each Watson cell")
geo <- fread(
  "/home/jacquemont/transversal-data/geography/geographic_info_compiled_0.1.csv",
  select = c("lat", "lon", "fao"))
geo[, `:=`(lat = floor(lat * 2) / 2 + 0.5, lon = floor(lon * 2) / 2 + 0.5)]
geo <- geo[, .(fao = fao[!is.na(fao)][1]), by = .(lat, lon)]
cells <- fread(
  "/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv",
  select = c("Cell", "LatCentre", "LonCentre"))
setnames(cells, c("cell", "lat", "lon"))
cells[, `:=`(
  lat = floor(lat * 2) / 2 + 0.5,
  lon = floor(lon * 2) / 2 + 0.5,
  cell = as.integer(cell))]
cells <- merge(cells, geo, by = c("lat", "lon"), all.x = TRUE)[, .(cell, fao)]
rm(geo)

fish <- watson[, .(
  reported_t = sum(reported_t, na.rm = TRUE)
), by = .(loiczid, c_number, f_gear_code)]
fish <- fish[reported_t > 0]
land <- watson[forage == FALSE & !is.na(mapping_cat), .(
  landed_t = sum(reported_t, na.rm = TRUE)
), by = .(loiczid, c_number, f_gear_code, mapping_cat)]
disc_tx <- watson[discards_keep > 0, .(
  discards_t = sum(discards_keep, na.rm = TRUE)
), by = .(loiczid, c_number, f_gear_code, taxon)]
rm(watson)

# Group share of all reported landings, then that share of the non-forage discards.
share <- merge(land, fish, by = c("loiczid", "c_number", "f_gear_code"))
share[, share := landed_t / reported_t]
alloc <- merge(
  disc_tx, share,
  by = c("loiczid", "c_number", "f_gear_code"),
  allow.cartesian = TRUE)
alloc[, bycatch_t := discards_t * share]
# Discards in fisheries with reported landings but no mapped seafood group.
no_group <- fish[!unique(share[, .(loiczid, c_number, f_gear_code)]),
                 on = c("loiczid", "c_number", "f_gear_code")]
no_group_discards <- disc_tx[
  no_group, on = c("loiczid", "c_number", "f_gear_code"), nomatch = 0
][, sum(discards_t, na.rm = TRUE)]
message("Non-forage discards in fisheries with no mapped seafood group, not assigned: ",
        round(no_group_discards), " t.")

share <- merge(share, cells, by.x = "loiczid", by.y = "cell", all.x = TRUE)
alloc <- merge(alloc, cells[, .(cell, fao)], by.x = "loiczid", by.y = "cell", all.x = TRUE)
rm(cells)
share[, fao_code := sub("\\..*", "", as.character(fao))]
alloc[, fao_code := sub("\\..*", "", as.character(fao))]
share <- merge(share, as.data.table(fao_regions), by = "fao_code", all.x = TRUE)
alloc <- merge(alloc, as.data.table(fao_regions), by = "fao_code", all.x = TRUE)
share[is.na(fao_region), fao_region := "Outside FAO regions"]
alloc[is.na(fao_region), fao_region := "Outside FAO regions"]

group_landed <- share[, .(group_t = sum(landed_t)), by = mapping_cat]
bycatch_taxon <- as_tibble(alloc[, .(bycatch_t = sum(bycatch_t)), by = .(mapping_cat, taxon)]) %>%
  left_join(as_tibble(group_landed), by = "mapping_cat") %>%
  mutate(mid = bycatch_t / group_t, low = mid, high = mid)

regional <- as_tibble(merge(
  share[, .(landed_t = sum(landed_t)), by = .(fao_region, fao_code, mapping_cat)],
  alloc[, .(bycatch_t = sum(bycatch_t)), by = .(fao_region, fao_code, mapping_cat)],
  by = c("fao_region", "fao_code", "mapping_cat"),
  all.x = TRUE)) %>%
  mutate(bycatch_t = replace_na(bycatch_t, 0), rate = bycatch_t / landed_t)

global_rates <- bycatch_taxon %>%
  group_by(mapping_cat) %>%
  summarise(bycatch_t = sum(bycatch_t), .groups = "drop") %>%
  left_join(as_tibble(group_landed), by = "mapping_cat") %>%
  mutate(rate = bycatch_t / group_t, fao_region = "Global", fao_code = NA_character_) %>%
  rename(landed_t = group_t)

# Low and high for the overall rate: min and max across FAO regions with
# more than 1,000 t/year landed. Outside-FAO cells are not a region.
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

## avg rates of bycatch from data
bycatch_taxon %>% group_by(mapping_cat) %>% summarise(bycatch_rate=sum(mid)*100)

blank_row <- function(df, component, unit) {
  bind_rows(
    df %>%
      transmute(
        seafood = mapping_cat, taxon, component = .env$component, unit = .env$unit,
        mid, low, high, habitat = NA_character_),
    df %>%
      group_by(mapping_cat) %>%
      summarise(mid = sum(mid), low = sum(low), high = sum(high), .groups = "drop") %>%
      transmute(
        seafood = mapping_cat, taxon = NA_character_,
        component = .env$component, unit = .env$unit,
        mid, low, high, habitat = NA_character_))
}

biomass_rows <- bind_rows(
  blank_row(landed_taxon, "landed", "share of landed tonne"),
  blank_row(bycatch_taxon, "bycatch", "t discarded per t landed")) %>%
  left_join(
    region_bounds %>% rename(seafood = mapping_cat, bound_low = low, bound_high = high),
    by = "seafood") %>%
  mutate(
    # Regional min/max apply only to the seafood-group total, not to taxa.
    low = if_else(component == "bycatch" & is.na(taxon), bound_low, low),
    high = if_else(component == "bycatch" & is.na(taxon), bound_high, high),
    pressure = "biomass",
    production = "fishing",
    grid = if_else(component == "bycatch", "watson", "reallocated"),
    seafood = factor(seafood, levels = seafood_levels),
    taxon = factor(taxon, levels = taxon_levels)) %>%
  dplyr::select(-bound_low, -bound_high) %>%
  arrange(component, seafood, taxon)

write_pressure_rows(biomass_rows)

#---------------- 2. Heatmaps by taxa --------------------------
plot_taxon <- biomass_rows %>% filter(!is.na(taxon))

## -------------- targeted catches only ---------------
landed_heatmap <- ggplot(plot_taxon %>% filter(component == "landed"),
  aes(x = seafood, y = taxon, fill = mid)) +
  geom_tile() +
  scale_fill_viridis_c(name = "share of tonne") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 40, hjust = 1)) +
  labs(x = "", y = "")
landed_heatmap 

ggsave(
  file.path(fig_dir, "biomass_taxon_heatmap_landed_R1.png"),
  landed_heatmap, width = 6, height = 5, units = "in", dpi = 300
)

bycatch_heatmap <- ggplot(plot_taxon %>% filter(component == "bycatch"),
  aes(x = taxon, y = seafood, fill = mid)) +
  geom_tile() +
  scale_fill_viridis_c(name = "t discarded per t landed") +
  theme_classic() +
  scale_x_discrete(position="top")+
  theme(axis.text.x = element_text(angle = 40, hjust = 0)) +
  labs(x = "", y = "")

ggsave(file.path(fig_dir, "biomass_taxon_heatmap_bycatch_R1.png"),
  bycatch_heatmap, width = 6, height = 5, units = "in", dpi = 300)

bycatch_range <- ggplot(
  biomass_rows %>% filter(component == "bycatch", is.na(taxon)),
  aes(x = mid, xmin = low, xmax = high, y = seafood)) +
  geom_pointrange() +
  theme_classic() +
  labs(x = "t discarded per t landed", y = "")

ggsave(
  file.path(fig_dir, "biomass_bycatch_per_tonne_R1.png"),
  bycatch_range, width = 6, height = 4, units = "in", dpi = 300)

## ---------------- bycatch and targeted -----------------
# Taxon cells are targeted share plus bycatch per tonne. The three rows under
# the taxa are the column sums: both together, bycatch only, and targeted only.
taxon_cells <- plot_taxon %>%
  group_by(seafood, taxon) %>%
  summarise(mid = sum(mid), .groups = "drop")

component_totals <- plot_taxon %>%
  group_by(seafood, component) %>%
  summarise(mid = sum(mid), .groups = "drop") %>%
  mutate(taxon = if_else(component == "bycatch", "total bycatch", "total targeted")) %>%
  dplyr::select(seafood, taxon, mid)

extracted_total <- component_totals %>%
  group_by(seafood) %>%
  summarise(mid = sum(mid), .groups = "drop") %>%
  mutate(taxon = "total extracted")

present_taxa <- taxon_levels[taxon_levels %in% as.character(taxon_cells$taxon)]
row_levels <- c(present_taxa, "total extracted", "total bycatch", "total targeted")

heatmap_df <- bind_rows(taxon_cells, extracted_total, component_totals) %>%
  mutate(seafood = factor(seafood, levels = seafood_levels),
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
