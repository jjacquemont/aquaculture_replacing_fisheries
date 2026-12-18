# Drop catch that mariculture can replace, after retaining wild seed.
#
# Same fishery-reduction rules as 1_Dropping_cells_R1.R, with capture-based
# seeding applied at seafood-group level before the exit threshold.
#
# Catch-drop scenario
# -------------------
# Replacement farming of a seafood group cannot exceed the farmable catch of
# that group that is no longer needed as wild seed. Extraction intensity (EI)
# is tonnes of wild seed per tonne farmed, from seed_ratio_quantiles.csv.
# CBA/DA assignment is already inside those ratios.
#
# For each farmable row:
#   droppable farmable catch = farmable catch * max(0, 1 - EI_group)
#   retained seed catch      = farmable catch - droppable farmable catch
# If EI >= 1, droppable farmable catch is 0. Tuna EI is above 1 at the low,
# mid, and high bounds, so farmable tuna catch is not dropped and modelled
# additional tuna farming tied to fishery substitution is 0.
#
# Forage fish stay, as in R1. Retained seed catch also stays, including when
# the rest of a cell-country-gear fishery exits. The exit test uses the
# droppable farmable share of all catch, not the original farmable share.
# Where that share reaches the exit threshold, other non-forage catch is
# dropped, except retained seed catch.
#
# Low / mid / high EI are q25 / q50 / q75. Exit thresholds remain 30%, 50%,
# 70%, and 100%. Outputs use a v2 suffix and do not overwrite R1 files.
#
# additional_farming_t is the droppable farmable catch. Cascade catch is a
# fishery-exit effect and is not counted as additional farming.
#
# Section 4 writes an SI map of farmable catch for the four substitution and
# readiness scenarios. That map does not apply seeding.
# Section 5 writes the matching SI map of dropped catch after seeding and the
# 50% fishery-exit threshold.

library(tidyverse)
library(data.table)
library(janitor)
library(oharac)
library(sf)
library(viridis)
library(countrycode)

source("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/disaggregation_Casey/common_fxns.R")
source("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/disaggregation_Casey/stressor_fxns.R")

proj <- "/home/jacquemont/aquaculture_replacing_fisheries"
data_dir <- file.path(proj, "data/generated-data/1-tidying-data")
out_dir <- file.path(proj, "results/2-fisheries-reduction")
fig_dir <- file.path(proj, "graphs/manuscript_figures")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

scenarios <- tibble::tribble(
  ~scenario, ~level, ~establishment, ~flag,
  "species_all", "species", "all", "sp_all",
  "species_established", "species", "established", "sp_est",
  "genus_all", "genus", "all", "genus_all",
  "genus_established", "genus", "established", "genus_est"
)

ei_bounds <- tibble::tribble(
  ~ei_bound, ~quantile_col,
  "low", "q25",
  "mid", "q50",
  "high", "q75"
)

seed_groups <- c(
  "bivalves" = "Bivalves",
  "crustaceans" = "Crustaceans",
  "other marine finfish" = "Marine fishes",
  "salmonids" = "Salmonids",
  "shrimps" = "Shrimps",
  "tunas" = "Tunas"
)

seafood_levels <- c("Tunas", "Marine fishes", "Salmonids", "Bivalves", "Crustaceans", "Shrimps")

#### --------------- 0. Data ----------------------- ####

cell_realloc <- fread(
  file.path(data_dir, "catch_reallocated_0.5_Nov26_R1.csv"),
  select = c("cell", "new_lat", "new_lon", "dest_area_km2")
)[, .(
  new_lat = round(new_lat[1], 1),
  new_lon = round(new_lon[1], 1),
  dest_area_km2 = dest_area_km2[1]
), by = cell]
cell_realloc[, cell := as.integer(cell)]

cells_original <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv",
                           show_col_types = FALSE) %>%
  clean_names() %>%
  transmute(cell = as.integer(cell), lat_centre, lon_centre, ocean_areasqkm)

catch_disag <- fread(file.path(data_dir, "R1_catch_disag_fao.csv")) %>%
  as_tibble() %>%
  filter(reported_ind > 0) %>%
  mutate(
    loiczid = as.integer(loiczid),
    c_number = as.integer(c_number),
    reported_ind = reported_ind / 3,
    genus = sub(" .*", "", species_name))

w_country <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_country.csv",
                      show_col_types = FALSE) %>%
  clean_names() %>%
  mutate(cnumber = as.integer(cnumber)) %>%
  distinct(cnumber, fao_name)

species_farmed <- read_csv(file.path(data_dir, "R1_species_farmed_1t.csv"),
                           show_col_types = FALSE)

genus_farmed <- read_csv(file.path(data_dir, "R1_genus_farmed_1t.csv"),
                         show_col_types = FALSE) %>%
  group_by(genus) %>%
  summarise(farming = if_else(any(farming == "Strongly established"),
                      "Strongly established",
                      "Not strongly established"),
    .groups = "drop")

sp_all_codes <- unique(species_farmed$species_alpha_3_code)

sp_est_codes <- species_farmed %>%
  filter(farmed_avg_t > 2900, n_years > 4) %>%
  pull(species_alpha_3_code) %>%
  unique()

genus_all_names <- unique(genus_farmed$genus)

genus_est_names <- genus_farmed %>%
  filter(farming == "Strongly established") %>%
  pull(genus)

#### --------------- 0.1 Forage species (retained, not dropped) ------------- ####
sp_info_forage <- read_csv(
  "/home/jacquemont/transversal-data/FAO_production_2026/CL_FI_SPECIES_GROUPS.csv",
  show_col_types = FALSE) %>%
  clean_names() %>%
  mutate(scientific_name = str_to_lower(str_squish(scientific_name)))

forage_fao <- sp_info_forage %>%
  filter(isscaap_group_en == "Herrings, sardines, anchovies") %>%
  filter(scientific_name != "")

forage_list <- read_csv(
  file.path(proj, "data/raw-data/fisheries/Catch_Spp_Grps.csv"),
  show_col_types = FALSE) %>%
  filter(Forage_fish == "yes") %>%
  mutate(taxon = str_to_lower(str_squish(TaxonName))) %>%
  filter(taxon != "")

forage_species <- unique(c(forage_fao$scientific_name, forage_list$taxon))
forage_genera <- unique(c(
  sub(" .*", "", forage_fao$scientific_name),
  forage_list$taxon[!str_detect(forage_list$taxon, " ")]
))

#### --------------- 0.2 Seafood groups and extraction intensity ------------ ####
# Same ISSCAAP grouping as 2_species_to_mariculture_cat.R, applied to every
# caught species rather than only to species already present in the R1 drop.
sp_info <- read_csv(
  "/home/jacquemont/transversal-data/FAO_production_2026/CL_FI_SPECIES_GROUPS.csv",
  show_col_types = FALSE) %>%
  dplyr::select("3A_Code", "Scientific_Name", "ISSCAAP_Group_En") %>%
  clean_names() %>%
  mutate(
    scientific_name = str_to_lower(str_squish(scientific_name)),
    x3a_code = str_squish(x3a_code))

marine_fishes <- c(
  "Cods, hakes, haddocks", "Flounders, halibuts, soles",
  "Miscellaneous coastal fishes", "Miscellaneous demersal fishes",
  "Miscellaneous diadromous fishes", "Miscellaneous pelagic fishes",
  "Shads", "Sharks, rays, chimaeras", "River eels", "Miscellaneous",
  "Miscellaneous freshwater fishes", "Squids, cuttlefishes, octopuses",
  "Herrings, sardines, anchovies")
salmons <- "Salmons, trouts, smelts"
shrimps <- "Shrimps, prawns"
tunas <- "Tunas, bonitos, billfishes"
bivalves <- c(
  "Abalones, winkles, conchs", "Clams, cockles, arkshells", "Mussels",
  "Scallops, pectens", "Oysters", "Miscellaneous marine molluscs",
  "Pearls, mother-of-pearl, shells")
crustaceans <- c(
  "Crabs, sea-spiders", "Freshwater crustaceans", "King crabs, squat-lobsters",
  "Krill, planktonic crustaceans", "Lobsters, spiny-rock lobsters",
  "Miscellaneous marine crustaceans", "Sea-squirts and other tunicates",
  "Sea-urchins and other echinoderms", "Horseshoe crabs and other arachnoids")

worms_long <- assemble_worms(aspect = "long")

worms_phylum <- worms_long %>%
  filter(rank == "phylum") %>%
  distinct(spp, name) %>%
  group_by(spp) %>%
  summarise(name = name[1], .groups = "drop")

worms_family <- worms_long %>%
  filter(rank == "family") %>%
  distinct(spp, family = name) %>%
  group_by(spp) %>%
  summarise(
    family = if_else(n_distinct(family) == 1, first(family), NA_character_),
    .groups = "drop")

isscaap_by_genus <- sp_info %>%
  filter(scientific_name != "", !is.na(isscaap_group_en), isscaap_group_en != "") %>%
  mutate(genus = word(scientific_name, 1)) %>%
  group_by(genus) %>%
  summarise(
    isscaap_genus = if_else(n_distinct(isscaap_group_en) == 1,
                            first(isscaap_group_en), NA_character_),
    .groups = "drop")

isscaap_by_family <- sp_info %>%
  filter(scientific_name != "", !is.na(isscaap_group_en), isscaap_group_en != "") %>%
  left_join(worms_family, by = c("scientific_name" = "spp")) %>%
  filter(!is.na(family)) %>%
  group_by(family) %>%
  summarise(
    isscaap_family = if_else(n_distinct(isscaap_group_en) == 1,
                             first(isscaap_group_en), NA_character_),
    .groups = "drop")

species_lookup <- catch_disag %>%
  distinct(species_name, genus, x3a_code) %>%
  mutate(genus = str_to_lower(genus)) %>%
  left_join(sp_info %>% dplyr::select(x3a_code, isscaap_code = isscaap_group_en),
            by = "x3a_code") %>%
  left_join(sp_info %>%
              filter(scientific_name != "") %>%
              distinct(scientific_name, isscaap_name = isscaap_group_en),
            by = c("species_name" = "scientific_name")) %>%
  left_join(isscaap_by_genus, by = "genus") %>%
  left_join(worms_family, by = c("species_name" = "spp")) %>%
  left_join(isscaap_by_family, by = "family") %>%
  mutate(
    isscaap_group_en = coalesce(
      na_if(isscaap_code, ""),
      na_if(isscaap_name, ""),
      isscaap_genus,
      isscaap_family)
  ) %>%
  left_join(worms_phylum, by = c("species_name" = "spp")) %>%
  mutate(
    mapping_cat = case_when(
      isscaap_group_en %in% marine_fishes ~ "Marine fishes",
      isscaap_group_en %in% salmons ~ "Salmonids",
      isscaap_group_en %in% shrimps ~ "Shrimps",
      isscaap_group_en %in% tunas ~ "Tunas",
      isscaap_group_en %in% bivalves ~ "Bivalves",
      isscaap_group_en %in% crustaceans ~ "Crustaceans",
      is.na(isscaap_group_en) & name %in% c("arthropoda", "echinodermata") ~ "Crustaceans",
      is.na(isscaap_group_en) & name %in% "mollusca" ~ "Bivalves",
      is.na(isscaap_group_en) & name %in% "chordata" ~ "Marine fishes",
      TRUE ~ NA_character_)) %>%
  distinct(species_name, mapping_cat)

if (any(duplicated(species_lookup$species_name))) {
  warning("At least one species was assigned more than one mariculture category.")
  species_lookup <- species_lookup %>%
    group_by(species_name) %>%
    slice(1) %>%
    ungroup()
}

seed_ratios <- read_csv(
  file.path(proj, "scripts/4-biodiversity-implications/mariculture_impact/seed/data/seed_ratio_quantiles.csv"),
  show_col_types = FALSE) %>%
  transmute(
    mapping_cat = unname(seed_groups[aquaculture_category]),
    ei_low = q25,
    ei_mid = q50,
    ei_high = q75)

stopifnot(!anyNA(seed_ratios$mapping_cat), nrow(seed_ratios) == length(seafood_levels))
print(seed_ratios)

#### --------------- 0.3 Attach both cell sets ------------------------------ ####
catch_flagged <- catch_disag %>%
  left_join(as_tibble(cell_realloc), by = c("loiczid" = "cell")) %>%
  left_join(cells_original, by = c("loiczid" = "cell")) %>%
  left_join(w_country, by = c("c_number" = "cnumber")) %>%
  left_join(species_lookup, by = "species_name") %>%
  mutate(
    forage = species_name %in% forage_species | genus %in% forage_genera,
    sp_all = !forage & x3a_code %in% sp_all_codes,
    sp_est = !forage & x3a_code %in% sp_est_codes,
    genus_all = !forage & genus %in% genus_all_names,
    genus_est = !forage & genus %in% genus_est_names)

message(
  "Annual catch: ", round(sum(catch_flagged$reported_ind)), " t. ",
  "No destination cell: ", round(sum(catch_flagged$reported_ind[is.na(catch_flagged$new_lat)])), " t. ",
  "No Watson centre: ", round(sum(catch_flagged$reported_ind[is.na(catch_flagged$lat_centre)])), " t."
)

farmable_unmapped <- catch_flagged %>%
  filter(sp_all | genus_all, is.na(mapping_cat)) %>%
  summarise(t = sum(reported_ind), n = n_distinct(species_name), .groups = "drop")
message(
  "Farmable catch with no seafood group: ",
  round(farmable_unmapped$t), " t across ", farmable_unmapped$n, " species."
)
if (farmable_unmapped$t > 1) {
  warning("Some farmable catch has no seafood group; those rows keep EI = 0.")
}

prepare_grid <- function(catch_df, lat_col, lon_col, area_col) {
  located <- catch_df %>%
    filter(!is.na(.data[[lat_col]]), !is.na(.data[[lon_col]])) %>%
    mutate(
      lat = .data[[lat_col]],
      lon = .data[[lon_col]],
      area_km2 = .data[[area_col]])

  cell_gear <- located %>%
    group_by(lat, lon, c_number, fao_name, f_gear_code) %>%
    summarise(
      area_km2 = area_km2[1],
      tot_reported = sum(reported_ind),
      tot_wo_forage = sum(reported_ind[!forage]),
      .groups = "drop")

  species_base <- located %>%
    filter(!forage) %>%
    group_by(lat, lon, c_number, fao_name, f_gear_code,
             species_name, mapping_cat,
             sp_all, sp_est, genus_all, genus_est) %>%
    summarise(tot_catch = sum(reported_ind), .groups = "drop")

  list(
    cell_gear = as.data.table(cell_gear),
    species_base = as.data.table(species_base))
}

thresholds <- c(0.3, 0.5, 0.7, 1)

apply_ei <- function(species_dt, flag, ei_dt) {
  out <- copy(species_dt)
  out[, farmable := get(flag)]
  out[ei_dt, ei := i.ei, on = "mapping_cat"]
  out[farmable == TRUE & is.na(ei), ei := 0]
  out[farmable == FALSE, ei := 0]
  out[, droppable_t := fifelse(farmable, tot_catch * pmax(0, 1 - ei), 0)]
  out[, seed_retained_t := fifelse(farmable, tot_catch - droppable_t, 0)]
  out[]
}

cell_seed_totals <- function(species_ei) {
  species_ei[, .(
    droppable_farmable_t = sum(droppable_t),
    seed_retained_t = sum(seed_retained_t),
    farmable_t = sum(tot_catch[farmable])
  ), by = .(lat, lon, c_number, f_gear_code)]
}

summarise_run <- function(cell_gear, species_ei, cell_seed, scenario, level,
                          establishment, threshold, grid, fished_area, ei_bound) {
  cell_run <- merge(
    cell_gear, cell_seed,
    by = c("lat", "lon", "c_number", "f_gear_code"),
    all.x = TRUE)
  cell_run[is.na(droppable_farmable_t), `:=`(
    droppable_farmable_t = 0, seed_retained_t = 0, farmable_t = 0)]
  cell_run[, prop_droppable := fifelse(tot_reported > 0,
                                      droppable_farmable_t / tot_reported, NA_real_)]
  cell_run[, exited := !is.na(prop_droppable) & prop_droppable >= threshold]
  cell_run[, dropped := fifelse(exited,
                               tot_wo_forage - seed_retained_t,
                               droppable_farmable_t)]

  exit_keys <- cell_run[exited == TRUE, .(lat, lon, c_number, f_gear_code)]
  cascade_t <- species_ei[farmable == FALSE][
    exit_keys, on = .(lat, lon, c_number, f_gear_code), nomatch = 0L
  ][, sum(tot_catch)]
  if (length(cascade_t) == 0 || is.na(cascade_t)) cascade_t <- 0

  dropped_t <- cell_run[, sum(dropped)]
  droppable_farmable_t <- cell_run[, sum(droppable_farmable_t)]
  species_drop_t <- droppable_farmable_t + cascade_t

  benthic <- cell_run[f_gear_code %in% 4:6, .(
    benthic_reported_t = sum(tot_reported),
    benthic_drop_t = sum(dropped))]

  pooled <- cell_run[, .(
    area_km2 = area_km2[1],
    tot_reported = sum(tot_reported),
    catch_drop = sum(dropped),
    entire_exit = all(exited)
  ), by = .(lat, lon)]
  pooled[, prop_drop := fifelse(tot_reported > 0, catch_drop / tot_reported, NA_real_)]

  n_cells <- nrow(pooled)
  some_reduction <- pooled$catch_drop > 1
  reduction_ge_50 <- !is.na(pooled$prop_drop) & pooled$prop_drop >= 0.5
  area_drop_gt_1t_km2 <- sum(pooled$area_km2[some_reduction], na.rm = TRUE)
  area_drop_ge_50_km2 <- sum(pooled$area_km2[reduction_ge_50], na.rm = TRUE)
  area_entire_exit_km2 <- sum(pooled$area_km2[pooled$entire_exit], na.rm = TRUE)

  tibble(
    grid = grid,
    scenario = scenario,
    level = level,
    establishment = establishment,
    ei_bound = ei_bound,
    exit_threshold = threshold,
    farmable_t = cell_run[, sum(farmable_t)],
    droppable_farmable_t = droppable_farmable_t,
    seed_retained_t = cell_run[, sum(seed_retained_t)],
    dropped_t = dropped_t,
    cascade_t = dropped_t - droppable_farmable_t,
    additional_farming_t = droppable_farmable_t,
    species_drop_t = species_drop_t,
    benthic_reported_t = benthic$benthic_reported_t,
    benthic_drop_t = benthic$benthic_drop_t,
    benthic_prop = benthic$benthic_drop_t / benthic$benthic_reported_t,
    cells_prop_ge_threshold = sum(pooled$prop_drop >= threshold, na.rm = TRUE),
    area_prop_ge_threshold_km2 = sum(pooled$area_km2[pooled$prop_drop >= threshold], na.rm = TRUE),
    fished_area_km2 = fished_area,
    share_fished_area_ge_threshold = sum(pooled$area_km2[pooled$prop_drop >= threshold], na.rm = TRUE) / fished_area,
    n_cells = n_cells,
    area_drop_gt_1t_km2 = area_drop_gt_1t_km2,
    share_fished_area_drop_gt_1t = area_drop_gt_1t_km2 / fished_area,
    share_cells_drop_gt_1t = sum(some_reduction, na.rm = TRUE) / n_cells,
    area_drop_ge_50_km2 = area_drop_ge_50_km2,
    share_fished_area_drop_ge_50 = area_drop_ge_50_km2 / fished_area,
    share_cells_drop_ge_50 = sum(reduction_ge_50, na.rm = TRUE) / n_cells,
    area_entire_exit_km2 = area_entire_exit_km2,
    share_fished_area_entire_exit = area_entire_exit_km2 / fished_area,
    share_cells_entire_exit = sum(pooled$entire_exit, na.rm = TRUE) / n_cells)
}

seafood_drop_run <- function(species_ei, cell_gear, cell_seed, ei_bound) {
  cell_run <- merge(
    cell_gear[, .(lat, lon, c_number, f_gear_code, tot_reported)],
    cell_seed,
    by = c("lat", "lon", "c_number", "f_gear_code"),
    all.x = TRUE)
  cell_run[is.na(droppable_farmable_t), droppable_farmable_t := 0]
  cell_run[, prop_droppable := fifelse(tot_reported > 0,
                                      droppable_farmable_t / tot_reported, NA_real_)]

  group_base <- species_ei[, .(
    farmable_t = sum(tot_catch[farmable]),
    droppable_farmable_t = sum(droppable_t),
    seed_retained_t = sum(seed_retained_t)
  ), by = mapping_cat]
  group_base[is.na(mapping_cat), mapping_cat := "Unmapped"]

  rbindlist(lapply(c(0.3, 0.5, 0.7), function(threshold) {
    exit_keys <- cell_run[!is.na(prop_droppable) & prop_droppable >= threshold,
                          .(lat, lon, c_number, f_gear_code)]
    cascade <- species_ei[farmable == FALSE][
      exit_keys, on = .(lat, lon, c_number, f_gear_code), nomatch = 0L
    ][, .(cascade_t = sum(tot_catch)), by = mapping_cat]
    cascade[is.na(mapping_cat), mapping_cat := "Unmapped"]

    out <- merge(group_base, cascade, by = "mapping_cat", all.x = TRUE)
    out[is.na(cascade_t), cascade_t := 0]
    out[, `:=`(
      dropped_t = droppable_farmable_t + cascade_t,
      additional_farming_t = droppable_farmable_t,
      ei_bound = ei_bound,
      exit_threshold = threshold,
      exit_label = paste0(threshold * 100, "%"))]
    out[]
  }))
}

# Country x seafood-group dropped catch. Same drop rule as summarise_run().
country_seafood_drop <- function(species_ei, cell_gear, cell_seed, threshold = 0.5) {
  cell_run <- merge(
    cell_gear[, .(lat, lon, c_number, f_gear_code, tot_reported)],
    cell_seed,
    by = c("lat", "lon", "c_number", "f_gear_code"),
    all.x = TRUE)
  cell_run[is.na(droppable_farmable_t), droppable_farmable_t := 0]
  cell_run[, prop_droppable := fifelse(tot_reported > 0,
                                      droppable_farmable_t / tot_reported, NA_real_)]
  exit_keys <- cell_run[!is.na(prop_droppable) & prop_droppable >= threshold,
                        .(lat, lon, c_number, f_gear_code, exited = TRUE)]

  drops <- copy(species_ei)
  drops[exit_keys, exited := i.exited, on = .(lat, lon, c_number, f_gear_code)]
  drops[is.na(exited), exited := FALSE]
  drops[, catch_drop := fifelse(farmable, droppable_t, fifelse(exited, tot_catch, 0))]
  drops[catch_drop > 0, .(dropped_t = sum(catch_drop)),
        by = .(fao_name, mapping_cat)]
}

# Cell-level catch drop for maps. Same drop rule as summarise_run().
spatial_drop_cells <- function(cell_gear, cell_seed, threshold, scenario, level,
                               establishment) {
  cell_run <- merge(
    cell_gear, cell_seed,
    by = c("lat", "lon", "c_number", "f_gear_code"),
    all.x = TRUE)
  cell_run[is.na(droppable_farmable_t), `:=`(
    droppable_farmable_t = 0, seed_retained_t = 0, farmable_t = 0)]
  cell_run[, prop_droppable := fifelse(tot_reported > 0,
                                      droppable_farmable_t / tot_reported, NA_real_)]
  cell_run[, exited := !is.na(prop_droppable) & prop_droppable >= threshold]
  cell_run[, dropped := fifelse(exited,
                               tot_wo_forage - seed_retained_t,
                               droppable_farmable_t)]

  pooled <- cell_run[, .(
    dest_area_km2 = area_km2[1],
    tot_reported = sum(tot_reported),
    catch_drop = sum(dropped)
  ), by = .(new_lat = lat, new_lon = lon)]
  pooled[, prop_drop := fifelse(tot_reported > 0, catch_drop / tot_reported * 100, NA_real_)]
  pooled[, `:=`(
    scenario = scenario,
    level = level,
    establishment = establishment)]
  pooled[]
}

#### --------------- 1. Both grids, EI bounds, and exit thresholds ---------- ####
grids <- list(
  reallocated = list(lat = "new_lat", lon = "new_lon", area = "dest_area_km2"),
  original = list(lat = "lat_centre", lon = "lon_centre", area = "ocean_areasqkm"))

summary_rows <- list()
seafood_rows <- list()
spatial_rows <- list()
country_drop <- NULL
r1_summary <- read_csv(file.path(out_dir, "drop_summary_Nov26_R1.csv"),
                       show_col_types = FALSE)

for (grid_name in names(grids)) {
  grid <- grids[[grid_name]]
  message("Preparing ", grid_name, " grid.")
  prepared <- prepare_grid(catch_flagged, grid$lat, grid$lon, grid$area)
  cell_gear <- prepared$cell_gear
  species_base <- prepared$species_base
  fished_area <- unique(cell_gear[, .(lat, lon, area_km2)])[, sum(area_km2, na.rm = TRUE)]

  if (grid_name == "reallocated") {
    zero_ei <- data.table(mapping_cat = seafood_levels, ei = 0)
    species_zero <- apply_ei(species_base, "sp_all", zero_ei)
    zero_seed <- cell_seed_totals(species_zero)
    zero_drop <- summarise_run(
      cell_gear, species_zero, zero_seed, "species_all", "species", "all",
      0.5, grid_name, fished_area, "none")
    r1_drop <- r1_summary %>%
      filter(grid == "reallocated", scenario == "species_all", exit_threshold == 0.5) %>%
      pull(dropped_t)
    message(
      "EI = 0 check, species_all reallocated 50%: v2 ",
      round(zero_drop$dropped_t), " t; R1 ", round(r1_drop), " t."
    )
    if (abs(zero_drop$dropped_t - r1_drop) > 1) {
      warning("EI = 0 drop does not match drop_summary_Nov26_R1.csv.")
    }
    rm(species_zero, zero_seed, zero_drop)
  }

  for (b in seq_len(nrow(ei_bounds))) {
    ei_bound <- ei_bounds$ei_bound[b]
    ei_dt <- as.data.table(seed_ratios)[, .(mapping_cat, ei = get(paste0("ei_", ei_bound)))]

    for (i in seq_len(nrow(scenarios))) {
      message(grid_name, " | ", ei_bound, " EI | ", scenarios$scenario[i])
      species_ei <- apply_ei(species_base, scenarios$flag[i], ei_dt)
      cell_seed <- cell_seed_totals(species_ei)

      for (threshold in thresholds) {
        summary_rows[[length(summary_rows) + 1]] <- summarise_run(
          cell_gear, species_ei, cell_seed,
          scenario = scenarios$scenario[i],
          level = scenarios$level[i],
          establishment = scenarios$establishment[i],
          threshold = threshold,
          grid = grid_name,
          fished_area = fished_area,
          ei_bound = ei_bound)
      }

      if (grid_name == "reallocated" && scenarios$scenario[i] == "species_all") {
        seafood_rows[[length(seafood_rows) + 1]] <- seafood_drop_run(
          species_ei, cell_gear, cell_seed, ei_bound)
      }

      if (grid_name == "reallocated" && ei_bound == "mid" &&
          scenarios$scenario[i] == "species_all") {
        country_drop <- country_seafood_drop(species_ei, cell_gear, cell_seed, 0.5)
      }

      # Fig. 3A uses the reallocated grid, midpoint EI, and 50% exit.
      if (grid_name == "reallocated" && ei_bound == "mid") {
        spatial_rows[[length(spatial_rows) + 1]] <- spatial_drop_cells(
          cell_gear, cell_seed, 0.5,
          scenarios$scenario[i], scenarios$level[i], scenarios$establishment[i])
      }
      rm(species_ei, cell_seed)
    }
  }
  rm(prepared, cell_gear, species_base)
  gc()
}

drop_summary <- bind_rows(summary_rows) %>%
  mutate(
    grid = factor(grid, c("reallocated", "original")),
    scenario = factor(scenario, scenarios$scenario),
    ei_bound = factor(ei_bound, c("low", "mid", "high"))) %>%
  arrange(grid, scenario, ei_bound, exit_threshold) %>%
  mutate(
    grid = as.character(grid),
    scenario = as.character(scenario),
    ei_bound = as.character(ei_bound))

if (any(abs(drop_summary$dropped_t - drop_summary$species_drop_t) > 1, na.rm = TRUE)) {
  warning("Species drop does not match the cell-gear drop for at least one scenario.")
}

if (any(abs(drop_summary$farmable_t - drop_summary$droppable_farmable_t -
            drop_summary$seed_retained_t) > 1, na.rm = TRUE)) {
  warning("Farmable catch does not equal droppable catch plus retained seed.")
}

seafood_drop <- rbindlist(seafood_rows) %>%
  as_tibble() %>%
  mutate(mapping_cat = factor(mapping_cat, levels = c(seafood_levels, "Unmapped"))) %>%
  arrange(ei_bound, exit_threshold, mapping_cat) %>%
  mutate(mapping_cat = as.character(mapping_cat))

tuna_farming <- seafood_drop %>%
  filter(mapping_cat == "Tunas") %>%
  summarise(
    max_additional_farming_t = max(additional_farming_t),
    max_droppable_farmable_t = max(droppable_farmable_t),
    .groups = "drop")
message(
  "Tuna additional farming across EI bounds and 30/50/70 exits: ",
  round(tuna_farming$max_additional_farming_t, 6), " t."
)
if (tuna_farming$max_additional_farming_t > 1e-6) {
  warning("Tuna additional farming is not zero.")
}

write_csv(drop_summary, file.path(out_dir, "drop_summary_Nov26_R1_v2.csv"))
write_csv(seafood_drop, file.path(out_dir, "dropped_catch_by_seafood_R1_v2.csv"))

if (is.null(country_drop) || nrow(country_drop) == 0) {
  stop("country_drop was not computed for midpoint EI, species_all, 50% exit.")
}
country_drop_path <- file.path(out_dir, "country_drop_Nov26_R1_seeding.csv")
write_csv(as_tibble(country_drop), country_drop_path)

spatial_drop <- rbindlist(spatial_rows) %>% as_tibble()
spatial_path <- file.path(out_dir, "spatial_catch_drop_Nov26_R1_seeding.csv")
write_csv(spatial_drop, spatial_path)

message("Wrote ", file.path(out_dir, "drop_summary_Nov26_R1_v2.csv"))
message("Wrote ", file.path(out_dir, "dropped_catch_by_seafood_R1_v2.csv"))
message("Wrote ", country_drop_path)
message("Wrote ", spatial_path)

headline <- drop_summary %>%
  filter(grid == "reallocated", scenario == "species_all", exit_threshold == 0.5) %>%
  dplyr::select(ei_bound, farmable_t, droppable_farmable_t, seed_retained_t,
                dropped_t, cascade_t, additional_farming_t,
                share_fished_area_ge_threshold, share_fished_area_entire_exit)

r1_headline <- r1_summary %>%
  filter(grid == "reallocated", scenario == "species_all", exit_threshold == 0.5) %>%
  transmute(
    ei_bound = "R1_no_seed",
    farmable_t = replaceable_t,
    droppable_farmable_t = replaceable_t,
    seed_retained_t = 0,
    dropped_t,
    cascade_t,
    additional_farming_t = dropped_t,
    share_fished_area_ge_threshold,
    share_fished_area_entire_exit)

print(bind_rows(r1_headline, headline), n = Inf)

print(
  seafood_drop %>%
    filter(exit_threshold == 0.5) %>%
    dplyr::select(ei_bound, mapping_cat, farmable_t, droppable_farmable_t,
                  seed_retained_t, cascade_t, dropped_t, additional_farming_t),
  n = Inf)

#### --------------- 2. Fig. 3A map, midpoint EI, 50% exit ---------------------- ####
# Reads the saved cell-level drop. After the setup lines, this section can run
# without repeating the scenario loop.
spatial_path <- file.path(out_dir, "spatial_catch_drop_Nov26_R1_seeding.csv")
spatial_drop <- read_csv(spatial_path, show_col_types = FALSE)

spatial_fig <- spatial_drop %>% filter(scenario == "species_all")
message(
  "Fig. 3A species-all drop: ", round(sum(spatial_fig$catch_drop)), " t across ",
  nrow(spatial_fig), " cells.")

land <- st_read(
  "/home/jacquemont/transversal-data/geography/NaturalEarth/ne_110m_land/ne_110m_land.shp",
  quiet = TRUE)

rob_drop <- spatial_fig %>%
  filter(!is.na(new_lon), !is.na(new_lat)) %>%
  mutate(
    lon = ifelse(new_lon > 180, new_lon - 360, new_lon),
    xmin = pmax(-179.999, lon - 0.25),
    xmax = pmin(179.999, lon + 0.25),
    ymin = pmax(-89.999, new_lat - 0.25),
    ymax = pmin(89.999, new_lat + 0.25)) %>%
  filter(xmin < xmax, ymin < ymax) %>%
  mutate(
    geometry = purrr::pmap(
      list(xmin, xmax, ymin, ymax),
      ~ st_polygon(list(matrix(
        c(..1, ..3,
          ..2, ..3,
          ..2, ..4,
          ..1, ..4,
          ..1, ..3),
        ncol = 2, byrow = TRUE
      ))))) %>%
  st_as_sf(crs = 4326) %>%
  st_transform("+proj=robin")

land_robin <- st_transform(land, "+proj=robin")

catch_drop_rob <- ggplot() +
  geom_sf(data = rob_drop, aes(fill = na_if(prop_drop,0)), color = NA) +
  geom_sf(data = land_robin, fill = "grey92", color = "grey40", linewidth = 0.2) +
  scale_fill_viridis(
    option = "mako", limits = c(0, 100), begin = 1, end = 0.2,
    na.value = "white",
    oob = scales::squish, name = "catch decrease (%)") +
  theme_void()+
  theme(legend.position = "bottom", legend.direction = "horizontal")
catch_drop_rob

fig3a_path <- file.path(fig_dir, "fig3A_R1_seeding.png")
ggsave(fig3a_path, catch_drop_rob, width = 7, height = 4, units = "in", dpi = 300)
message("Wrote ", fig3a_path)

#### --------------- 3. Fig. 3A barplots, Dropped-catch composition, global and by country ---- ####
# Midpoint EI, 50% exit, species-level substitution of all farmed taxa.
# Reads country_drop from the saved file, so this section can run after the
# setup lines without repeating the scenario loop.
# Same seafood colours and stack order as Fig. 3A in 1_mariculture_expansion_R1.R.
country_drop_path <- file.path(out_dir, "country_drop_Nov26_R1_seeding.csv")
country_drop <- read_csv(country_drop_path, show_col_types = FALSE)

seafood_colours <- c(
  "Salmonids" = "#01665e", "Marine fishes" = "#c7eae5", "Tunas" = "#80cdc1",
  "Crustaceans" = "#dfc27d", "Bivalves" = "#bf812d", "Shrimps" = "#8c510a")
species_group_colours <- c(
  "salmonids" = "#01665e", "other marine fishes" = "#c7eae5", "tunas" = "#80cdc1",
  "other crustaceans" = "#dfc27d", "bivalves" = "#bf812d", "shrimps" = "#8c510a")
levels_mariculture <- c("Marine fishes", "Salmonids", "Tunas", "Shrimps",
                        "Bivalves", "Crustaceans")
species_group_levels <- c("other crustaceans", "bivalves", "shrimps",
                          "other marine fishes", "tunas", "salmonids")

country_codes <- read_csv(
  file.path(proj, "data/raw-data/country_codes/watson_country_to_code.csv"),
  show_col_types = FALSE) %>%
  dplyr::select(watson_name, iso3 = group_with)

dropped_country <- country_drop %>%
  as_tibble() %>%
  mutate(
    mapping_cat = replace_na(mapping_cat, "Unmapped"),
    species_group = case_when(
      mapping_cat == "Marine fishes" ~ "other marine fishes",
      mapping_cat == "Tunas" ~ "tunas",
      mapping_cat == "Crustaceans" ~ "other crustaceans",
      mapping_cat == "Bivalves" ~ "bivalves",
      mapping_cat == "Shrimps" ~ "shrimps",
      mapping_cat == "Salmonids" ~ "salmonids",
      TRUE ~ NA_character_),
    species_group = factor(species_group, levels = species_group_levels)) %>%
  filter(fao_name != "Other nei", mapping_cat %in% levels_mariculture) %>%
  left_join(country_codes, by = c("fao_name" = "watson_name")) %>%
  group_by(iso3, species_group, mapping_cat) %>%
  summarise(dropped_t = sum(dropped_t), .groups = "drop") %>%
  group_by(iso3) %>%
  mutate(country_drop_t = sum(dropped_t)) %>%
  ungroup() %>%
  arrange(desc(country_drop_t), mapping_cat) %>%
  mutate(
    fao_name = countrycode(iso3, origin = "iso3c", destination = "country.name"),
    fao_name = if_else(is.na(fao_name), iso3, fao_name),
    fao_name = factor(fao_name, levels = rev(unique(fao_name))),
    mapping_cat = factor(mapping_cat, levels = rev(levels_mariculture)))

dropped_global <- dropped_country %>%
  group_by(mapping_cat, species_group) %>%
  summarise(dropped_t = sum(dropped_t), .groups = "drop") %>%
  mutate(mapping_cat = factor(mapping_cat, levels = rev(levels_mariculture)))

write_csv(
  dropped_country %>% mutate(across(c(fao_name, mapping_cat, species_group), as.character)),
  file.path(out_dir, "dropped_catch_by_seafood_country_R1_seeding.csv"))
write_csv(
  dropped_global %>% mutate(across(c(mapping_cat, species_group), as.character)),
  file.path(out_dir, "dropped_catch_by_seafood_global_R1_seeding.csv"))

fig_global <- ggplot(dropped_global, aes(x = 1, y = dropped_t / 1e6, fill = mapping_cat)) +
  geom_bar(position = "stack", stat = "identity", color = "black", linewidth = 0.3) +
  scale_fill_manual(values = seafood_colours, drop = FALSE) +
  theme_classic() +
  coord_flip() +
  theme(axis.text = element_text(size = 11)) +
  labs(y = "Million tonnes", x = "")
fig_global

fig_country <- ggplot(
  dropped_country[seq_len(min(99, nrow(dropped_country))), ],
  aes(x = fao_name, y = dropped_t / 1e6, fill = species_group)) +
  geom_bar(position = "stack", stat = "identity", color = "black", linewidth = 0.3, width = 0.8) +
  scale_fill_manual(values = species_group_colours, drop = FALSE) +
  theme_classic() +
  theme(axis.text = element_text(size = 11), legend.position = "none") +
  coord_flip() +
  scale_y_continuous(labels = scales::label_number(accuracy = 0.1))+
  labs(y = "Million tonnes", x = "")
fig_country

ms_fig_dir <- file.path(proj, "graphs/manuscript_figures/R1")
dir.create(ms_fig_dir, recursive = TRUE, showWarnings = FALSE)
global_path <- file.path(ms_fig_dir, "fig3A_global_Nov26_R1_seeding.png")
country_path <- file.path(ms_fig_dir, "fig3A_country_Nov26_R1_seeding.png")
ggsave(global_path, fig_global, width = 4, height = 1.1, units = "in", dpi = 300)
ggsave(country_path, fig_country, width = 4, height = 5, units = "in", dpi = 300)
message("Wrote ", global_path)
message("Wrote ", country_path)
message(
  "Global dropped catch in stacked bars: ",
  round(sum(dropped_global$dropped_t)), " t."
)

#### --------------- 4. SI map of farmable catch, four scenarios ---------------- ####
# Share of industrial catch that is farmable on the reallocated 0.5 degree grid.
# Four definitions, matching Fig. 1 and the drop scenarios:
#   species or genus substitution, all farmed taxa or well-established farming.
# Farmable catch does not depend on seeding or on the fishery-exit threshold.
# Forage stays in the denominator, as in Fig. 2A and Fig. S3.

#
# After the setup lines, this section can run from the saved cell table without
# repeating the drop analysis. If catch_flagged is in memory, the table is
# rebuilt and overwritten.

farmable_path <- file.path(out_dir, "spatial_farmable_Nov26_R1.csv")

if (exists("catch_flagged") && exists("sp_all_codes")) {
  farmable_cells <- catch_flagged %>%
    filter(!is.na(new_lat), !is.na(new_lon), reported_ind > 0) %>%
    group_by(new_lat, new_lon) %>%
    summarise(
      tot_reported = sum(reported_ind),
      species_all_t = sum(reported_ind[x3a_code %in% sp_all_codes]),
      species_established_t = sum(reported_ind[x3a_code %in% sp_est_codes]),
      genus_all_t = sum(reported_ind[genus %in% genus_all_names]),
      genus_established_t = sum(reported_ind[genus %in% genus_est_names]),
      .groups = "drop") %>%
    filter(tot_reported > 0) %>%
    mutate(
      species_all = 100 * species_all_t / tot_reported,
      species_established = 100 * species_established_t / tot_reported,
      genus_all = 100 * genus_all_t / tot_reported,
      genus_established = 100 * genus_established_t / tot_reported)
  write_csv(farmable_cells, farmable_path)
  message("Wrote ", farmable_path)
} else if (file.exists(farmable_path)) {
  farmable_cells <- read_csv(farmable_path, show_col_types = FALSE)
  message("Read ", farmable_path)
} else {
  stop("Run section 0 first, or provide ", farmable_path)
}

global_farmable <- farmable_cells %>%
  summarise(
    tot_t = sum(tot_reported),
    species_all = 100 * sum(species_all_t) / tot_t,
    species_established = 100 * sum(species_established_t) / tot_t,
    genus_all = 100 * sum(genus_all_t) / tot_t,
    genus_established = 100 * sum(genus_established_t) / tot_t)
print(global_farmable)

if (any(farmable_cells$species_established > farmable_cells$species_all + 1e-6) ||
    any(farmable_cells$genus_established > farmable_cells$genus_all + 1e-6)) {
  warning("Well-established farmable share exceeds the all-taxa share in at least one cell.")
}

land_farmable <- st_read(
  "/home/jacquemont/transversal-data/geography/NaturalEarth/ne_110m_land/ne_110m_land.shp",
  quiet = TRUE)

farmable_long <- farmable_cells %>%
  dplyr::select(new_lat, new_lon, species_all, species_established,
                genus_all, genus_established) %>%
  pivot_longer(
    cols = c(species_all, species_established, genus_all, genus_established),
    names_to = "scenario",
    values_to = "farmable_pct") %>%
  mutate(
    scenario = factor(
      scenario,
      levels = c("species_all", "species_established",
                 "genus_all", "genus_established"),
      labels = c("Species, all farmed taxa", "Species, well established",
                 "Genus, all farmed taxa", "Genus, well established")))

fig_farmable_si <- ggplot() +
  geom_tile(
    data = farmable_long,
    aes(x = new_lon, y = new_lat, fill = farmable_pct),
    width = 0.5, height = 0.5) +
  geom_sf(data = land_farmable, fill = "grey90", color = "grey70", linewidth = 0.1) +
  scale_fill_viridis_c(
    option = "magma", limits = c(0, 100), begin = 1, end = 0.15,
    oob = scales::squish, name = "farmable catch (%)") +
  coord_sf(xlim = c(-180, 180), ylim = c(-80, 84), expand = FALSE) +
  facet_wrap(~scenario, ncol = 2) +
  theme_classic() +
  theme(legend.position = "bottom") +
  labs(x = NULL, y = NULL)

fig_farmable_si

ms_fig_dir <- file.path(proj, "graphs/manuscript_figures/R1")
dir.create(ms_fig_dir, recursive = TRUE, showWarnings = FALSE)
farmable_fig_path <- file.path(ms_fig_dir, "figS_farmable_Nov26_R1.png")
ggsave(farmable_fig_path, fig_farmable_si, width = 12, height = 7.2, units = "in", dpi = 300)
message("Wrote ", farmable_fig_path)

#### --------------- 5. SI map of dropped catch, four scenarios ----------------- ####
# Share of industrial catch dropped on the reallocated 0.5 degree grid.
# Midpoint extraction intensity and 50% fishery-exit threshold.
# Four definitions: species or genus substitution, all farmed taxa or
# well-established farming. Dropped catch includes retained forage and
# retained seed catch in the denominator.
#
# After the setup lines, this section can run from the saved cell-level drop
# without repeating the scenario loop.

spatial_path <- file.path(out_dir, "spatial_catch_drop_Nov26_R1_seeding.csv")
if (!file.exists(spatial_path)) {
  stop("Run the drop analysis first, or provide ", spatial_path)
}
spatial_drop <- read_csv(spatial_path, show_col_types = FALSE)

drop_scenarios <- c("species_all", "species_established",
                    "genus_all", "genus_established")
missing_scenarios <- setdiff(drop_scenarios, unique(spatial_drop$scenario))
if (length(missing_scenarios) > 0) {
  stop("spatial drop file is missing scenarios: ",
       paste(missing_scenarios, collapse = ", "))
}

global_drop <- spatial_drop %>%
  filter(scenario %in% drop_scenarios) %>%
  group_by(scenario) %>%
  summarise(
    catch_t = sum(tot_reported),
    dropped_t = sum(catch_drop),
    dropped_pct = 100 * dropped_t / catch_t,
    .groups = "drop") %>%
  mutate(scenario = factor(scenario, levels = drop_scenarios)) %>%
  arrange(scenario)
print(global_drop)

land_drop <- st_read(
  "/home/jacquemont/transversal-data/geography/NaturalEarth/ne_110m_land/ne_110m_land.shp",
  quiet = TRUE)

drop_long <- spatial_drop %>%
  filter(scenario %in% drop_scenarios, !is.na(new_lat), !is.na(new_lon)) %>%
  mutate(
    scenario = factor(
      scenario,
      levels = drop_scenarios,
      labels = c("Species, all farmed taxa", "Species, well established",
                 "Genus, all farmed taxa", "Genus, well established")))

fig_drop_si <- ggplot() +
  geom_tile(
    data = drop_long,
    aes(x = new_lon, y = new_lat, fill = prop_drop),
    width = 0.5, height = 0.5) +
  geom_sf(data = land_drop, fill = "grey90", color = "grey70", linewidth = 0.1) +
  scale_fill_viridis_c(
    option = "magma", limits = c(0, 100), begin = 1, end = 0.15,
    oob = scales::squish, name = "catch dropped (%)") +
  coord_sf(xlim = c(-180, 180), ylim = c(-80, 84), expand = FALSE) +
  facet_wrap(~scenario, ncol = 2) +
  theme_classic() +
  theme(legend.position = "bottom") +
  labs(x = NULL, y = NULL)

fig_drop_si

ms_fig_dir <- file.path(proj, "graphs/manuscript_figures/R1")
dir.create(ms_fig_dir, recursive = TRUE, showWarnings = FALSE)
drop_fig_path <- file.path(ms_fig_dir, "figS_catch_drop_Nov26_R1.png")
ggsave(drop_fig_path, fig_drop_si, width = 12, height = 7.2, units = "in", dpi = 300)
message("Wrote ", drop_fig_path)
