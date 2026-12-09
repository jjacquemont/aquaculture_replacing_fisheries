# Drop catch that mariculture can replace, on the R1 half-degree grid.
#
# For each destination cell, fishing country, and gear:
#   1. Farmable catch is catch of taxa that are already farmed. Four definitions,
#      the same ones as 03_Replaceability_analyses.R and
#      05_spatial_distribution_replaceability.R:
#        species_all           species whose farming averages more than 1 t/year
#        species_established   species averaging more than 2,900 t/year for more than 4 years
#        genus_all             any caught species in a genus that is farmed at more than 1 t/year
#        genus_established     genus classed "Strongly established"
#                              (combined production > 2,900 t/year and longest species record > 4 years)
#   2. Forage fish are kept. They are left out of farmable catch and out of the
#      tonnes dropped, and they stay in the denominator of the proportion dropped.
#   3. Where farmable catch reaches the exit threshold in that cell-country-gear,
#      the other non-forage catch there is dropped as well. The default threshold
#      is half of all catch. Every scenario, on both cell sets, is also
#      reported at 30% and 70%.
#
# species_catch_drop_Nov26_R1.csv is every definition on the reallocated grid
# at the 50% threshold. species_catch_drop_species_all_thresholds_Nov26_R1.csv
# is species-level, all farmed taxa, with the tonnes dropped at 30%, 50%, and
# 70% on the same row. 2_species_to_mariculture_cat.R reads that file.
# species_catch_drop_species_all_50_original_Nov26_R1.csv is species-level,
# all farmed taxa, at 50% on Watson cell centres. Area is ocean_areasqkm,
# stored as area_km2. The habitat script reads that file.
#
# Two cell sets, both joined on Watson cell id:
#   reallocated  new_lat/new_lon, the northeast corner of the 0.5 degree GFW cell.
#                Area is dest_area_km2. Do not add 0.25 degree again.
#   original     Watson centre (lon_centre, lat_centre) and ocean_areasqkm.
# Maps are drawn for the reallocated cells at the 50% threshold only.

library(tidyverse)
library(data.table)
library(janitor)
library(viridis)
library(sf)

data_dir <- "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data"
out_dir <- "/home/jacquemont/aquaculture_replacing_fisheries/results/2-fisheries-reduction"
fig_dir <- "/home/jacquemont/aquaculture_replacing_fisheries/graphs/fishing_reduction"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

scenarios <- tibble::tribble(
  ~scenario, ~level, ~establishment, ~flag,
  "species_all", "species", "all", "sp_all",
  "species_established", "species", "established", "sp_est",
  "genus_all", "genus", "all", "genus_all",
  "genus_established", "genus", "established", "genus_est"
)

#### --------------- 0. Data ----------------------- ####

# One destination per Watson cell. new_lat/new_lon are the GFW corner, not the
# Watson centre. dest_area_km2 is the area of the cell catch was moved to.
cell_realloc <- fread(
  file.path(data_dir, "catch_reallocated_0.5_Nov26_R1.csv"),
  select = c("cell", "new_lat", "new_lon", "dest_area_km2")
)[, .(
  new_lat = round(new_lat[1], 1),
  new_lon = round(new_lon[1], 1),
  dest_area_km2 = dest_area_km2[1]
), by = cell]
cell_realloc[, cell := as.integer(cell)]

# Original cells are the Watson centres, not the GFW corners.
cells_original <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv",
                           show_col_types = FALSE) %>%
  clean_names() %>%
  transmute(cell = as.integer(cell), lat_centre, lon_centre, ocean_areasqkm)

# R1 catch is a 3-year total. Species names are already lowercase, with spaces,
# and FAO synonyms have already been applied. Divide by 3 for the annual mean.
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
# Herrings, sardines, and anchovies, plus the forage list in Catch_Spp_Grps.
# Match on lowercase scientific names. Single-word entries are genera.
sp_info <- read_csv(
  "/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/aquaculture/FAO_2025/CL_FI_SPECIES_GROUPS.csv",
  show_col_types = FALSE) %>%
  clean_names() %>%
  mutate(scientific_name = str_to_lower(str_squish(scientific_name)))

forage_fao <- sp_info %>%
  filter(isscaap_group_en == "Herrings, sardines, anchovies") %>%
  filter(scientific_name != "")

forage_list <- read_csv(
  "/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/fisheries/Catch_Spp_Grps.csv",
  show_col_types = FALSE) %>%
  filter(Forage_fish == "yes") %>%
  mutate(taxon = str_to_lower(str_squish(TaxonName))) %>%
  filter(taxon != "")

forage_species <- unique(c(forage_fao$scientific_name, forage_list$taxon))
forage_genera <- unique(c(
  sub(" .*", "", forage_fao$scientific_name),
  forage_list$taxon[!str_detect(forage_list$taxon, " ")]
))

#### --------------- 0.2 Attach both cell sets ------------------------------ ####
# Reallocated coordinates are the GFW corner. Original coordinates are the
# Watson centre. Rows missing one of those stay in the other cell set.
catch_flagged <- catch_disag %>%
  left_join(as_tibble(cell_realloc), by = c("loiczid" = "cell")) %>%
  left_join(cells_original, by = c("loiczid" = "cell")) %>%
  left_join(w_country, by = c("c_number" = "cnumber")) %>%
  mutate(
    forage = species_name %in% forage_species | genus %in% forage_genera,
    # Forage stays in the water, so it cannot count as farmable catch.
    sp_all = !forage & x3a_code %in% sp_all_codes,
    sp_est = !forage & x3a_code %in% sp_est_codes,
    genus_all = !forage & genus %in% genus_all_names,
    genus_est = !forage & genus %in% genus_est_names
  )

message(
  "Annual catch: ", round(sum(catch_flagged$reported_ind)), " t. ",
  "No destination cell: ", round(sum(catch_flagged$reported_ind[is.na(catch_flagged$new_lat)])), " t. ",
  "No Watson centre: ", round(sum(catch_flagged$reported_ind[is.na(catch_flagged$lat_centre)])), " t."
)

# Collapse catch onto one grid. lat/lon/area_km2 are the coordinates of that grid.
prepare_grid <- function(catch_df, lat_col, lon_col, area_col) {
  located <- catch_df %>%
    filter(!is.na(.data[[lat_col]]), !is.na(.data[[lon_col]])) %>%
    mutate(
      lat = .data[[lat_col]],
      lon = .data[[lon_col]],
      area_km2 = .data[[area_col]]
    )

  cell_gear <- located %>%
    group_by(lat, lon, c_number, fao_name, f_gear_code) %>%
    summarise(
      area_km2 = area_km2[1],
      tot_reported = sum(reported_ind),
      tot_wo_forage = sum(reported_ind[!forage]),
      rep_species_all = sum(reported_ind[sp_all]),
      rep_species_established = sum(reported_ind[sp_est]),
      rep_genus_all = sum(reported_ind[genus_all]),
      rep_genus_established = sum(reported_ind[genus_est]),
      .groups = "drop"
    ) %>%
    mutate(cpua = if_else(area_km2 > 0, tot_reported / area_km2, NA_real_))

  for (s in scenarios$scenario) {
    rep <- cell_gear[[paste0("rep_", s)]]
    if (any(rep > cell_gear$tot_wo_forage + 1e-6, na.rm = TRUE)) {
      stop("Farmable catch exceeds non-forage catch for scenario ", s, ".")
    }
    cell_gear[[paste0("prop_", s)]] <- if_else(
      cell_gear$tot_reported > 0, rep / cell_gear$tot_reported, NA_real_
    )
  }

  species_base <- located %>%
    filter(!forage) %>%
    group_by(lat, lon, c_number, fao_name, f_gear_code,
             species_name, genus, x3a_code, sp_all, sp_est, genus_all, genus_est) %>%
    summarise(tot_catch = sum(reported_ind), .groups = "drop") %>%
    inner_join(
      cell_gear %>% dplyr::select(lat, lon, c_number, f_gear_code, area_km2, starts_with("prop_")),
      by = c("lat", "lon", "c_number", "f_gear_code")
    )

  list(cell_gear = cell_gear, species_base = species_base)
}

# Every farmed-taxon definition and both cell sets are run at 30%, 50%, 70%, and 100 % (functionally: no induced exit).
thresholds_for <- function(grid, scenario) {
  c(0.3, 0.5, 0.7, 1)}

summarise_run <- function(cell_gear, species_base, scenario, level, establishment,
                          flag, threshold, grid, fished_area) {
  prop_name <- paste0("prop_", scenario)
  rep <- cell_gear[[paste0("rep_", scenario)]]
  prop <- cell_gear[[prop_name]]
  dropped <- if_else(!is.na(prop) & prop >= threshold, cell_gear$tot_wo_forage, rep)

  species_prop <- species_base[[prop_name]]
  species_drop_t <- sum(
    species_base$tot_catch[
      species_base[[flag]] | (!is.na(species_prop) & species_prop >= threshold)
    ],
    na.rm = TRUE
  )

  benthic <- cell_gear %>%
    mutate(.drop = dropped) %>%
    filter(f_gear_code %in% 4:6) %>%
    summarise(
      benthic_reported_t = sum(tot_reported),
      benthic_drop_t = sum(.drop),
      .groups = "drop"
    )

  # A cell is entirely exited only when every country-gear fishery in it has
  # itself reached this row's exit threshold. Forage in those fisheries stays.
  # A pooled drop of 50% can still include fisheries that have not exited.
  pooled <- cell_gear %>%
    mutate(
      .drop = dropped,
      .exited = !is.na(prop) & prop >= threshold
    ) %>%
    group_by(lat, lon) %>%
    summarise(
      area_km2 = area_km2[1],
      tot_reported = sum(tot_reported),
      catch_drop = sum(.drop),
      entire_exit = all(.exited),
      .groups = "drop"
    ) %>%
    mutate(prop_drop = if_else(tot_reported > 0, catch_drop / tot_reported, NA_real_))

  n_cells <- nrow(pooled)
  some_reduction <- pooled$catch_drop > 1
  reduction_ge_50 <- !is.na(pooled$prop_drop) & pooled$prop_drop >= 0.5
  entire_exit <- pooled$entire_exit
  area_drop_gt_1t_km2 <- sum(pooled$area_km2[some_reduction], na.rm = TRUE)
  area_drop_ge_50_km2 <- sum(pooled$area_km2[reduction_ge_50], na.rm = TRUE)
  area_entire_exit_km2 <- sum(pooled$area_km2[entire_exit], na.rm = TRUE)

  tibble(
    grid = grid,
    scenario = scenario,
    level = level,
    establishment = establishment,
    exit_threshold = threshold,
    replaceable_t = sum(rep, na.rm = TRUE),
    dropped_t = sum(dropped, na.rm = TRUE),
    cascade_t = sum(dropped, na.rm = TRUE) - sum(rep, na.rm = TRUE),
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
    share_cells_entire_exit = sum(entire_exit, na.rm = TRUE) / n_cells
  )
}

#### --------------- 1. Both grids, and the threshold runs ------------------- ####
grids <- list(
  reallocated = list(lat = "new_lat", lon = "new_lon", area = "dest_area_km2"),
  original = list(lat = "lat_centre", lon = "lon_centre", area = "ocean_areasqkm"))

summary_rows <- list()
cell_scenario <- NULL

for (grid_name in names(grids)) {
  grid <- grids[[grid_name]]
  prepared <- prepare_grid(catch_flagged, grid$lat, grid$lon, grid$area)
  cell_gear <- prepared$cell_gear
  species_base <- prepared$species_base
  fished_area <- cell_gear %>%
    distinct(lat, lon, area_km2) %>%
    summarise(area_km2 = sum(area_km2, na.rm = TRUE), .groups = "drop") %>%
    pull(area_km2)

  # Cell totals and the four-definition species file stay at the 50% threshold.
  # The species-all threshold file also stores the 30% and 70% drops.
  if (grid_name == "reallocated") {
    cell_out <- cell_gear
    for (s in scenarios$scenario) {
      prop <- cell_out[[paste0("prop_", s)]]
      rep <- cell_out[[paste0("rep_", s)]]
      cell_out[[paste0("drop_", s)]] <- if_else(
        !is.na(prop) & prop >= 0.5, cell_out$tot_wo_forage, rep
      )
    }
    write_csv(
      cell_out %>% rename(new_lat = lat, new_lon = lon, dest_area_km2 = area_km2),
      file.path(out_dir, "prop_drop_cell_Nov26_R1.csv")
    )

    species_drop <- purrr::pmap_dfr(scenarios, function(scenario, level, establishment, flag) {
      prop_col <- paste0("prop_", scenario)
      species_base %>%
        mutate(
          farmable = .data[[flag]],
          catch_drop = case_when(
            farmable ~ tot_catch,
            .data[[prop_col]] >= 0.5 ~ tot_catch,
            TRUE ~ 0
          ),
          drop_reason = case_when(
            farmable & catch_drop > 0 ~ "farmable",
            catch_drop > 0 ~ "cooccurring",
            TRUE ~ NA_character_
          ),
          scenario = scenario,
          level = level,
          establishment = establishment
        ) %>%
        filter(catch_drop > 0) %>%
        transmute(
          scenario, level, establishment, exit_threshold = 0.5,
          new_lat = lat, new_lon = lon, c_number, fao_name, f_gear_code,
          species_name, genus, x3a_code, tot_catch, catch_drop, drop_reason
        )
    })
    write_csv(species_drop, file.path(out_dir, "species_catch_drop_Nov26_R1.csv"))
    rm(species_drop)

    # One row per species in a cell, country, and gear. drop_t_30 is the high
    # estimate, drop_t_50 the midpoint, and drop_t_70 the low estimate.
    species_thresholds <- species_base %>%
      mutate(
        drop_t_30 = if_else(sp_all | (!is.na(prop_species_all) & prop_species_all >= 0.3), tot_catch, 0),
        drop_t_50 = if_else(sp_all | (!is.na(prop_species_all) & prop_species_all >= 0.5), tot_catch, 0),
        drop_t_70 = if_else(sp_all | (!is.na(prop_species_all) & prop_species_all >= 0.7), tot_catch, 0)
      ) %>%
      filter(drop_t_30 > 0) %>%
      transmute(
        scenario = "species_all", level = "species", establishment = "all",
        new_lat = lat, new_lon = lon, c_number, fao_name, f_gear_code,
        species_name, genus, x3a_code, tot_catch,
        drop_t_30, drop_t_50, drop_t_70
      )
    write_csv(
      species_thresholds,
      file.path(out_dir, "species_catch_drop_species_all_thresholds_Nov26_R1.csv")
    )
    message(
      "Species-all drop written: 30% ", round(sum(species_thresholds$drop_t_30)),
      " t; 50% ", round(sum(species_thresholds$drop_t_50)),
      " t; 70% ", round(sum(species_thresholds$drop_t_70)), " t."
    )
    rm(species_thresholds)
  }

  # Watson centres. The 50% test is applied on this grid, not by moving the
  # reallocated drop back to the cells it came from.
  if (grid_name == "original") {
    species_original <- species_base %>%
      mutate(
        catch_drop = if_else(
          sp_all | (!is.na(prop_species_all) & prop_species_all >= 0.5),
          tot_catch,
          0
        )
      ) %>%
      filter(catch_drop > 0) %>%
      transmute(
        scenario = "species_all",
        level = "species",
        establishment = "all",
        exit_threshold = 0.5,
        lat_centre = lat,
        lon_centre = lon,
        area_km2,
        c_number,
        fao_name,
        f_gear_code,
        species_name,
        genus,
        x3a_code,
        tot_catch,
        catch_drop
      )
    write_csv(
      species_original,
      file.path(out_dir, "species_catch_drop_species_all_50_original_Nov26_R1.csv")
    )
    message(
      "Original-grid species-all drop at 50%: ",
      round(sum(species_original$catch_drop)), " t."
    )
    rm(species_original)
  }

  for (i in seq_len(nrow(scenarios))) {
    for (threshold in thresholds_for(grid_name, scenarios$scenario[i])) {
      summary_rows[[length(summary_rows) + 1]] <- summarise_run(
        cell_gear, species_base,
        scenario = scenarios$scenario[i],
        level = scenarios$level[i],
        establishment = scenarios$establishment[i],
        flag = scenarios$flag[i],
        threshold = threshold,
        grid = grid_name,
        fished_area = fished_area
      )
      if (grid_name == "reallocated" && threshold == 0.5) {
        rep <- cell_gear[[paste0("rep_", scenarios$scenario[i])]]
        prop <- cell_gear[[paste0("prop_", scenarios$scenario[i])]]
        dropped <- if_else(!is.na(prop) & prop >= 0.5, cell_gear$tot_wo_forage, rep)
        cell_scenario <- bind_rows(cell_scenario, cell_gear %>%
          mutate(.drop = dropped) %>%
          group_by(new_lat = lat, new_lon = lon) %>%
          summarise(
            dest_area_km2 = area_km2[1],
            tot_reported = sum(tot_reported),
            catch_drop = sum(.drop),
            .groups = "drop"
          ) %>%
          mutate(
            prop_drop = if_else(tot_reported > 0, catch_drop / tot_reported * 100, NA_real_),
            scenario = scenarios$scenario[i],
            level = scenarios$level[i],
            establishment = scenarios$establishment[i]
          ))
      }
    }
  }
  rm(prepared, cell_gear, species_base)
}

drop_summary <- bind_rows(summary_rows) %>%
  mutate(
    grid = factor(grid, c("reallocated", "original")),
    scenario = factor(scenario, scenarios$scenario)
  ) %>%
  arrange(grid, scenario, exit_threshold) %>%
  mutate(grid = as.character(grid), scenario = as.character(scenario)) %>%
  dplyr::select(grid, scenario, level, establishment, exit_threshold,
                replaceable_t, dropped_t, cascade_t, species_drop_t,
                benthic_reported_t, benthic_drop_t, benthic_prop,
                cells_prop_ge_threshold, area_prop_ge_threshold_km2,
                fished_area_km2, share_fished_area_ge_threshold,
                n_cells,
                area_drop_gt_1t_km2, share_fished_area_drop_gt_1t, share_cells_drop_gt_1t,
                area_drop_ge_50_km2, share_fished_area_drop_ge_50, share_cells_drop_ge_50,
                area_entire_exit_km2, share_fished_area_entire_exit, share_cells_entire_exit)

if (any(abs(drop_summary$dropped_t - drop_summary$species_drop_t) > 1, na.rm = TRUE)) {
  warning("Species drop does not match the cell-gear drop for at least one scenario.")
}

write_csv(drop_summary, file.path(out_dir, "drop_summary_Nov26_R1.csv"))
write_csv(cell_scenario, file.path(out_dir, "spatial_catch_drop_Nov26_R1.csv"))



# --------------- 4. Maps ------------------------------------------------- ####
vir_colors <- rev(viridis(100))
my_colors <- c("white", vir_colors)

# Coastline only. The EEZ shapefile has invalid rings and is not needed to read the drop.
land_sf <- st_read("/home/jacquemont/transversal-data/geography/NaturalEarth/ne_110m_land/ne_110m_land.shp") 

forage_map <- catch_flagged %>%
  filter(forage, !is.na(new_lat), !is.na(new_lon)) %>%
  group_by(new_lat, new_lon) %>%
  summarise(catch_ton = sum(reported_ind), .groups = "drop") %>%
  filter(catch_ton > 1)

ggplot() +
  geom_tile(data = forage_map, aes(x = new_lon, y = new_lat, fill = catch_ton)) +
  scale_fill_gradientn(colours = my_colors, trans = "sqrt") +
  theme_classic() +
  labs(fill = "catch (tonnes)", title = "Forage-fish catch, annual mean")
ggsave(file.path(fig_dir, "forage_catch_Nov26_R1.png"),
       width = 5, height = 4, units = "in", dpi = 300)

scenario_titles <- c(
  species_all = "Species, all farmed taxa",
  species_established = "Species, well established",
  genus_all = "Genus, all farmed taxa",
  genus_established = "Genus, well established"
)

for (s in scenarios$scenario) {
  map_df <- cell_scenario %>% filter(scenario == s)
  map_plot <- ggplot() +
    geom_tile(data = map_df, aes(x = new_lon, y = new_lat, fill = prop_drop)) +
    scale_fill_viridis_c(option = "magma", limits = c(0, 100),
                         begin = 1, end = 0, oob = scales::squish) +
    theme_classic() +
    labs(fill = "catch dropped (%)", title = scenario_titles[[s]])
  if (!is.null(land_sf)) {
    map_plot <- map_plot +
      geom_sf(data = land_sf, fill = "grey90", color = "grey70", linewidth = 0.1)
  }
  ggsave(file.path(fig_dir, paste0("map_catch_drop_", s, "_Nov26_R1.png")),
         plot = map_plot, width = 7, height = 6, units = "in", dpi = 300)
}


## ------------- Fig 3A -----------
spatial_drop <- read_csv(
  "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/spatial_catch_drop_Nov26_R1.csv",
  show_col_types = FALSE) %>%
  filter(scenario == "species_all")

land <- st_read(
  "/home/jacquemont/transversal-data/geography/NaturalEarth/ne_110m_land/ne_110m_land.shp",
  quiet = TRUE)

### Robinsion reprojection
rob_drop <- spatial_drop %>%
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
  geom_sf(data = rob_drop, aes(fill = prop_drop), color = NA) +
  geom_sf(data = land_robin, fill = "lightgrey", color = "grey40", linewidth = 0.2) +
  scale_fill_viridis(
    option = "magma", limits = c(0, 100), begin = 1, end = 0,
    oob = scales::squish, name = "catch decrease (%)") +
  theme_void()
catch_drop_rob

ggsave(
  "/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/fig3A_R1.png",
  catch_drop_rob, width = 7, height = 4, units = "in", dpi = 300)

