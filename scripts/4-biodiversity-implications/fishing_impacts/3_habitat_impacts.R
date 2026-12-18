# Habitat disruption per tonne seafood group fished.
#
# Every reported tonne of catch is assigned with the seafood crosswalk
# (fished_sp_to_mariculture_cat), restricted to strict ISSCAAP members of each
# group. Non-strict leftovers (e.g. squids in Marine fishes, abalones in
# Bivalves) are left out, matching 2_wild_biomass_extraction.R. Forage fish
# is removed from the seafood groups and computed on its own in section 4,
# per tonne of forage fish, for the aquafeed script. Species the crosswalk
# leaves blank stay out.
#
# Two catch grids: "original" and "reallocated".
# "original" places catch on Watson cell centres
#
# The gear threshold is a percentile of catch per km2 per NPP, from all catch
# of that gear, including catch with no seafood category and forage fish. It is not
# recomputed on one seafood group. Each group's catch is divided by cell
# area, NPP, and that threshold, then capped at 1.
#   low disruption estimate  = vulnerability minus 0.1, divided by the 99.9th percentile
#   mid  disruption estimate = vulnerability divided by 4, divided by the 99.5th percentile
#   high disruption estimate = vulnerability plus 0.1, divided by the 99th percentile
#
# Within one seafood group, pressure x vulnerability is summed across gears
# and capped at 1, so that habitat disruption can never exceed the area
# of the habitat itself. That fraction is then multiplied by the share of the cell
# that is the habitat (%), and by the cell area (100 km2). The area-equivalent
# therefore cannot exceed the habitat that is actually in the cell. It is
# divided by the group's assigned tonnes.
#
# Rows with a habitat are km2 per tonne in that habitat. The row with habitat
# blank sums habitats (overlapping habitats are counted more than once).
# Use one or the other, not both.
#
# Intermediate maps are written to graphs/impacts/R1/habitat_steps/. They show
# gear pressure, the seafood footprint, the footprint projected onto the
# habitat grid, and pressure x vulnerability before and after the cap.

library(tidyverse)
library(terra)
library(data.table)
library(janitor)

#-------------------- 0. Downloads  -------------------------------------
## ------------------ 0.1. Helpers -----------------
proj <- "/home/jacquemont/aquaculture_replacing_fisheries"
pressure_path <- file.path(proj, "results/4-fishing-pressures/pressure_per_tonne_R1.csv")
fig_dir <- file.path(proj, "graphs/impacts/R1")
step_dir <- file.path(fig_dir, "habitat_steps")
dir.create(dirname(pressure_path), recursive = TRUE, showWarnings = FALSE)
dir.create(step_dir, recursive = TRUE, showWarnings = FALSE)

seafood_levels <- c("Tunas", "Marine fishes", "Salmonids", "Bivalves", "Crustaceans", "Shrimps")
# Maps use these two habitats so the cap is visible on a seabed and a
# water-column layer without drawing every habitat.
cap_habitats <- c("soft-shelf", "surface-waters")
fishing_gears <- list(
  dem_dest = c(5, 6),
  dem_nd_hb = c(4, 9, 11),
  dem_nd_lb = 1,
  pel_lb = c(2, 10, 12, 14),
  pel_hb = c(3, 8, 13))

gear_labels <- c(
  dem_dest = "demersal destructive",
  dem_nd_hb = "demersal nondestructive, high bycatch",
  dem_nd_lb = "demersal nondestructive, low bycatch",
  pel_lb = "pelagic low bycatch",
  pel_hb = "pelagic high bycatch")

pressure_cols <- c("pressure", "seafood", "production", "grid", "component", "habitat", "taxon",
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

# One png, two columns. range fixes the colour scale across panels.
save_raster_panels <- function(rasters, labels, path, title, zlim = NULL) {
  rasters <- rasters[!vapply(rasters, is.null, logical(1))]
  if (length(rasters) == 0) return(invisible(NULL))
  png(path, width = 1600, height = 420 * ceiling(length(rasters) / 2), res = 110)
  on.exit(dev.off(), add = TRUE)
  par(
    mfrow = c(ceiling(length(rasters) / 2), 2),
    mar = c(1.2, 1.2, 2.4, 4),
    oma = c(0, 0, 2.4, 0))
  for (i in seq_along(rasters)) {
    if (is.null(zlim)) {
      plot(rasters[[i]], main = labels[[i]])
    } else {
      plot(rasters[[i]], main = labels[[i]], range = zlim)
    }
  }
  mtext(title, outer = TRUE, cex = 1)
  message("Wrote ", path)
  invisible(path)}

# Sum the layers that share a seafood name across gear stacks.
# group_levels names the layers to expect. It defaults to the six seafood
# groups; section 4 passes "Forage fish".
sum_seafood_layers <- function(stacks, group_levels = seafood_levels) {
  layer_names <- unique(unlist(lapply(stacks, names)))
  out <- vector("list", length(layer_names))
  names(out) <- layer_names
  for (layer in layer_names) {
    total <- NULL
    for (stack in stacks) {
      if (!layer %in% names(stack)) next
      layer_r <- stack[[layer]]
      layer_r[is.na(layer_r)] <- 0
      total <- if (is.null(total)) layer_r else total + layer_r
    }
    out[[layer]] <- total
  }
  seafood_from_layer <- setNames(group_levels, make.names(group_levels))
  order_names <- intersect(make.names(group_levels), names(out))
  list(rasters = out[order_names], labels = unname(seafood_from_layer[order_names]))
}

##-------------------- 0.2. datasets ------------------------------------------
### ------------------ catch data ------------------
# Watson reported catch. The source file is a 2015-2017 total.
catch_r1 <- fread(file.path(proj, "data/generated-data/1-tidying-data/R1_catch_disag_fao.csv")) %>%
  as_tibble() %>%
  filter(reported_ind > 0) %>%
  mutate(loiczid = as.integer(loiczid),
    reported_ind = reported_ind / 3)

cell_dest <- fread(
  file.path(proj, "data/generated-data/1-tidying-data/catch_reallocated_0.5_Nov26_R1.csv"),
  select = c("cell", "new_lat", "new_lon", "dest_area_km2"))[, .(
  new_lat = round(new_lat[1], 1),
  new_lon = round(new_lon[1], 1),
  dest_area_km2 = dest_area_km2[1]), by = .(cell = as.integer(cell))] %>%
  as_tibble()

cells_watson <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv",
  show_col_types = FALSE) %>%
  clean_names() %>%
  transmute(
    cell = as.integer(cell),
    lat = lat_centre,
    lon = lon_centre,
    area_km2 = ocean_areasqkm)

# Same strict species-to-group assignment as 2_wild_biomass_extraction.R.
# One row per species. Prefer the strict ISSCAAP mapping when a species is
# listed more than once.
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
  tibble(mapping_cat = cat, isscaap_group_en = groups, strict = TRUE)
})

species_to_cat <- read_csv(file.path(
  proj, "data/generated-data/3-expanding-aquaculture/fished_sp_to_mariculture_cat_Nov26_R1.csv"),
  show_col_types = FALSE) %>%
  distinct(species_name, mapping_cat, isscaap_group_en) %>%
  left_join(strict_pairs, by = c("mapping_cat", "isscaap_group_en")) %>%
  mutate(strict = replace_na(strict, FALSE)) %>%
  group_by(species_name) %>%
  arrange(desc(strict)) %>%
  slice(1) %>%
  ungroup()

# Forage fish: ISSCAAP herrings/sardines/anchovies plus the Catch_Spp_Grps list.
# Same definition as 2_wild_biomass_extraction.R and section 4 below. Kept out
# of seafood-group habitat so it is not double-counted with aquafeed.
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

assigned <- catch_r1 %>%
  left_join(species_to_cat, by = "species_name") %>%
  mutate(
    forage = species_name %in% forage_species |
      sub(" .*", "", species_name) %in% forage_genera,
    # Strict seafood groups only. Forage is its own section (section 4).
    mapping_cat = if_else(
      forage | !replace_na(strict, FALSE), NA_character_, mapping_cat))

message(
  "Forage tonnes left out of seafood habitat: ",
  round(sum(assigned$reported_ind[assigned$forage], na.rm = TRUE)), " t per year.")

### --------------- habitat rasters ---------------
habitat_rasters <- dir(
  file.path(proj, "data/raw-data/marine_habitats"),
  full.names = TRUE, pattern = "\\.tif$") %>%
  setNames(tools::file_path_sans_ext(basename(.))) %>%
  lapply(rast)

# Habitat rasters are Mollweide metres, 10 km by 10 km, so each cell is 100 km2.
# The template uses that raster's own extent. An extent of ±180 with this CRS
# is a few hundred metres and collapses the grid to one cell.
crs_habitat <- crs(habitat_rasters$beach)
res_habitat <- res(habitat_rasters$beach)
habitat_extent <- ext(habitat_rasters$beach)
raster_template_habitat <- rast(
  xmin = habitat_extent[1], xmax = habitat_extent[2],
  ymin = habitat_extent[3], ymax = habitat_extent[4],
  resolution = res_habitat, crs = crs_habitat)

habitat_grid_area <- prod(res_habitat) / 1e6

# Catch is in degrees. Habitat rasters are in metres.
raster_template_fishing <- rast(
  xmin = -180, xmax = 180, ymin = -90, ymax = 90,
  resolution = 0.5, crs = "EPSG:4326")

### ---------------- npp --------------
npp <- rast(file.path(proj, "data/raw-data/NPP/annual_mean_npp_2015_gf.tif"))
npp_ll <- project(npp, "EPSG:4326")

npp_at <- function(points) {
  pts <- points %>% distinct(lat, lon)
  extracted <- terra::extract(npp_ll, vect(pts, geom = c("lon", "lat"), crs = "EPSG:4326"))
  npp_col <- setdiff(names(extracted), "ID")[1]
  bind_cols(pts, npp = extracted[[npp_col]])}

### ---------------- vulnerability of habitats to fishing gears --------------
vuln_raw <- read_csv(
  file.path(proj, "data/raw-data/vulnerability/habitat_vuln.csv"),
  show_col_types = FALSE) %>%
  filter(pressure %in% names(fishing_gears))

# Vulnerability is stored on a 0-4 scale. Dividing by 4 is the midpoint.
# The low bound subtracts 0.1, and a raw score below 0.4 would go negative,
# so those scores are set to zero. The high bound adds 0.1. "low" and "high"
# name the impact bound: the higher percentile is the larger threshold.
bound_quantile <- c(low = 0.999, mid = 0.995, high = 0.99)
habitat_vuln <- list(
  med = vuln_raw %>% mutate(across(where(is.numeric), ~ .x / 4)),
  low = vuln_raw %>% mutate(across(where(is.numeric), ~ ifelse(.x < 0.4, 0, .x / 4 - 0.1))),
  high = vuln_raw %>% mutate(across(where(is.numeric), ~ .x / 4 + 0.1)))

#--------------- 1. Functions to compute habitat disruption --------------------

# catch_cells is every reported tonne and is used only for the gear thresholds.
# group_cells is the assigned seafood catch. The returned stacks are uncapped
# intensity (catch per km2 per NPP) 

build_layers <- function(catch_cells, group_cells, npp_key) {
  stacks_ll <- list()
  thresholds <- tibble(
    pressure = character(), bound = character(),
    percentile = numeric(), threshold = numeric())
  for (gear_name in names(fishing_gears)) {
    codes <- fishing_gears[[gear_name]]

    # Thresholds from all catch of this gear, not from one seafood group.
    # A higher percentile is a higher threshold and a lower pressure.
    init <- catch_cells %>%
      filter(f_gear_code %in% codes) %>%
      group_by(lat, lon) %>%
      summarise(area_km2 = area_km2[1], catch_t = sum(catch_t), .groups = "drop") %>%
      left_join(npp_key, by = c("lat", "lon")) %>%
      mutate(catch_norm = if_else(area_km2 > 0 & npp > 0, catch_t / area_km2 / npp, NA_real_))
    thr <- setNames(
      as.numeric(quantile(init$catch_norm, unname(bound_quantile), na.rm = TRUE)),
      names(bound_quantile)
    )
    thresholds <- bind_rows(thresholds, tibble(
      pressure = gear_name,
      bound = names(thr),
      percentile = unname(bound_quantile) * 100,
      threshold = unname(thr)))

    # Intensity of fishing effort for each seafood group and gear type. Only that group's catch
    # is in the numerator. 
    grouped <- group_cells %>%
      filter(f_gear_code %in% codes, !is.na(mapping_cat)) %>%
      group_by(lat, lon, mapping_cat) %>%
      summarise(
        area_km2 = area_km2[1],
        catch_group = sum(catch_group),
        .groups = "drop") %>%
      left_join(npp_key, by = c("lat", "lon")) %>%
      mutate(intensity = if_else(area_km2 > 0 & npp > 0,
        catch_group / area_km2 / npp,
        NA_real_)) %>%
      filter(is.finite(intensity), intensity > 0)
    if (nrow(grouped) == 0) next

    one_layer <- function(seafood) {
      sub <- grouped %>% filter(mapping_cat == seafood)
      rasterize(
        vect(sub, geom = c("lon", "lat"), crs = "EPSG:4326"),
        raster_template_fishing,
        field = "intensity",
        fun = sum)
    }
    present <- unique(grouped$mapping_cat)
    stack <- rast(lapply(present, one_layer))
    names(stack) <- make.names(present)
    stacks_ll[[gear_name]] <- stack
  }
  list(stacks_ll = stacks_ll, thresholds = thresholds)
}

# Cap on the 0.5 degree grid, then project that capped field onto the
# habitat cells.

pressure_stacks <- function(intensity_stacks, thr_by_gear) {
  stacks_ll <- list()
  stacks <- list()
  for (gear_name in names(intensity_stacks)) {
    capped <- clamp(intensity_stacks[[gear_name]] / thr_by_gear[[gear_name]], upper = 1)
    stacks_ll[[gear_name]] <- capped
    stacks[[gear_name]] <- project(capped, raster_template_habitat, method = "bilinear")
  }
  list(stacks_ll = stacks_ll, stacks = stacks)
}

# Gear pressure on the degree grid, the seafood footprint before and after
# it is resampled onto the habitat grid.
plot_pressure_steps <- function(built, grid_name, group_levels = seafood_levels) {
  gear_sum <- lapply(built$stacks_ll, function(stack) sum(stack, na.rm = TRUE))
  save_raster_panels(
    gear_sum,
    unname(gear_labels[names(gear_sum)]),
    file.path(step_dir, paste0("01_pressure_by_gear_fishing_", grid_name, ".png")),
    paste0(grid_name, ": gear pressure on the 0.5 degree grid, summed across seafood groups"),
    zlim = NULL
  )

  sea_ll <- sum_seafood_layers(built$stacks_ll, group_levels)
  save_raster_panels(
    sea_ll$rasters,
    sea_ll$labels,
    file.path(step_dir, paste0("02_pressure_by_seafood_fishing_", grid_name, ".png")),
    paste0(grid_name, ": seafood footprint on the 0.5 degree grid, summed across gears (0 to 5)"),
    zlim = c(0, 5)
  )

  sea_hab <- sum_seafood_layers(built$stacks, group_levels)
  save_raster_panels(
    sea_hab$rasters,
    sea_hab$labels,
    file.path(step_dir, paste0("03_pressure_by_seafood_habitatgrid_", grid_name, ".png")),
    paste0(grid_name, ": same footprint projected onto the 100 km2 habitat grid"),
    zlim = c(0, 5)
  )
}

# Sum pressure x vulnerability across gears, cap that at 1, then multiply by
# the habitat fraction. The cap is per seafood group: one group can fill the
# habitat in a cell, and another group can fill that same habitat again.
score_layers <- function(stacks, vuln, grid_name = NULL, cap_habitats = NULL,
                         group_levels = seafood_levels) {
  seafood_from_layer <- setNames(group_levels, make.names(group_levels))
  layer_names <- unique(unlist(lapply(stacks, names)))
  habitats <- intersect(setdiff(names(vuln), "pressure"), names(habitat_rasters))
  rows <- vector("list", length(habitats))
  for (i in seq_along(habitats)) {
    habitat <- habitats[[i]]
    layer_rows <- vector("list", length(layer_names))
    before_cap <- list()
    after_cap <- list()
    for (j in seq_along(layer_names)) {
      layer <- layer_names[[j]]
      total <- NULL
      for (gear_name in names(stacks)) {
        stack <- stacks[[gear_name]]
        if (!layer %in% names(stack)) next
        vuln_row <- vuln[vuln$pressure == gear_name, ]
        if (nrow(vuln_row) != 1) next
        this_vuln <- vuln_row[[habitat]][[1]]
        if (is.na(this_vuln) || this_vuln == 0) next
        # Pressure x vulnerability only. The habitat fraction is applied
        # after the cap, so a partial habitat cannot be scored as a full cell.
        scored <- stack[[layer]] * this_vuln
        scored[is.na(scored)] <- 0
        total <- if (is.null(total)) scored else total + scored
      }
      if (is.null(total)) next
      if (!is.null(cap_habitats) && habitat %in% cap_habitats) before_cap[[layer]] <- total
      total <- clamp(total, upper = 1)
      if (!is.null(cap_habitats) && habitat %in% cap_habitats) after_cap[[layer]] <- total
      covered <- total * habitat_rasters[[habitat]]
      covered[is.na(covered)] <- 0
      layer_rows[[j]] <- tibble(
        habitat = habitat,
        seafood = unname(seafood_from_layer[[layer]]),
        impact_score = as.numeric(global(covered, "sum", na.rm = TRUE)[1, 1])
      )
    }
    if (length(before_cap) > 0) {
      ord <- intersect(make.names(group_levels), names(before_cap))
      labels <- unname(seafood_from_layer[ord])
      save_raster_panels(
        before_cap[ord], labels,
        file.path(step_dir, paste0("04_", habitat, "_before_cap_", grid_name, ".png")),
        paste0(grid_name, ": ", habitat, ", pressure x vulnerability summed across gears, before the cap"),
        zlim = c(0, 5)
      )
      save_raster_panels(
        after_cap[ord], labels,
        file.path(step_dir, paste0("05_", habitat, "_after_cap_", grid_name, ".png")),
        paste0(grid_name, ": ", habitat, ", same score after the cap at 1, before the habitat fraction"),
        zlim = c(0, 1)
      )
    }
    rows[[i]] <- bind_rows(layer_rows)
  }
  out <- bind_rows(rows)
  if (nrow(out) == 0) {
    return(tibble(seafood = character(), habitat = character(), impact = numeric()))
  }
  # Habitat fraction times 100 km2 = area of habitat in the cell.
  out %>%
    filter(!is.na(seafood)) %>%
    mutate(impact = impact_score * habitat_grid_area) %>%
    dplyr::select(seafood, habitat, impact)}

prepare_grid <- function(catch_cells, group_cells, grid_name, group_levels = seafood_levels) {
  # Unassigned tonnes are excluded from the footprint and from the denominator.
  # Leaving them in the footprint without a group, or out of the tonnes only,
  # would change the km2 per tonne.
  unmapped_t <- sum(group_cells$catch_group[is.na(group_cells$mapping_cat)], na.rm = TRUE)
  mapped_t <- sum(group_cells$catch_group[!is.na(group_cells$mapping_cat)], na.rm = TRUE)
  message(
    grid_name, ": ", round(unmapped_t),
    " t with no seafood category left out; ",
    round(mapped_t), " t assigned.")

  npp_key <- npp_at(bind_rows(
    catch_cells %>% dplyr::select(lat, lon),
    group_cells %>% dplyr::select(lat, lon)))
  built <- build_layers(catch_cells, group_cells, npp_key)
  built$thresholds$grid <- grid_name

  # One bound at a time, so only one copy of the habitat grid is held.
  # Footprint maps use the midpoint: unshifted vulnerability, 99.5th percentile.
  score_bound <- function(bound, vuln, cap_habitats = NULL) {
    thr <- built$thresholds %>%
      filter(.data$bound == .env$bound) %>%
      { setNames(.$threshold, .$pressure) }
    pressed <- pressure_stacks(built$stacks_ll, thr)
    if (bound == "mid") plot_pressure_steps(pressed, grid_name, group_levels)
    scored <- score_layers(
      pressed$stacks, vuln,
      grid_name = grid_name, cap_habitats = cap_habitats,
      group_levels = group_levels
    )
    rm(pressed)
    scored
  }
  med <- score_bound("mid", habitat_vuln$med, cap_habitats) %>% rename(mid = impact)
  low <- score_bound("low", habitat_vuln$low) %>% rename(low = impact)
  high <- score_bound("high", habitat_vuln$high) %>% rename(high = impact)
  thresholds <- built$thresholds
  rm(built)

# Same assigned tonnes that entered the pressure numerator.
  tonnes <- group_cells %>%
    filter(!is.na(mapping_cat)) %>%
    group_by(seafood = mapping_cat) %>%
    summarise(catch_t = sum(catch_group), .groups = "drop")

  per_habitat <- med %>%
    full_join(low, by = c("seafood", "habitat")) %>%
    full_join(high, by = c("seafood", "habitat")) %>%
    left_join(tonnes, by = "seafood") %>%
    filter(catch_t > 0) %>%
    mutate(across(c(mid, low, high), ~ replace_na(.x, 0) / catch_t))

  # Sum of habitat disruption by seafood group across habitats. 
  # Habitats overlap, so this is not a physical area.
  group <- per_habitat %>%
    group_by(seafood) %>%
    summarise(across(c(mid, low, high), sum), .groups = "drop") %>%
    mutate(habitat = "overall")

  rows <- bind_rows(per_habitat %>% dplyr::select(seafood, habitat, mid, low, high), group) %>%
    mutate(
      pressure = "habitat",
      production = "fishing",
      grid = grid_name,
      component = "total",
      taxon = NA_character_,
      unit = "km2 per tonne")
  list(rows = rows, thresholds = thresholds)
}

#----------------- 2. Run habitat disruption using the two grid cells ----------------------
## --------------- 2.1. Reallocated ---------------
# Full catch, used only to place the gear thresholds. Forage stays in here.
catch_reallocated <- catch_r1 %>%
  left_join(cell_dest, by = c("loiczid" = "cell")) %>%
  filter(!is.na(new_lat), !is.na(dest_area_km2)) %>%
  transmute(
    lat = new_lat, lon = new_lon, area_km2 = dest_area_km2,
    f_gear_code, catch_t = reported_ind)

# Strict seafood catch on the same cells. catch_group feeds both the pressure
# numerator and the per-tonne denominator.
group_reallocated <- assigned %>%
  left_join(cell_dest, by = c("loiczid" = "cell")) %>%
  filter(!is.na(new_lat), !is.na(dest_area_km2)) %>%
  transmute(
    lat = new_lat, lon = new_lon, area_km2 = dest_area_km2,
    f_gear_code, mapping_cat, catch_group = reported_ind)

catch_original <- catch_r1 %>%
  left_join(cells_watson, by = c("loiczid" = "cell")) %>%
  filter(!is.na(lat), !is.na(area_km2)) %>%
  transmute(lat, lon, area_km2, f_gear_code, catch_t = reported_ind)

habitat_reallocated <- prepare_grid(catch_reallocated, group_reallocated, "reallocated")
rm(catch_reallocated, group_reallocated)
gc()

## --------------- 2.1. original Watson grid cell ---------------
group_original <- assigned %>%
  left_join(cells_watson, by = c("loiczid" = "cell")) %>%
  filter(!is.na(lat), !is.na(area_km2)) %>%
  transmute(
    lat, lon, area_km2,
    f_gear_code, mapping_cat, catch_group = reported_ind)

habitat_original <- prepare_grid(catch_original, group_original, "original")
rm(catch_original, group_original)
gc()

## ----------------- 2.3. Write summary files ---------------
write_csv(
  bind_rows(habitat_reallocated$thresholds, habitat_original$thresholds),
  file.path(proj, "results/4-fishing-pressures/fishing_threshold_R1.csv"))

habitat_rows <- bind_rows(habitat_reallocated$rows, habitat_original$rows) %>%
  mutate(seafood = factor(seafood, levels = seafood_levels)) %>%
  arrange(grid, seafood, habitat)
write_pressure_rows(habitat_rows)

#---------------------- 3. Figures ------------------------------------
# Heatmap: habitat disruption by habitat and seafood group, one panel per catch grid.
# Range plot: one point per seafood group. The horizontal line runs from the
# low bound (vulnerability minus 0.1, 99.9th percentile) to the high bound
# (vulnerability plus 0.1, 99th percentile).
habitat_rows <- read_csv(pressure_path, show_col_types = FALSE) %>%
  filter(pressure == "habitat") %>%
  mutate(seafood = factor(seafood, levels = seafood_levels)) %>%
  arrange(grid, seafood, habitat)

habitat_levels <- rev(c(
  "mangroves", "salt-marsh", "coral-reef", "seagrass", "d-h-bottom", "beach",
  "inttidalmud", "seamounts", "rky-intidal", "hard-shelf", "hard-slope",
  "rocky-reef", "kelp", "d-s-benthic", "suspension-reef", "s-t-s-bottom",
  "soft-slope", "soft-shelf", "deep-waters", "surface-waters","overall"))


heatmap_rows <- habitat_rows %>%
  mutate(habitat = factor(habitat, levels = habitat_levels))

group_rows <- habitat_rows %>% filter(habitat == "overall")

habitat_heatmap <- ggplot(heatmap_rows %>% filter(grid=="reallocated"),
                          aes(x = seafood, y = habitat, fill = mid)) +
  geom_tile() +
  #facet_wrap(~ grid, strip.position = "top") +
  scale_x_discrete(position = "top") +
  scale_fill_viridis_c(name = "km2 per tonne", trans="sqrt") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 40, hjust = 0),
        strip.placement = "outside",          # strip above the axis labels
        strip.background = element_blank(),   # optional: removes the strip box
        strip.text = element_text(face = "bold", size = 11),
        legend.position = "bottom",
        legend.direction = "horizontal",
        plot.margin = margin(t = 5.5, r = 30, b = 5.5, l = 5.5, unit = "pt")) +
  labs(x = NULL, y = NULL)
habitat_heatmap

ggsave(
  file.path(fig_dir, "habitat_heatmap_per_tonne_R1.png"),
  habitat_heatmap, width = 8, height = 6, units = "in", dpi = 300)

habitat_range <- ggplot(
  group_rows,
  aes(x = mid, y = seafood, xmin = low, xmax = high, colour = grid)) +
  geom_pointrange(position = position_dodge(width = 0.4)) +
  theme_classic() +
  labs(x = "habitat disruption (km2 per tonne)", y = "", colour = "catch grid")
habitat_range

ggsave(
  file.path(fig_dir, "habitat_group_range_R1.png"),
  habitat_range, width = 6, height = 4, units = "in", dpi = 300)

## -------------- 3.3. Stacked barplots by habitat --------------
# Stacked bars for the reallocated grid: one bar per habitat, seafood groups
# stacked. The error bar is the sum of the low and high bounds for that habitat.

seafood_colours <- c(
  "Salmonids" = "#01665e", "Marine fishes" = "#c7eae5", "Tunas" = "#80cdc1",
  "Crustaceans" = "#dfc27d", "Bivalves" = "#bf812d", "Shrimps" = "#8c510a")

stacked_rows <- heatmap_rows %>%
  filter(grid == "reallocated") %>%
  mutate(
    seafood = factor(seafood, levels = seafood_levels),
    habitat = factor(habitat, levels = habitat_levels))

stacked_error <- stacked_rows %>%
  group_by(habitat) %>%
  summarise(error_low = sum(low), error_high = sum(high), .groups = "drop")

habitat_stacked <- ggplot(stacked_rows, aes(x = mid, y = habitat, fill = seafood)) +
  geom_bar(position = "stack", stat = "identity", color = "black", linewidth = 0.1, width = 0.8) +
  geom_errorbar(
    data = stacked_error,
    aes(xmin = error_low, xmax = error_high, y = habitat),
    inherit.aes = FALSE, width = 0.1, linewidth = 0.3) +
  scale_fill_manual(values = seafood_colours) +
  theme_classic() +
  theme(axis.line.x = element_blank())+
  scale_y_discrete(position="right")+
  scale_x_reverse()+
  labs(x = "habitat disruption (km2 per tonne)", y = "", fill = "")
habitat_stacked

ggsave(
  file.path(fig_dir, "habitat_stacked_reallocated_R1.png"),
  habitat_stacked, width = 5, height = 5, units = "in", dpi = 300)

#----------------- 4. Forage fish for aquafeed ---------------------------------
# Habitat disruption per tonne of forage fish, with the same method as the six
# seafood groups: same gear thresholds (from all catch), same caps, same
# bounds. Forage is the only catch in the footprint and in the tonnes.
#
# Kept apart from the seafood groups. It needs sections 0 and 1 only, so
# sections 2 and 3 can be skipped. It writes its own file and does not touch
# pressure_per_tonne_R1.csv. The step maps get the suffix "reallocated_forage".
# Read by mariculture_impact/5_aquafeed_v2.R.
forage_path <- file.path(proj, "results/4-fishing-pressures/forage_habitat_per_tonne_R1.csv")

## --------------- 4.1. Catch tables -------------------------------------------
# Forage taxon lists (forage_species / forage_genera) are built in section 0
# with the seafood assignment, so this section can reuse them.
# all reallocated catches, used only to place the gear thresholds.
threshold_catch <- catch_r1 %>%
  left_join(cell_dest, by = c("loiczid" = "cell")) %>%
  filter(!is.na(new_lat), !is.na(dest_area_km2)) %>%
  transmute(
    lat = new_lat, lon = new_lon, area_km2 = dest_area_km2,
    f_gear_code, catch_t = reported_ind)

# Forage catch on the same cells. catch_group feeds both the pressure
# numerator and the per-tonne denominator.
forage_cells <- catch_r1 %>%
  filter(species_name %in% forage_species |
    sub(" .*", "", species_name) %in% forage_genera) %>%
  left_join(cell_dest, by = c("loiczid" = "cell")) %>%
  filter(!is.na(new_lat), !is.na(dest_area_km2)) %>%
  transmute(
    lat = new_lat, lon = new_lon, area_km2 = dest_area_km2,
    f_gear_code, mapping_cat = "Forage fish", catch_group = reported_ind)

message("Forage catch: ", round(sum(forage_cells$catch_group)), " t per year.")

## --------------- 4.3. Run -----------------------------------------------------
habitat_forage <- prepare_grid(
  threshold_catch, forage_cells, "reallocated_forage",
  group_levels = "Forage fish")
rm(threshold_catch, forage_cells)
gc()

# The gear thresholds must be the same ones as used for the seafood groups.
threshold_check <- read_csv(
  file.path(proj, "results/4-fishing-pressures/fishing_threshold_R1.csv"),
  show_col_types = FALSE) %>%
  filter(grid == "reallocated") %>%
  inner_join(habitat_forage$thresholds, by = c("pressure", "bound"),
    suffix = c("_seafood", "_forage"))
stopifnot(
  nrow(threshold_check) == length(fishing_gears) * length(bound_quantile),
  isTRUE(all.equal(threshold_check$threshold_seafood, threshold_check$threshold_forage)))

## --------------- 4.4. Write ---------------------------------------------------
# km2 per tonne of forage fish. Rows with a habitat are that habitat; the
# "overall" row sums habitats (overlapping habitats are counted more than once).
forage_rows <- habitat_forage$rows %>%
  transmute(seafood, grid = "reallocated", habitat, unit, mid, low, high) %>%
  arrange(habitat)
write_csv(forage_rows, forage_path)
message("Wrote ", forage_path)
