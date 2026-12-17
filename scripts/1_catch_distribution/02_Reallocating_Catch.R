library(data.table)
library(sf)          # classes and functions for vector data
library(terra)      # classes and functions for raster data
library(tidyverse)
library(dplyr) 
library(viridis)
library(janitor)

# ----------- 0. Downloads ------------
##--------- 0.1 gfw data ------------
years <- 2022:2025

gfw <- bind_rows(lapply(years, function(yr) {
  read_csv(
    paste0("/home/shares/food-systems/GFW/gfw_v5/gfw_ais_hours_by_vessel_01deg_", yr, "_v5.csv"))
})) %>%
  janitor::clean_names() %>%
  group_by(lon, lat,flag,gear_type) %>%
  dplyr::summarize(fishing_hours = sum(apparent_fishing_hours, na.rm = T))

##--------- 0.2 watson data ------------
country_watson <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_country.csv") %>%
  janitor::clean_names()

cells_watson <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv") %>%
  janitor::clean_names()

watson_catch_df <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Catch2015_2019.csv") %>%
  janitor::clean_names() %>%
  left_join(cells_watson, by=c("cell"))
head(watson_catch_df)

##--------- 0.3 geographic information ------------
## dataset with EEZ, FAO, bathymetric data at a 0.1 resolution
## created from shapefiles and rasters from GEBCO and Natural Earth
# Source coordinates are 0.1° cell centres. Bin each centre to the northeast
# corner of the 0.5° cell that contains it (same key as Watson and GFW).
geo_info <- read_csv("/home/jacquemont/transversal-data/geography/geographic_info_compiled_0.1.csv") %>%
  mutate(lat = floor(lat * 2) / 2 + 0.5,
         lon = floor(lon * 2) / 2 + 0.5) %>%
  group_by(lat, lon) %>%
  # first non-missing value when a 0.5° cell covers more than one EEZ or FAO area
  summarise(eez = first(eez, na_rm = TRUE),
            fao = first(fao, na_rm = TRUE),
            dist_coast_km = mean(dist_coast_km, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(dist_cat = case_when(dist_coast_km > 370 ~ "highseas",
                              dist_coast_km > 50 ~ "outerseas",
                              dist_coast_km <= 50 ~ "territorial"))

ocean_area <- 360 * 10^6

## area of cells
raster_template_0.5 <- rast(xmin = -180, xmax = 180, ymin = -90, ymax = 90,
                            resolution = 0.5, crs = "EPSG:4326")

cell_area_0.5_km_rast <- cellSize(raster_template_0.5, unit = "km")

cell_area_0.5_km <- as.data.table(as.data.frame(cell_area_0.5_km_rast, xy = TRUE, na.rm = FALSE)) %>%
  transmute(lon = round(x + 0.25, 1), lat = round(y + 0.25, 1), area_km2 = area)

geo_info <- geo_info %>%
  left_join(cell_area_0.5_km, by=c("lon","lat"))

#---------- 1. Spatial extent ####
## ---------- gfw - 0.5 degree resolution --------------
cells_gfw_0.5 <- gfw %>%
  group_by(lat,lon) %>%
  dplyr::summarize(fishing_hours=sum(fishing_hours,na.rm=T)) %>%
  # rounding * 2 / 2 to get rounded values to the nearest 0.5 
    # to match the resolution of watson data
  mutate(lat = round(lat, 1),
         lon = round(lon, 1),
         lat = floor(lat * 2) / 2 + 0.5,
         lon = floor(lon * 2) / 2 + 0.5) %>%
  filter(fishing_hours!=0) %>%
  group_by(lat,lon) %>%
  dplyr::summarize(fishing_hours=sum(fishing_hours,na.rm=T),
            sqrt_fishing_hours=sqrt(sqrt(sum(fishing_hours)))) %>%
  left_join(geo_info, by=c("lat","lon"))

nrow(cells_gfw_0.5) # 92,897 cells


## ---------- watson - 0.5 degree resolution --------------
cells_w_0.5 <- watson_catch_df %>% 
  group_by(lon_centre, lat_centre,ocean_areasqkm) %>%
  dplyr::summarize(reported_ind=sum(reported_ind),
            sqrt_reported_ind=sqrt(sqrt(sum(reported_ind)))) %>%
  filter(reported_ind>0) %>%
  mutate(lat=lat_centre+0.25, 
         lon=lon_centre+0.25) %>%
  left_join(geo_info, by=c("lat","lon"))

nrow(cells_w_0.5) # 131,980 cells

# sum(cells_w_0.5$reported_ind) #229,601,808 - ref value to check reallocation data

ggplot(cells_w_0.5, aes(x = sqrt_reported_ind)) +
  geom_histogram(position = "identity", alpha = 0.8, bins = 100) +
  theme_minimal() +
  labs(x = "Value", y = "Count")+
  coord_flip()

#------------ 2. Reallocation to GFW, resolution 0.5 ----------
## Identifying cells that need to be reassigned

gfw_cells <- cells_gfw_0.5 %>%
  dplyr::select(lat, lon, fishing_hours)

cells_w_present_0.5 <- cells_w_0.5 %>%
  inner_join(gfw_cells, by = c("lat", "lon"))
nrow(cells_w_present_0.5) #90,570

cells_w_absent_0.5 <- cells_w_0.5 %>%
  filter(!is.na(lat), !is.na(lon)) %>%
  anti_join(gfw_cells, by = c("lat", "lon"))
nrow(cells_w_absent_0.5) #41,409

# Great-circle distance (km) between cell centres. The cell id is the
# northeast corner, so centres are that corner minus 0.25°. sin(dlon/2)
# takes the short arc, including across the antimeridian.
haversine_km <- function(lat1, lon1, lat2, lon2) {
  rad <- pi / 180
  dlat <- (lat2 - lat1) * rad
  dlon <- (lon2 - lon1) * rad
  a <- sin(dlat / 2)^2 + cos(lat1 * rad) * cos(lat2 * rad) * sin(dlon / 2)^2
  2 * 6371.0088 * asin(pmin(1, sqrt(a)))}

gfw_dt <- as.data.table(cells_gfw_0.5)
cells_w_absent_0.5$new_lat <- NA_real_
cells_w_absent_0.5$new_lon <- NA_real_
cells_w_absent_0.5$dist_km <- NA_real_

n_absent <- nrow(cells_w_absent_0.5)
for (k in seq_len(n_absent)) {
  dist_coastk <- cells_w_absent_0.5$dist_cat[k]
  latk <- cells_w_absent_0.5$lat[k]
  lonk <- cells_w_absent_0.5$lon[k]
  eezk <- cells_w_absent_0.5$eez[k]
  faok <- cells_w_absent_0.5$fao[k]

  cand <- gfw_dt
  if (!is.na(dist_coastk)) {
    sub <- cand[dist_cat == dist_coastk]
    if (nrow(sub) > 0) cand <- sub}
  
  if (!is.na(eezk)) {
    sub <- cand[eez == eezk]
    if (nrow(sub) > 0) cand <- sub}
  
  if (!is.na(faok)) {
    sub <- cand[fao == faok]
    if (nrow(sub) > 0) cand <- sub}
  
  if (nrow(cand) == 0) next

  d <- haversine_km(latk - 0.25, lonk - 0.25, cand$lat - 0.25, cand$lon - 0.25)
  i <- which.min(d)
  cells_w_absent_0.5$new_lat[k] <- cand$lat[i]
  cells_w_absent_0.5$new_lon[k] <- cand$lon[i]
  cells_w_absent_0.5$new_fao[k] <- cand$fao[i]
  cells_w_absent_0.5$new_eez[k] <- cand$eez[i]
  cells_w_absent_0.5$dist_km[k] <- d[i]

  if (k %% 5000 == 0) message(k, " / ", n_absent)
}

#write_csv(cells_w_absent_0.5, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/cells_w_absent_0.5_Nov_26_R1.csv")

## Cells that already overlap GFW stay in place (dist_km = 0).
## cells_w_0.5 is still grouped by lon_centre and lat_centre. distinct() and
## summarise() keep those groups, so distinct(new_lat, new_lon) counts one
## destination per origin cell. Ungroup before using the loop coordinates.
cells_reallocated <- bind_rows(
  cells_w_present_0.5 %>%
    ungroup() %>%
    mutate(new_lat = lat, new_lon = lon, dist_km = 0,
           new_fao = fao, new_eez = eez),
  cells_w_absent_0.5 %>%
    ungroup() %>%
    filter(!is.na(new_lat))) %>%
  ungroup() %>%
  transmute(
    lat_centre, lon_centre, lat, lon,
    fao, eez,
    area_km2 = ocean_areasqkm,
    reported_ind,
    dist_km,
    new_lat = round(new_lat, 1),
    new_lon = round(new_lon, 1),
    new_fao, new_eez
  ) %>%
  left_join(
    cells_watson %>%
      distinct(lat_centre, lon_centre, .keep_all = TRUE) %>%
      transmute(new_lat = round(lat_centre + 0.25, 1),
                new_lon = round(lon_centre + 0.25, 1),
                dest_area_km2 = ocean_areasqkm),
    by = c("new_lat", "new_lon")
  )

# Origin cells should be unique. Shared destinations are expected.
cells_reallocated %>% count(lat, lon) %>% filter(n > 1)
nrow(distinct(cells_reallocated, new_lat, new_lon))

## Catch file has no coordinates; attach Watson centres, then the destination.
catch_reallocated_0.5 <- watson_catch_df %>%
  filter(reported_ind > 0) %>%
  mutate(lat = lat_centre + 0.25, lon = lon_centre + 0.25) %>%
  left_join(cells_reallocated %>%
      select(lat, lon, dist_km, new_lat, new_lon, new_fao, new_eez, dest_area_km2),
    by = c("lat", "lon")) %>%
  filter(!is.na(new_lat))

#write_csv(catch_reallocated_0.5, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/catch_reallocated_0.5_Nov26_R1.csv")

reallocated_extent_0.5 <- cells_reallocated %>%
  group_by(new_lat, new_lon) %>%
  summarise(reported_ind = sum(reported_ind, na.rm = TRUE), .groups = "drop") %>%
  filter(reported_ind > 0) %>%
  mutate(sqrt_reported_ind = sqrt(sqrt(reported_ind)))

ggplot(reallocated_extent_0.5, aes(x = sqrt_reported_ind)) +
  geom_histogram(position = "identity", alpha = 0.8, bins = 100) +
  theme_minimal() +
  labs(x = "Value", y = "Count") +
  coord_flip()

#------------ 3. Stats and visualization ----------
#------------ 3.1. Visualization --------------
vir_colors <- rev(viridis(100))
my_colors <- c("white", vir_colors)

reallocated_w_vect_0.5 <- vect(reallocated_extent_0.5,
                               geom = c("new_lon", "new_lat"),
                               crs = "EPSG:4326")
reallocated_w_rast_0.5 <- rasterize(reallocated_w_vect_0.5, raster_template_0.5,
                                    field = "sqrt_reported_ind")
plot(reallocated_w_rast_0.5, col = my_colors)

ggplot(cells_reallocated %>% filter(dist_km > 0), aes(x = dist_km)) +
  geom_histogram(position = "identity", alpha = 0.8, bins = 100) +
  theme_minimal() +
  labs(x = "distance (km)", y = "number of cells") +
  coord_flip()

## -------- overall stats -----------
# Area of the destination footprint is counted once per destination cell.
# Quartiles use moved cells only (dist_km > 0); pct_catch_realloc includes
# cells that stayed in place.
moved_cells <- cells_reallocated %>%
  filter(dist_km > 0, reported_ind > 0)

area_old_km2 <- sum(cells_reallocated$area_km2, na.rm = TRUE)

area_new_km2 <- cells_reallocated %>%
  distinct(new_lat, new_lon, dest_area_km2) %>%
  summarise(area_new_km2 = sum(dest_area_km2, na.rm = TRUE)) %>%
  pull(area_new_km2)

general_stats <- tibble(
  area_old_km2 = area_old_km2,
  area_new_km2 = area_new_km2,
  pct_area_change = 100 * (area_new_km2 - area_old_km2) / area_old_km2,
  catch_t = sum(cells_reallocated$reported_ind, na.rm = TRUE),
  pct_catch_realloc = 100 * sum(moved_cells$reported_ind) /
    sum(cells_reallocated$reported_ind, na.rm = TRUE),
  dist_q1 = as.numeric(quantile(moved_cells$dist_km, 0.25, na.rm = TRUE)),
  dist_med = median(moved_cells$dist_km, na.rm = TRUE),
  dist_q3 = as.numeric(quantile(moved_cells$dist_km, 0.75, na.rm = TRUE)),
  dist_q1_wtd = as.numeric(Hmisc::wtd.quantile(moved_cells$dist_km, weights = moved_cells$reported_ind, probs = 0.25, na.rm = TRUE)),
  dist_med_wtd = as.numeric(Hmisc::wtd.quantile(moved_cells$dist_km, weights = moved_cells$reported_ind, probs = 0.5, na.rm = TRUE)),
  dist_q3_wtd = as.numeric(Hmisc::wtd.quantile(moved_cells$dist_km, weights = moved_cells$reported_ind, probs = 0.75, na.rm = TRUE))
)

## % catch being moved more than 500 km
sum(cells_reallocated %>% filter(dist_km > 500) %>% pull(reported_ind))/sum(cells_reallocated$reported_ind)*100

## -------- stats by origin FAO region -----------
area_by_fao <- cells_reallocated %>%
  group_by(fao) %>%
  summarise(area_old_km2 = sum(area_km2, na.rm = TRUE), .groups = "drop") %>%
  left_join(
    cells_reallocated %>%
      distinct(fao, new_lat, new_lon, dest_area_km2) %>%
      group_by(fao) %>%
      summarise(area_new_km2 = sum(dest_area_km2, na.rm = TRUE), .groups = "drop"),
    by = "fao"
  ) %>%
  mutate(pct_area_change = 100 * (area_new_km2 - area_old_km2) / area_old_km2)

catch_dist_by_fao <- cells_reallocated %>%
  group_by(fao) %>%
  summarise(
    catch_t = sum(reported_ind, na.rm = TRUE),
    pct_catch_realloc = 100 * sum(reported_ind[dist_km > 0], na.rm = TRUE) / catch_t,
    .groups = "drop"
  ) %>%
  left_join(
    cells_reallocated %>%
      filter(dist_km > 0, reported_ind > 0) %>%
      group_by(fao) %>%
      summarise(
        dist_q1 = as.numeric(quantile(dist_km, 0.25, na.rm = TRUE)),
        dist_med = median(dist_km),
        dist_q3 = as.numeric(quantile(dist_km, 0.75, na.rm = TRUE)),
        dist_q1_wtd = as.numeric(Hmisc::wtd.quantile(dist_km, weights = reported_ind, probs = 0.25, na.rm = TRUE)),
        dist_med_wtd = as.numeric(Hmisc::wtd.quantile(dist_km, weights = reported_ind, probs = 0.5, na.rm = TRUE)),
        dist_q3_wtd = as.numeric(Hmisc::wtd.quantile(dist_km, weights = reported_ind, probs = 0.75, na.rm = TRUE)),
        .groups = "drop"
      ),
    by = "fao"
  )

fao_stats <- area_by_fao %>%
  left_join(catch_dist_by_fao, by = "fao") %>%
  mutate(across(where(is.numeric), ~ round(.x, 1)))

#write_csv(fao_stats, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/stats_reallocation_Nov26_R1.csv")

