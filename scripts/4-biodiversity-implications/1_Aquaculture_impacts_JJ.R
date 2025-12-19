library(data.table)
library(janitor)
library(tidyverse)
library(raster)
library(RColorBrewer)
library(furrr)
library(rnaturalearth)

#### 0. Downloads ####
## color schemes
cols <-  rev(colorRampPalette(brewer.pal(9, 'Spectral'))(255)) # rainbow color scheme
blues <- colorRampPalette(brewer.pal(5, 'Blues'))(255)

## shapefiles and projections
crs_proj <- '+proj=cea +lon_0=0 +lat_ts=45 +x_0=0 +y_0=0 +ellps=WGS84 +units=m +no_defs' 

world_shp <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf") %>%
  sf::st_transform(crs = gp_proj4) #reproject 

bbox_proj <- rnaturalearth::ne_download(scale = 50, type = "wgs84_bounding_box",
                                       category = "physical", returnclass = "sf") %>%
  sf::st_transform(crs = crs_proj) 

## ocean cell rasters
equal_area_raster <- raster("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/ocean_raster/ea_cell_id_rast.tif") #cell ids for gall peters
ocean_area_raster <- raster("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/ocean_raster/ocean_area_rast.tif") # has representative cell areas in equal area projection
watson_reprojected_id <- raster("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/ocean_raster/watson_cell_id_rast.tif") #useful for cell id's in reprojected data from WGS84 to equal area 

plot(ocean_area_raster)
unique(raster::values(ocean_area_raster))

## mapped aquaculture
current_aqua <- 
  readRDS("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/all_farms_1_8Dec25.rds") %>% 
  filter(data_source =="Clawson et al., 2022" )


#reproject aquaculture locations to Gall-Peters
current_aqua_gp <- sf::st_transform(current_aqua, crs = gp_proj4)










