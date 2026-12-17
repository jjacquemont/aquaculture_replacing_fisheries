library(tidyverse)
library(viridis)
library(terra)
library(patchwork)
library(RColorBrewer)
library(scales)
library(ggplot2)
library(sf)

land <- st_read("/home/jacquemont/transversal-data/geography/NaturalEarth/ne_110m_land/ne_110m_land.shp")

# ------------- 0. Downloads ---------------
# ------------- 0.1. Fishery catch --------
# Run 03_Replaceability_analyses.R first. It writes the three inputs loaded here:
#   catch_disag_fao.csv    FAO-matched disaggregated catch (species names already use spaces)
#   species_farmed_1t.csv  species with farmed_5y_t and farmed_avg_t
#   genus_farmed_1t.csv    genera with farmed_5y_t, farmed_avg_t, n_years, and farming

data_dir <- "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data"

catch_disag_df <- read_csv(file.path(data_dir, "R1_catch_disag_fao.csv"))
species_farmed <- read_csv(file.path(data_dir, "R1_species_farmed_1t.csv"))
genus_farmed <- read_csv(file.path(data_dir, "R1_genus_farmed_1t.csv"))

cell_realloc <- read_csv(file.path(data_dir, "catch_reallocated_0.5_Nov26_R1.csv")) %>%
  distinct(lon_centre, lat_centre, new_lat, new_lon, cell)

w_gear_df <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_gear.csv") %>%
  janitor::clean_names() %>%
  distinct(f_gear_code, fleet_gear_name)

r_template_0.5 <- rast(xmin = -180, xmax = 180, ymin = -90, ymax = 90,
                       resolution = 0.5, crs = "EPSG:4326")

#------------ 1. Before spatial reallocation  -------
## total catch per pixel
tot_map <- catch_disag_df %>%
  group_by(loiczid) %>%
  summarize(reported_ind_tot=sum(reported_ind)/3)

## species-level replaceable catch in each pixel
replaceable_map_sp <- catch_disag_df %>%
  group_by(loiczid,species_name,x3a_code) %>%
  summarize(reported_ind=sum(reported_ind)/3) %>%
  inner_join(species_farmed, by=c("x3a_code"="species_alpha_3_code")) %>%
  group_by(loiczid) %>%
  summarize(replaceable_sp=sum(reported_ind))

## genus-level replacement
replaceable_map_genus <- catch_disag_df %>%
  group_by(loiczid,species_name,x3a_code) %>%
  summarize(reported_ind=sum(reported_ind/3)) %>% 
  mutate(genus=sub(" .*", "", species_name))%>%
  group_by(loiczid,genus) %>%
  summarize(reported_ind=sum(reported_ind))%>%
  inner_join(genus_farmed %>% distinct(genus), by="genus") %>%
  group_by(loiczid) %>%
  summarize(replaceable_genus=sum(reported_ind))

prop_replaceable_map <- tot_map %>%
  left_join(replaceable_map_sp,by="loiczid") %>%
  left_join(replaceable_map_genus,by="loiczid") %>%
  # when NA in reported_ind after left_join, means no replaceable catch
  mutate(replaceable_sp=case_when(is.na(replaceable_sp)~0,
                                TRUE~replaceable_sp),
         replaceable_genus=case_when(is.na(replaceable_genus)~0,
                                  TRUE~replaceable_genus)) %>%
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100) %>%
  left_join(read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv") %>%
              janitor::clean_names(),by=c("loiczid"="cell")) 

## rasterize
vir_colors <- rev(viridis(100))
my_colors <- c("white", vir_colors)

prop_sub_no_realloc_vect <- vect(prop_replaceable_map, geom=c("lon_centre","lat_centre"),crs="EPSG:4326")

## species level
prop_sub_sp_no_realloc_rast <-  rasterize(prop_sub_no_realloc_vect, r_template_0.5, field= "prop_rep_sp")
plot(prop_sub_sp_no_realloc_rast, col=my_colors)

## genus level
prop_sub_genus_no_realloc_rast <-  rasterize(prop_sub_no_realloc_vect, r_template_0.5, field= "prop_rep_genus")
plot(prop_sub_genus_no_realloc_rast, col=my_colors)

#---------- 2. After spatial reallocation --------------
## file attributing previous locations to GFW locations
## reallocating to GFW locations
replaceable_map_realloc <- prop_replaceable_map %>%
  left_join(cell_realloc,by=c("loiczid"="cell"))%>%
  group_by(new_lat,new_lon) %>% ## new coordinates from GFW locations
  summarize(replaceable_sp=sum(replaceable_sp),
            replaceable_genus=sum(replaceable_genus))

tot_map_realloc <- tot_map %>%
  left_join(cell_realloc,by=c("loiczid"="cell"))%>%
  group_by(new_lat,new_lon) %>% ## new coordinates from GFW locations
  summarize(reported_ind_tot=sum(reported_ind_tot))

prop_replaceable_map_realloc <- prop_replaceable_map  %>%
  left_join(cell_realloc,by=c("loiczid"="cell")) %>%
  group_by(new_lat,new_lon) %>% ## new coordinates from GFW locations
  
  # calculate total catch in replaceable catch in each cell
  summarize(reported_ind_tot=sum(reported_ind_tot),
            replaceable_sp=sum(replaceable_sp),
            replaceable_genus=sum(replaceable_genus)) %>%
  
  # calculate proportion of replaceable catch
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100) 

# ---- data visualization -------
sum(prop_replaceable_map_realloc$reported_ind_tot)
#sum(prop_replaceable_map_realloc$replaceable_sp)/sum(prop_replaceable_map_realloc$reported_ind_tot)*100
#sum(prop_replaceable_map_realloc$replaceable_genus)/sum(prop_replaceable_map_realloc$reported_ind_tot)*100


## density distribution of catch that is farmable
ggplot(prop_replaceable_map_realloc, aes(x = prop_rep_sp)) +
  geom_histogram(position = "identity", alpha = 0.9, bins = 100) +
  theme_classic() +
  labs(x = "Value", y = "Count")+
  coord_flip()

ggplot(prop_replaceable_map_realloc, aes(x = prop_rep_genus)) +
  geom_histogram(position = "identity", alpha = 0.9, bins = 100) +
  theme_classic() +
  labs(x = "Value", y = "Count")+
  coord_flip()

## map representation
vir_colors <- rev(viridis(100))
my_colors <- c("white", vir_colors)

cells_w_vect_0.5_realloc <- vect(prop_replaceable_map_realloc, geom=c("new_lon","new_lat"),crs="EPSG:4326")

# species prop
cells_w_rast_0.5_realloc_sp <-  rasterize(cells_w_vect_0.5_realloc, r_template_0.5, field= "prop_rep_sp")
plot(cells_w_rast_0.5_realloc_sp, col=my_colors)

# species volume (tonnes)
cells_w_rast_0.5_realloc_sp_tonnes <-  rasterize(cells_w_vect_0.5_realloc, r_template_0.5, field= "replaceable_sp")
plot(sqrt(sqrt(cells_w_rast_0.5_realloc_sp_tonnes)), col=my_colors)

# genus prop
cells_w_rast_0.5_realloc_genus <-  rasterize(cells_w_vect_0.5_realloc, r_template_0.5, field= "prop_rep_genus")
plot(cells_w_rast_0.5_realloc_genus, col=my_colors)

#-------------- 3. Replaceable proportion by different characteristics (after reallocation) -----------
## ------------ 3.1. Add geographic info ------------
## Most common value. Used for depth class and the high-seas yes/no flag,
## which are categories; the first 0.1° value would be an arbitrary corner.
mode_value <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(x[NA])
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

# Northeast corner of the 0.5° cell, the same key as new_lat / new_lon.
geo_0.5 <- read_csv("/home/jacquemont/transversal-data/geography/geographic_info_compiled_0.1.csv") %>%
  mutate(lat = floor(lat * 2) / 2 + 0.5,
         lon = floor(lon * 2) / 2 + 0.5) %>%
  group_by(lat, lon) %>%
  summarise(
    # same rule as the reallocation, so the EEZ and FAO area match that step
    eez = first(eez, na_rm = TRUE),
    sovereign1 = first(sovereign1, na_rm = TRUE),
    fao = first(fao, na_rm = TRUE),
    bathymetry_classified3R = mode_value(bathymetry_classified3R),
    highseas = mode_value(highseas),
    .groups = "drop")

replaceable_map_info <- prop_replaceable_map_realloc %>%
  left_join(geo_0.5, by = c("new_lat" = "lat", "new_lon" = "lon"))

dir.create("/home/jacquemont/aquaculture_replacing_fisheries/results/1-Replaceability",
           recursive = TRUE, showWarnings = FALSE)
write_csv(replaceable_map_info,
          "/home/jacquemont/aquaculture_replacing_fisheries/results/1-Replaceability/R1_replaceable_map_info.csv")

## ------------ 3.2. Results by EEZ ---------------
replaceable_map_EEZ <- replaceable_map_info %>%
  group_by(sovereign1) %>%
  summarize(reported_ind_tot=sum(reported_ind_tot),
            replaceable_sp=sum(replaceable_sp),
            replaceable_genus=sum(replaceable_genus)) %>%
  filter(!is.na(sovereign1)) %>% #filters out cells falling outside EEZs
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100) %>%
  arrange(desc(reported_ind_tot)) %>%
  mutate(sovereign1=factor(sovereign1,levels=rev(sovereign1)))

ggplot(replaceable_map_EEZ[0:20,])+
  geom_bar(stat="identity",aes(x=sovereign1,y=reported_ind_tot),fill="tan",width=0.7)+
  geom_bar(stat="identity",aes(x=sovereign1,y=replaceable_genus),fill="steelblue",width=0.7)+
  geom_bar(stat="identity",aes(x=sovereign1,y=replaceable_sp),fill="lightblue2",width=0.7)+
  coord_flip()+
  theme_classic()+
  geom_text(aes(label=round(prop_rep_genus,0), x=sovereign1, y=replaceable_genus),
            hjust = -0.5, vjust=0.5, #position above bar
            color="black", size=3)+
  labs(x="", y="catch (tons / year)")

#### ------- for high seas specifically ---------
replaceable_highseas <- replaceable_map_info %>%
  group_by(highseas) %>%
  summarize(reported_ind_tot=sum(reported_ind_tot),
            replaceable_sp=sum(replaceable_sp),
            replaceable_genus=sum(replaceable_genus)) %>%
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100)


## ----------- 3.3. Results by bathymetry ------------
### ---------- 3.3.1. Bathymetry, all gear types ----------
replaceable_map_bathy <- replaceable_map_info %>%
  group_by(bathymetry_classified3R) %>%
  summarize(reported_ind_tot=sum(reported_ind_tot),
            replaceable_sp=sum(replaceable_sp),
            replaceable_genus=sum(replaceable_genus)) %>%
  filter(!is.na(bathymetry_classified3R)) %>% #filters out cells falling outside defined bathymetric zones
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100) %>%
  arrange(desc(reported_ind_tot)) %>%
  mutate(bathymetry_classified3R=factor(bathymetry_classified3R,
         levels=rev(c("-30","-60","-150","-300","-1000","-3500","-6000","-11000"))))

ggplot(replaceable_map_bathy)+
  geom_bar(stat="identity",aes(x=bathymetry_classified3R,y=reported_ind_tot),fill="tan",width=0.7)+
  geom_bar(stat="identity",aes(x=bathymetry_classified3R,y=replaceable_genus),fill="steelblue",width=0.7)+
  geom_bar(stat="identity",aes(x=bathymetry_classified3R,y=replaceable_sp),fill="lightblue2",width=0.7)+
  coord_flip()+
  theme_classic()+
  geom_text(aes(label=round(prop_rep_genus,0), x=bathymetry_classified3R, y=replaceable_genus),
            hjust = -0.5, vjust=0.5, #position above bar
            color="black", size=3)+
  labs(x="", y="catch (tons / year)")

replaceable_bathy_compo <- catch_disag_df %>%
  group_by(loiczid, species_name, x3a_code) %>%
  summarize(reported_ind=sum(reported_ind)/3, .groups="drop") %>%
  inner_join(species_farmed %>% distinct(species_alpha_3_code),
             by=c("x3a_code"="species_alpha_3_code")) %>%
  left_join(cell_realloc,by=c("loiczid"="cell")) %>%
  left_join(replaceable_map_info,by=c("new_lat","new_lon")) %>%
  filter(!is.na(bathymetry_classified3R)) %>%
  group_by(bathymetry_classified3R,species_name) %>%
  summarize(reported_ind=sum(reported_ind)) %>% 
  group_by(bathymetry_classified3R) %>%
  slice_max(order_by = reported_ind, n = 5, with_ties = TRUE) %>%
  arrange(desc(reported_ind), .by_group = TRUE) %>%
  ungroup() %>%
  mutate(initials=str_split(species_name, " ") %>% 
           map_chr(~ paste0(substr(.x, 1, 1), collapse = "")),
        bathymetry_classified3R=factor(bathymetry_classified3R,
          levels=rev(c("-30","-60","-150","-300","-1000","-3500","-6000","-11000"))))

ggplot(replaceable_bathy_compo,aes(x=bathymetry_classified3R,y=reported_ind,label=initials)) +
  geom_bar(stat="identity",position="stack",fill="lightblue2",color="black",size=0.1,width=0.7) +
  geom_text(aes(label=ifelse(reported_ind > 10000, initials, "")),
            position = position_stack(vjust = 0.5),
            #hjust = 1, vjust=0.5, #position above bar
            color="black", size=2)+
  coord_flip()+
  theme_classic()+
  #scale_fill_viridis_d()+
  scale_x_discrete(position="top")+
  scale_y_reverse()

### ---------- 3.3.2. Bathymetry, for benthic gear types -------------

## total catch per pixel
benthic_tot <- catch_disag_df %>%
  filter(f_gear_code %in% 4:6) %>% ## keep only benthic gears
  group_by(loiczid) %>%
  summarize(reported_ind_tot=sum(reported_ind)/3)

## replaceable species catch
benthic_replaceable_sp <- catch_disag_df %>%
  filter(f_gear_code %in% 4:6) %>% ## keep only benthic gears
  group_by(loiczid,species_name,x3a_code) %>%
  summarize(reported_ind=sum(reported_ind)/3) %>%
  inner_join(species_farmed, by=c("x3a_code"="species_alpha_3_code")) %>%
  group_by(loiczid) %>%
  summarize(replaceable_sp=sum(reported_ind))

## replaceable genus catch
benthic_replaceable_genus <- catch_disag_df %>%
  filter(f_gear_code %in% 4:6) %>% ## keep only benthic gears
  group_by(loiczid,species_name) %>%
  summarize(reported_ind=sum(reported_ind)/3) %>%
  mutate(genus=sub(" .*", "", species_name)) %>%
  group_by(loiczid,genus) %>%
  summarize(reported_ind=sum(reported_ind)) %>%
  inner_join(genus_farmed %>% distinct(genus), by="genus") %>%
  group_by(loiczid) %>%
  summarize(replaceable_genus=sum(reported_ind)) 

## data prep for figure
benthic_replaceable <- benthic_tot %>%
  left_join(benthic_replaceable_genus, by="loiczid") %>%
  left_join(benthic_replaceable_sp, by="loiczid") %>%
  left_join(cell_realloc, by=c("loiczid"="cell")) %>%
  left_join(replaceable_map_info %>% dplyr::select(new_lat,new_lon,bathymetry_classified3R),
            by=c("new_lat","new_lon")) %>%
  # group all depths below -1000 together as it reprents very low amount
  mutate(bathymetry_classified3R=case_when(bathymetry_classified3R==-11000~ -3500,
                                           bathymetry_classified3R==-6000~ -3500,
                                             TRUE ~bathymetry_classified3R)) %>%
  group_by(bathymetry_classified3R) %>%
  summarize(reported_ind_tot=sum(reported_ind_tot,na.rm=T),
            replaceable_sp=sum(replaceable_sp,na.rm=T),
            replaceable_genus=sum(replaceable_genus,na.rm=T)) %>%
  filter(!is.na(bathymetry_classified3R)) %>% #filters out cells falling outside defined bathymetric zones
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100) %>%
  mutate(bathymetry_classified3R=factor(bathymetry_classified3R,
                                        levels=rev(c("-30","-60","-150","-300","-1000","-3500"))))

## figure
farmable_depth <- ggplot(benthic_replaceable)+
  geom_bar(stat="identity",aes(x=bathymetry_classified3R,y=reported_ind_tot/1000000),fill="steelblue",width=0.5)+
  geom_bar(stat="identity",aes(x=bathymetry_classified3R,y=replaceable_genus/1000000),fill="#F4BFD4",width=0.5)+
  geom_bar(stat="identity",aes(x=bathymetry_classified3R,y=replaceable_sp/1000000),fill="#bf812d",width=0.5)+
  coord_flip()+
  theme_classic()+
  geom_text(aes(label=paste(round(prop_rep_sp,0),", ",round(prop_rep_genus,0),"%", sep=""),
                x=bathymetry_classified3R, y=max(reported_ind_tot/1000000)),
            hjust = 1.5, vjust=0.5, #position above bar
            color="black", size=3)+
  labs(x="", y=expression("Million tonnes year"^{ - 1}))+
  scale_x_discrete(
    labels = c("-30" = "0-30", "-60" = "30-60","-150" = "60-150",
               "-300" = "150-300","-1000"="300-1000","-3500"=">1000"))
farmable_depth

## catch composition
replaceable_benthic_compo <- catch_disag_df %>%
  filter(f_gear_code %in% 4:6) %>% ## keep only benthic gears
  group_by(loiczid,species_name,x3a_code) %>%
  summarize(reported_ind=sum(reported_ind)/3) %>% 
  inner_join(species_farmed, by=c("x3a_code"="species_alpha_3_code"))%>%
  left_join(cell_realloc,by=c("loiczid"="cell")) %>%
  left_join(replaceable_map_info,by=c("new_lat","new_lon")) %>%
  filter(!is.na(bathymetry_classified3R)) %>%
  group_by(bathymetry_classified3R,species_name) %>%
  summarize(reported_ind=sum(reported_ind)) %>% 
  group_by(bathymetry_classified3R) %>%
  slice_max(order_by = reported_ind, n = 5, with_ties = TRUE) %>%
  arrange(desc(reported_ind), .by_group = TRUE) %>%
  ungroup() %>%
  mutate(initials=str_split(species_name, " ") %>% 
           map_chr(~ paste0(substr(.x, 1, 1), collapse = "")),
         bathymetry_classified3R=factor(bathymetry_classified3R,
                                        levels=rev(c("-30","-60","-150","-300","-1000","-3500","-6000","-11000"))))

ggplot(replaceable_benthic_compo,aes(x=bathymetry_classified3R,y=reported_ind/1000000,label=initials)) +
  geom_bar(stat="identity",position="stack",fill="lightblue2",color="black",size=0.1,width=0.7) +
  geom_text(aes(label=ifelse(reported_ind > 9000, initials, "")),
            position = position_stack(vjust = 0.5),
            #hjust = 1, vjust=0.5, #position above bar
            color="black", size=3)+
  coord_flip()+
  theme_classic()+
  labs(y="catch (million tons / year)", x="")
  #scale_fill_viridis_d()

## -------------- 3.4. Results by FAO region ----------------
fao_regions <- data.frame(
  code = as.character(c(18,21,27,31,34,37,41,47,48,51,57,58,61,67,71,77,81,87,88)),
  fao_region = c( "Arctic Sea","Northwest Atlantic","Northeast Atlantic", "Western Central Atlantic",
    "Eastern Central Atlantic", "Mediterranean and Black Sea","Southwest Atlantic",
    "Southeast Atlantic", "Antarctic Atlantic", "Western Indian Ocean",
    "Eastern Indian Ocean", "Antarctic Indian Ocean", "Northwest Pacific",
    "Northeast Pacific","Western Central Pacific", "Eastern Central Pacific",
    "Southwest Pacific","Southeast Pacific","Antarctic Pacific" ))

replaceable_map_FAO <- replaceable_map_info %>%
  filter(!is.na(fao)) %>% #filters out cells falling outside of FAO regions
  mutate(F_CODE_major=sub("\\..*", "", as.character(fao))) %>%
  group_by(F_CODE_major) %>%
  summarize(reported_ind_tot=sum(reported_ind_tot),
            replaceable_sp=sum(replaceable_sp),
            replaceable_genus=sum(replaceable_genus)) %>%
  left_join(fao_regions, by=c("F_CODE_major"="code")) %>%
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100) %>%
  arrange(desc(reported_ind_tot)) %>%
  mutate(fao_region=factor(fao_region,levels=rev(fao_region)))


## plot
farmable_fao <- ggplot(replaceable_map_FAO[0:15,])+
  geom_bar(stat="identity",aes(x=fao_region,y=reported_ind_tot/1000000),fill="steelblue",width=0.7)+
  geom_bar(stat="identity",aes(x=fao_region,y=replaceable_genus/1000000),fill="#F4BFD4",width=0.7)+
  geom_bar(stat="identity",aes(x=fao_region,y=replaceable_sp/1000000),fill="#bf812d",width=0.7)+
  coord_flip()+
  theme_classic()+
  geom_text(aes(label=paste(round(prop_rep_sp,0),", ",round(prop_rep_genus,0),"%", sep=""),
                x=fao_region, y=max(reported_ind_tot/1000000)),
            hjust = 1.5, vjust=0.5, #position above bar
            color="black", size=3)+
  labs(x="", y=expression("Million tonnes year"^{ - 1}))
farmable_fao

## ----------- 3.5. Results by gear type --------------
## total catch per gear
tot_gear <- catch_disag_df %>%
  group_by(f_gear_code) %>%
  summarize(reported_ind_tot=sum(reported_ind)/3)

## species-level replacement
replaceable_gear_sp <- catch_disag_df %>%
  group_by(f_gear_code,species_name,x3a_code) %>%
  summarize(reported_ind=sum(reported_ind)/3) %>% 
  inner_join(species_farmed, by=c("x3a_code"="species_alpha_3_code")) %>%
  group_by(f_gear_code) %>%
  summarize(replaceable_sp=sum(reported_ind))

## genus-level replacement
replaceable_gear_genus <- catch_disag_df %>%
  group_by(f_gear_code,species_name) %>%
  summarize(reported_ind=sum(reported_ind)/3) %>% 
  mutate(genus=sub(" .*", "", species_name)) %>%
  group_by(f_gear_code,genus) %>%
  summarize(reported_ind=sum(reported_ind))%>%
  inner_join(genus_farmed %>% distinct(genus), by="genus") %>%
  group_by(f_gear_code) %>%
  summarize(replaceable_genus=sum(reported_ind))

prop_replaceable_gear <- tot_gear %>%
  left_join(replaceable_gear_sp,by="f_gear_code") %>%
  left_join(replaceable_gear_genus,by="f_gear_code") %>%
  # when NA in reported_ind after left_join, means no replaceable catch
  mutate(replaceable_sp=case_when(is.na(replaceable_sp)~0,
                                  TRUE~replaceable_sp),
         replaceable_genus=case_when(is.na(replaceable_genus)~0,
                                     TRUE~replaceable_genus)) %>%
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100) %>%
  left_join(w_gear_df,by="f_gear_code")%>%
  arrange(desc(reported_ind_tot)) %>%
  mutate(fleet_gear_name=factor(fleet_gear_name,levels=rev(fleet_gear_name)))

farmable_gear <- ggplot(prop_replaceable_gear)+
  geom_bar(stat="identity",aes(x=fleet_gear_name,y=reported_ind_tot/1000000),fill="steelblue",width=0.7)+
  geom_bar(stat="identity",aes(x=fleet_gear_name,y=replaceable_genus/1000000),fill="#F4BFD4",width=0.7)+
  geom_bar(stat="identity",aes(x=fleet_gear_name,y=replaceable_sp/1000000),fill="#bf812d",width=0.7)+
  coord_flip()+
  theme_classic()+
  geom_text(aes(label=paste(round(prop_rep_sp,0),", ",round(prop_rep_genus,0),"%", sep=""),
                x=fleet_gear_name, y=max(reported_ind_tot/1000000)),
            hjust = 1.5, vjust=0.5, #position above bar
            color="black", size=3)+
  labs(x="", y=expression("Million tonnes year"^{ - 1}))
farmable_gear

## catch composition that is farmable by gear type
replaceable_gear_compo <- catch_disag_df %>%
  group_by(f_gear_code,species_name,x3a_code) %>%
  summarize(reported_ind=sum(reported_ind)/3) %>% 
  filter(reported_ind>0.1) %>%
  mutate(initials=str_split(species_name, " ") %>% 
           map_chr(~ paste0(substr(.x, 1, 1), collapse = ""))) %>%
  inner_join(species_farmed, by=c("x3a_code"="species_alpha_3_code"))%>%
  left_join(w_gear_df,by="f_gear_code")%>%
  group_by(f_gear_code) %>%
  slice_max(order_by = reported_ind, n = 5, with_ties = TRUE) %>%
  arrange(desc(reported_ind), .by_group = TRUE) %>%
  ungroup() %>%
  mutate(fleet_gear_name=factor(fleet_gear_name,levels=rev(prop_replaceable_gear$fleet_gear_name))) 

#ggplot(replaceable_gear_compo,aes(x=fleet_gear_name,y=reported_ind,fill=species_name,label=initials),width=0.7) +
ggplot(replaceable_gear_compo,aes(x=fleet_gear_name,y=reported_ind/1000000,label=initials)) +
  geom_bar(stat="identity",position="stack",fill="lightblue2",color="black",size=0.1,width=0.7) +
  geom_text(aes(label=ifelse(reported_ind > 30000, initials, "")),
            position = position_stack(vjust = 0.5),
            #hjust = 1, vjust=0.5, #position above bar
            color="black", size=2)+
  coord_flip()+
  labs(y="catch (million tons / year)", x="")+
  theme_classic()


# ------------- Fig 2B:  three panels together -----------
farmable_fao+farmable_gear+farmable_depth

#### 4. Map combining levels of catch and levels of replaceability ####
#### 4.1. 2D Color gradient ####
library(RColorBrewer)
library(scales)

# left gradient: total catch, red palette 
display.brewer.pal(n = 4, name = 'Reds')
redGradient4 <- brewer.pal(4,"Reds")
redGradient3 <- brewer.pal(3,"Reds")

# right gradient: % replaceable, blue palette
colfunc  <- colorRampPalette(c("#6ac5fe","#440154"))
rightGradient4 <- colfunc(4)
rightGradient3 <- colfunc(3)
show_col(rightGradient3)

# Creating a 4-color gradients from left to right 
twoDpalette <- c()
for (k in c(3:1)){
  colfunc <- colorRampPalette(c(redGradient3[k],rightGradient3[k]))
  palette <- colfunc(3)
  twoDpalette <- append(twoDpalette,palette)
}
show_col(twoDpalette)
show_col(twoDpalette,label=FALSE)

#### 4.2. Pixel allocation ####
quartiles_tot_catch <- quantile(prop_replaceable_map_realloc$reported_ind_tot)
color_index <- matrix(1:9,nrow=3)

map_2d <- prop_replaceable_map_realloc %>%
  filter(reported_ind_tot!=0) %>%
  mutate(quartile_catch=case_when(reported_ind_tot<quartiles_tot_catch[2]~3,
                                  reported_ind_tot>=quartiles_tot_catch[4]~1,
                                  TRUE ~ 2),
         quartile_rep_sp=case_when(prop_rep_sp<25 ~ 1,
                                   #prop_rep_sp>=25 & prop_rep_sp<50 ~ 2,
                                   #prop_rep_sp>=50 & prop_rep_sp<75~ 3,
                                   prop_rep_sp>=75 ~3,
                                   TRUE ~ 2),
         quartile_rep_genus=case_when(prop_rep_genus<25 ~ 1,
                                   #prop_rep_genus>=25 & prop_rep_genus<50~ 2,
                                   #prop_rep_genus>=50 & prop_rep_genus<75~ 3,
                                   prop_rep_genus>=75 ~ 3,
                                   TRUE ~ 2)) %>%
  mutate(color_sp=color_index[cbind(quartile_rep_sp,quartile_catch)],
         color_genus=color_index[cbind(quartile_rep_genus,quartile_catch)])


### -------------- map % farmable catch -------------
ggplot()+
  geom_tile(map_2d,
            mapping=aes(y=new_lat,x=new_lon, fill=prop_rep_sp),
            width=0.5)+
  scale_fill_viridis(option="magma",end=0.15,begin=1)+
  theme_classic()+
  labs(fill="share of farmable catches (%) \n(species-for-species)",x="",y="")+
  geom_sf(data=land, fill="lightgrey")

#### -------------- Fig 2A top: Robinson projection, map tonnes farmable catch -------------
# 1. Build clamped 0.5° polygons so no cell crosses ±180° or ±90°
rob_map_2d <- map_2d %>%
  filter(replaceable_sp >= 1, !is.na(new_lon), !is.na(new_lat)) %>%
  mutate(
    lon = ifelse(new_lon > 180, new_lon - 360, new_lon),
    xmin = pmax(-179.999, lon - 0.25),
    xmax = pmin( 179.999, lon + 0.25),
    ymin = pmax( -89.999, new_lat - 0.25),
    ymax = pmin(  89.999, new_lat + 0.25)
  ) %>%
  filter(xmin < xmax, ymin < ymax) %>%
  mutate(
    geometry = pmap(
      list(xmin, xmax, ymin, ymax),
      ~ st_polygon(list(matrix(
        c(..1, ..3,
          ..2, ..3,
          ..2, ..4,
          ..1, ..4,
          ..1, ..3),
        ncol = 2, byrow = TRUE
      )))
    )
  ) %>%
  st_as_sf(crs = 4326) %>%
  st_transform("+proj=robin")

# 2. Ensure land is in the same CRS and plot
land_robin <- st_transform(land, "+proj=robin")

farmable_share_rob <- ggplot() +
  geom_sf(data = rob_map_2d, aes(fill = prop_rep_sp), color = NA) +
  geom_sf(data = land_robin, fill = "lightgrey", color = "grey40", linewidth = 0.2) +
  scale_fill_viridis(option = "magma",end=0.15, begin=1) +
  theme_void() +
  labs(fill = "share of farmable catches (%) \n(species-for-species)", x = "", y = "")
farmable_share_rob 



### -------------- map tonnes of farmable catch -------------
ggplot()+
  geom_tile(map_2d %>% filter(replaceable_sp>=1),
            mapping=aes(y=new_lat,x=new_lon, fill=replaceable_sp),
            width=0.5)+
  scale_fill_viridis(option="mako",begin=1, end=0,trans="log",
                     labels = scales::label_number(accuracy = 1))+
  theme_classic()+
  labs(fill="tonnes of farmable catches \n(species-for-species)",x="",y="")+
  geom_sf(data=land, fill="lightgrey")

#### -------------- Fig 2A botton: Robinson projection, map tonnes farmable catch -------------

farmable_tonnes_rob <- ggplot() +
  geom_sf(data = rob_map_2d, aes(fill = replaceable_sp), color = NA) +
  geom_sf(data = land_robin, fill = "lightgrey", color = "grey40", linewidth = 0.2) +
  scale_fill_viridis(option = "mako", begin = 1, end = 0,
                     trans = "log",labels = scales::label_number(accuracy = 1)) +
  theme_void() +
  labs(fill = "tonnes of farmable catches \n(species-for-species)", x = "", y = "")
farmable_tonnes_rob 

fig2A <- farmable_share_rob / farmable_tonnes_rob 
ggsave(plot=fig2A,"/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/R1/fig2A_Nov26_R1.png",
       height=8,width=10, dpi=300)


#----------- 5. Replaceable catch composition of different regions --------
##----------- 5.1. by fao regions --------
## Top 10 replaceable species in each FAO region, and in the high seas.
## "species": the caught species is farmed. "genus": only the genus is farmed.

top_replaceable_species <- catch_disag_df %>%
  group_by(loiczid, species_name, x3a_code) %>%
  summarise(catch_t = sum(reported_ind) / 3, .groups = "drop") %>%
  mutate(genus = sub(" .*", "", species_name),
         substitution = case_when(
           x3a_code %in% species_farmed$species_alpha_3_code ~ "species",
           genus %in% genus_farmed$genus ~ "genus",
           TRUE ~ "not farmable")) %>%
  #filter(!is.na(substitution)) %>%
  left_join(species_farmed %>% distinct(species_alpha_3_code, common),
            by = c("x3a_code" = "species_alpha_3_code")) %>%
  left_join(cell_realloc, by = c("loiczid" = "cell")) %>%
  left_join(geo_0.5 %>% dplyr::select(lat, lon, fao, highseas),
            by = c("new_lat" = "lat", "new_lon" = "lon"))

top10_fao <- top_replaceable_species %>%
  filter(!is.na(fao)) %>%
  mutate(fao_code = sub("\\..*", "", as.character(fao))) %>%
  group_by(fao_code, species_name, substitution) %>%
  summarise(catch_t = sum(catch_t,na.rm=T),
            common = first(common),
            .groups = "drop") %>%
  group_by(fao_code) %>%
  mutate(region_t = sum(catch_t),
         share = catch_t / region_t * 100) %>%
  slice_max(order_by = catch_t, n = 10, with_ties = FALSE) %>%
  arrange(desc(catch_t), .by_group = TRUE) %>%
  mutate(rank = row_number()) %>%
  ungroup() %>%
  left_join(fao_regions, by = c("fao_code" = "code")) %>%
  arrange(desc(region_t), rank) %>%
  dplyr::select(fao_region, fao_code, rank, species_name, common,
                substitution, catch_t, share)

top10_highseas <- top_replaceable_species %>%
  filter(highseas == "yes") %>%
  group_by(species_name, substitution) %>%
  summarise(catch_t = sum(catch_t),
            common = first(common),
            .groups = "drop") %>%
  mutate(share = catch_t / sum(catch_t) * 100) %>%
  slice_max(order_by = catch_t, n = 10, with_ties = FALSE) %>%
  arrange(desc(catch_t)) %>%
  mutate(rank = row_number()) %>%
  dplyr::select(rank, species_name, common, substitution, catch_t, share)
top10_fao
top10_highseas
write_csv(top10_fao,
          "/home/jacquemont/aquaculture_replacing_fisheries/results/1-Replaceability/top10_farmable_species_fao.csv")
write_csv(top10_highseas,
          "/home/jacquemont/aquaculture_replacing_fisheries/results/1-Replaceability/top10_farmable_species_highseas.csv")

##----------- 5.2. by gear type --------
top10_gear <- catch_disag_df %>%
  group_by(f_gear_code, species_name, x3a_code) %>%
  summarise(catch_t = sum(reported_ind) / 3, .groups = "drop") %>%
  mutate(genus = sub(" .*", "", species_name),
         substitution = case_when(
           x3a_code %in% species_farmed$species_alpha_3_code ~ "species",
           genus %in% genus_farmed$genus ~ "genus",
           TRUE ~ "not farmable")) %>%
  left_join(species_farmed %>% distinct(species_alpha_3_code, common),
            by = c("x3a_code" = "species_alpha_3_code")) %>%
  left_join(w_gear_df, by = "f_gear_code") %>%
  group_by(f_gear_code, fleet_gear_name, species_name, substitution) %>%
  summarise(catch_t = sum(catch_t, na.rm = TRUE),
            common = first(common),
            .groups = "drop") %>%
  group_by(f_gear_code, fleet_gear_name) %>%
  mutate(gear_t = sum(catch_t),
         share = catch_t / gear_t * 100) %>%
  slice_max(order_by = catch_t, n = 10, with_ties = FALSE) %>%
  arrange(desc(catch_t), .by_group = TRUE) %>%
  mutate(rank = row_number()) %>%
  ungroup() %>%
  arrange(desc(gear_t), rank) %>%
  dplyr::select(fleet_gear_name, f_gear_code, rank, species_name, common,
                substitution, catch_t, share)
top10_gear
write_csv(top10_gear,
          "/home/jacquemont/aquaculture_replacing_fisheries/results/1-Replaceability/top10_species_gear.csv")


#----------- 6.Proportion replaceable when only accounting for well-established farming options ------
catch_cells_2900t <- catch_disag_df %>%
  group_by(loiczid, f_gear_code, species_name, x3a_code) %>%
  summarise(catch_t = sum(reported_ind) / 3, .groups = "drop") %>%
  mutate(genus = sub(" .*", "", species_name)) %>%
  left_join(species_farmed %>%
              distinct(species_alpha_3_code, farmed_avg_t, n_years),
            by = c("x3a_code" = "species_alpha_3_code")) %>%
  left_join(genus_farmed %>%
              group_by(genus) %>%
              summarise(farming = if_else(any(farming == "Strongly established"),
                                          "Strongly established",
                                          "Not strongly established"),
                        .groups = "drop"),
            by = "genus") %>%
  mutate(
    # %in% stays FALSE when farming is missing. farming == "..." would be NA,
    # and catch_t[NA] makes every proportion NA.
    sp_all    = !is.na(farmed_avg_t),
    sp_est    = !is.na(farmed_avg_t) & farmed_avg_t > 2900 & !is.na(n_years) & n_years > 4,
    genus_all = !is.na(farming),
    genus_est = farming %in% "Strongly established") %>%
  left_join(cell_realloc, by = c("loiczid" = "cell")) %>%
  left_join(geo_0.5 %>% dplyr::select(lat, lon, fao, highseas),
            by = c("new_lat" = "lat", "new_lon" = "lon")) %>%
  left_join(w_gear_df, by = "f_gear_code")

farmable_prop_2900t <- function(df, group_vars) {
  df %>%
    group_by(across(all_of(group_vars))) %>%
    summarise(
      catch_tot_t = sum(catch_t, na.rm = TRUE),
      prop_species_all = 100 * sum(catch_t * sp_all, na.rm = TRUE) / sum(catch_t, na.rm = TRUE),
      prop_genus_all = 100 * sum(catch_t * genus_all, na.rm = TRUE) / sum(catch_t, na.rm = TRUE),
      prop_species_established = 100 * sum(catch_t * sp_est, na.rm = TRUE) / sum(catch_t, na.rm = TRUE),
      prop_genus_established = 100 * sum(catch_t * genus_est, na.rm = TRUE) / sum(catch_t, na.rm = TRUE),
      species_all_t=sum(catch_t * sp_all, na.rm = TRUE),
      species_est_t=sum(catch_t * sp_est, na.rm = TRUE),
      genus_all_t=sum(catch_t * genus_all, na.rm = TRUE),
      genus_est_t=sum(catch_t * genus_est, na.rm = TRUE),
      .groups = "drop") %>%
    arrange(desc(catch_tot_t)) }

prop_fao <- catch_cells_2900t %>%
  filter(!is.na(fao)) %>%
  mutate(fao_code = sub("\\..*", "", as.character(fao))) %>%
  left_join(fao_regions, by = c("fao_code" = "code")) %>%
  farmable_prop_2900t(c("fao_region", "fao_code"))

prop_highseas <- catch_cells_2900t %>%
  filter(highseas == "yes") %>%
  farmable_prop_2900t(character())

prop_gear <- catch_cells_2900t %>%
  farmable_prop_2900t(c("fleet_gear_name", "f_gear_code"))

results_dir <- "/home/jacquemont/aquaculture_replacing_fisheries/results/1-Replaceability"
write_csv(prop_fao, file.path(results_dir, "prop_farmable_fao.csv"))
write_csv(prop_highseas, file.path(results_dir, "prop_farmable_highseas.csv"))
write_csv(prop_gear, file.path(results_dir, "prop_farmable_gear.csv"))

