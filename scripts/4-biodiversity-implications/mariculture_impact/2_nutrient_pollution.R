library(data.table)
library(janitor)
library(tidyverse)
library(raster)
library(RColorBrewer)
library(furrr)
library(rnaturalearth)

# ----------------------------------- CURRENT APPROACH --------------------
#### 0. Data download ####
# ------- additional farming
additional_farming <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/farm_categories_30March26.csv") %>%
  group_by(mapping_cat) %>%
  summarize(catch_drop=sum(catch_drop)) 
  
# sum(additional_farming$catch_drop) # 9,550,026 OK

#### 1. Nutrient discharge values ####
#### 1.1. Nutrient discharge per ton produced ####
' Values from Table 7C category "Salmon,  trout, smelts, in Bouwman et al., 2013:
Hindcasts and Future Projections of Global Inland and Coastal Nitrogen and Phosphorus Loads Due to Finfish Aquaculture'
salmon_N <- c(52,47,42,30,58,72,48,52,54,65,56,40,47,71,48,57,41,48,95,102,124)
salmon_P <- c(9,9,12,11,10,7.5,15.2,17,5,6,20,22,26)

tuna_N <- c(260,502)

other_fishes_N <- c(80,87,67,66,72,72,102,35,61,65,321,52,103,34,67,165,195,177,265)
other_fishes_P <- c(11,17,11,16)

# ----------- salmonids ---------------
salmon_N_table <- tibble(N_discharge=salmon_N) %>%
  summarize(mean=mean(N_discharge),
            q25 = quantile(N_discharge, 0.25, na.rm = TRUE),
            q75 = quantile(N_discharge, 0.75, na.rm = TRUE),
            median=quantile(N_discharge, 0.5, na.rm = TRUE),
            n=n()) %>%
  mutate(seafood="Salmonids",nutrient="N")

salmon_P_table <- tibble(P_discharge=salmon_P) %>%
  summarize(mean=mean(P_discharge),
            q25 = quantile(P_discharge, 0.25, na.rm = TRUE),
            q75 = quantile(P_discharge, 0.75, na.rm = TRUE),
            median=quantile(P_discharge, 0.5, na.rm = TRUE),
            n=n()) %>%
  mutate(seafood="Salmonids",nutrient="P")

# ----------- other fishes ---------------
fish_N_table <- tibble(N_discharge=other_fishes_N) %>%
  summarize(mean=mean(N_discharge),
            q25 = quantile(N_discharge, 0.25, na.rm = TRUE),
            q75 = quantile(N_discharge, 0.75, na.rm = TRUE),
            median=quantile(N_discharge, 0.5, na.rm = TRUE),
            n=n()) %>%
  mutate(seafood="Marine fishes",nutrient="N")

fish_P_table <- tibble(P_discharge=other_fishes_P) %>%
  summarize(mean=mean(P_discharge),
            q25 = quantile(P_discharge, 0.25, na.rm = TRUE),
            q75 = quantile(P_discharge, 0.75, na.rm = TRUE),
            median=quantile(P_discharge, 0.5, na.rm = TRUE),
            n=n()) %>%
  mutate(seafood="Marine fishes",nutrient="P")

# ----------- tunas ----------------
tuna_N_table <- tibble(mean=381,q25 = 260,q75 = 502,median=381,
            n=2, seafood="Tunas",nutrient="N")
tuna_P_table <- tibble(mean=25,q25 =25, q75 = 25, median=25,
                       n=1, seafood="Tunas",nutrient="P")

# ------------ shrimps --------------
' Values from Zhang et al., 2015'

shrimp_N_table <- tibble(mean=35.7,q25 = 17.9,q75 = 53.5,median=35.7,
                       n=7, seafood="Shrimps",nutrient="N")
shrimp_P_table <- tibble(mean=5.9,q25 = 2.3, q75 = 9.5, median=5.9,
                       n=6, seafood="Shrimps",nutrient="P")

# ----------- non-shrimp crustaceans ----------------
crustaceans_N_table <- tibble(mean=58,q25 = 58,q75 = 58,median=58,
                       n=1, seafood="Crustaceans",nutrient="N")
crustaceans_P_table <- tibble(mean=9.5,q25 = 9.5, q75 = 9.5, median=9.5,
                       n=1, seafood="Crustaceans",nutrient="P")

# ----------- bivalves ----------------
bivalves_N_table <- tibble(mean=8,q25 = 8,q75 = 8,median=8,
                       n=1, seafood="Bivalves",nutrient="N")
bivalves_P_table <- tibble(mean=1,q25 = 1, q75 = 1, median=1,
                       n=1, seafood="Bivalves",nutrient="P")

levels_mariculture <- c("Tunas","Marine fishes","Salmonids",
                        "Bivalves", "Crustaceans","Shrimps")

N_discharge <- rbind(bivalves_N_table,crustaceans_N_table,shrimp_N_table,tuna_N_table,
                     fish_N_table, salmon_N_table) %>%
  mutate(seafood=factor(seafood, levels=levels_mariculture))

P_discharge <- rbind(bivalves_P_table,crustaceans_P_table,shrimp_P_table,tuna_P_table,
                     fish_P_table, salmon_P_table) %>%
  mutate(seafood=factor(seafood, levels=levels_mariculture))

tot_discharge <- rbind(N_discharge,P_discharge) %>%
  group_by(seafood) %>%
  summarize(mean=sum(mean), q25=sum(q25), q75=sum(q75), median= sum(median)) %>%
  mutate(error_high=sum(q75),error_low=sum(q25))

#### 1.2. Total nutrient discharged ####

tot_N <- additional_farming %>%
  left_join(N_discharge, by=c("mapping_cat"="seafood")) %>%
  mutate(N_median_Mt=median*catch_drop/10^9, # from kg to million tons
         N_q25_Mt=q25*catch_drop/10^9,
         N_q75_Mt=q75*catch_drop/10^9,
         
         # calculate low and high total estimates of N discharge
         N_estimate_low=sum(N_q25_Mt,na.rm=T),
         N_estimate_high=sum(N_q75_Mt,na.rm=T)) %>%
  mutate(mapping_cat=factor(mapping_cat, levels=levels_mariculture))

tot_P <- additional_farming %>%
  left_join(P_discharge, by=c("mapping_cat"="seafood")) %>%
  mutate(P_median_Mt=median*catch_drop/10^9, # from kg to million tons
         P_q25_Mt=q25*catch_drop/10^9,
         P_q75_Mt=q75*catch_drop/10^9,
         
         # calculate low and high total estimates of P discharge
         P_estimate_low=sum(P_q25_Mt,na.rm=T),
         P_estimate_high=sum(P_q75_Mt,na.rm=T))%>%
  mutate(mapping_cat=factor(mapping_cat, levels=levels_mariculture))

tot_nutrients <- tot_N %>%
  left_join(tot_P, by ="mapping_cat") %>%
  mutate(median_Mt=P_median_Mt+N_median_Mt, 
         estimate_low=P_estimate_low+N_estimate_low,
         estimate_high=P_estimate_high+N_estimate_high)

#### 3. Figures ####

# ---------- 3.1. Nutrients produced per tonnes -------------
## by seafood group, N 
N_per_ton <- ggplot(N_discharge , aes(x = seafood, y = median, fill =seafood)) +
  geom_bar(stat="identity",color="black",linewidth=0.1, width=0.7) +
  coord_flip() +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(ymax = q75, ymin=q25),width=0.1)+
  theme_classic() +
  labs(y = "kg N / ton farmed", x = "",fill = "") +
  geom_text(aes(label=n),hjust=-0.3, vjust=1.5,size=3)

## by seafood group, P
P_per_ton <- ggplot(P_discharge , aes(x = seafood, y = median, fill = seafood)) +
  geom_bar(stat="identity",color="black",linewidth=0.1, width=0.7) +
  coord_flip() +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(ymax =q75, ymin=q25),width=0.1)+
  theme_classic() +
  labs(y = "kg P / ton farmed", x = "",fill = "") +
  geom_text(aes(label=n),hjust=-0.3, vjust=1.5,size=3)

#--------------- stacked barplot, P + N ---------------------

mariculture_per_tonne_nutrients_stacked <- ggplot(tot_discharge, aes(y = 1, x = median,fill=seafood)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,orientation="y") +
  scale_fill_manual(values = c("By-catch"="grey","Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  geom_errorbar(aes(xmax =error_high, xmin=error_low),width=0.1)+
  #coord_trans(x = "sqrt", xlim = c(0,40))+ # in order to match scale from aquafeed
  #coord_flip() +
  
  theme(axis.line.x = element_blank(),
        theme(text = element_text(family = "Arial"))) +
  labs(x = "kg N+P / tonne farmed", y = "",fill = "")

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_per_tonne_nutrients_stacked.png", 
       plot = mariculture_per_tonne_nutrients_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)

# ---------- 3.2. Total nutrients discharged for additional farming -------------
## by seafood group, N 
N_total <- ggplot(tot_N , aes(x = mapping_cat, y = N_median_Mt, fill = mapping_cat)) +
  geom_bar(stat="identity",color="black",linewidth=0.1, width=0.7) +
  coord_flip() +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(ymax = N_q75_Mt, ymin=N_q25_Mt),width=0.1)+
  theme_classic() +
  labs(y = "N discharged (million tons)", x = "",fill = "") 

## stacked barplot, N
mariculture_N_stacked <- ggplot(tot_N , aes(x = 1, y = N_median_Mt, fill = mapping_cat)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  coord_flip() +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(ymax = N_estimate_high, ymin=N_estimate_low),width=0.1)+
  theme_classic() +
  labs(y = "N discharged (million tons)", x = "",fill = "")

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_N_stacked.png", 
       plot = mariculture_N_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)

sum(tot_N$N_median_Mt) # total additional P + N


## by seafood group, P
P_total <-ggplot(tot_P , aes(x = mapping_cat, y = P_median_Mt, fill = mapping_cat)) +
  geom_bar(stat="identity",color="black",linewidth=0.1, width=0.7) +
  coord_flip() +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(ymax = P_q75_Mt, ymin=P_q25_Mt),width=0.1)+
  theme_classic() +
  labs(y = "P discharged (million tons)", x = "",fill = "") 

## stacked barplot, P
mariculture_P_stacked <- ggplot(tot_P , aes(x = 1, y = P_median_Mt, fill = mapping_cat)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  coord_flip() +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(ymax = P_estimate_high, ymin=P_estimate_low),width=0.1)+
  theme_classic() +
  labs(y = "P discharged (million tons)", x = "",fill = "")

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_P_stacked.png", 
       plot = mariculture_P_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)

sum(tot_P$P_median_Mt)

# ------------ stacked barplot, P + N  ------------

mariculture_nutrient_stacked <- ggplot(tot_nutrients , aes(x = 1, y = median_Mt, fill = mapping_cat)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  coord_flip() +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(ymax = estimate_high, ymin=estimate_low),width=0.1)+
  theme_classic() +
  labs(y = "nutrients discharged (P+N, million tons)", x = "",fill = "")

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_nutrient_stacked.png", 
       plot = mariculture_nutrient_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)

sum(tot_nutrients$median_Mt) # total additional P + N

## STEPS
# 2.1.1. Compute N and P excess in each cell for each mariculture category
# 2.1.2. Sum values of N and P across raster layers
# & normalize by 99.9th percentile
# 2.1.3. Multiply by habitat layer presence and sensitivity 
'5 Feb 2026 update: only N is used to compute nutrient pollution'

# Plots 


# ----------------------------------- PREVIOUS APPROACH --------------------
#### 2.1. Exposure levels ####
#### 2.1.1. Rasters of farm nbs per mariculture category ####

## SALMONS
salmon_raster_final <- farm_locations %>%
  filter(species_group=="Salmonidae fish") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

salmon_raster_increase <- farm_locations %>%
  filter(species_group=="Salmonidae fish") %>%
  filter(data_source=="this_study") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

salmon_raster_before <- farm_locations %>%
  filter(species_group=="Salmonidae fish") %>%
  filter(data_source=="Clawson et al., 2022") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

salmon_raster <- c(salmon_raster_before,salmon_raster_increase,salmon_raster_final)
names(salmon_raster) <- c("before","increase","final")

salmon_prod_raster <- salmon_raster * tonnage_per_farms$avg_tonnes_per_farm[tonnage_per_farms$species_group=="Salmonidae fish"]
salmon_P_raster <- salmon_prod_raster * nutrient_per_farms$P_prod[nutrient_per_farms$species_group=="Salmonidae fish"]
salmon_N_raster <- salmon_prod_raster * nutrient_per_farms$N_prod[nutrient_per_farms$species_group=="Salmonidae fish"]

## TUNAS
tuna_raster_before <- farm_locations %>%
  filter(species_group=="Bluefin tuna") %>%
  filter(data_source=="Clawson et al., 2022") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

tuna_raster_increase <- farm_locations %>%
  filter(species_group=="Bluefin tuna") %>%
  filter(data_source=="this_study") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

tuna_raster_final <- farm_locations %>%
  filter(species_group=="Bluefin tuna") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

tuna_raster <- c(tuna_raster_before,tuna_raster_increase,tuna_raster_final)
names(tuna_raster) <- c("before","increase","final")

tuna_prod_raster <- tuna_raster * tonnage_per_farms$avg_tonnes_per_farm[tonnage_per_farms$species_group=="Bluefin tuna"]
tuna_P_raster <- tuna_prod_raster * nutrient_per_farms$P_prod[nutrient_per_farms$species_group=="Bluefin tuna"]
tuna_N_raster <- tuna_prod_raster * nutrient_per_farms$N_prod[nutrient_per_farms$species_group=="Bluefin tuna"]

## SHRIMP
shrimp_raster_before <- farm_locations %>%
  filter(species_group=="Shrimps and prawns") %>%
  filter(data_source=="Clawson et al., 2022") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

shrimp_raster_increase <- farm_locations %>%
  filter(species_group=="Shrimps and prawns") %>%
  filter(data_source=="this_study") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

shrimp_raster_final <- farm_locations %>%
  filter(species_group=="Shrimps and prawns") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

shrimp_raster <- c(shrimp_raster_before,shrimp_raster_increase,shrimp_raster_final)
names(shrimp_raster) <- c("before","increase","final")

shrimp_prod_raster <- shrimp_raster * tonnage_per_farms$avg_tonnes_per_farm[tonnage_per_farms$species_group=="Shrimps and prawns"]
shrimp_P_raster <- shrimp_prod_raster * nutrient_per_farms$P_prod[nutrient_per_farms$species_group=="Shrimps and prawns"]
shrimp_N_raster <- shrimp_prod_raster * nutrient_per_farms$N_prod[nutrient_per_farms$species_group=="Shrimps and prawns"]

## CRUSTACEANS
crustacean_raster_before <- farm_locations %>%
  filter(species_group=="Non-shrimp crustaceans") %>%
  filter(data_source=="Clawson et al., 2022") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

crustacean_raster_increase <- farm_locations %>%
  filter(species_group=="Non-shrimp crustaceans") %>%
  filter(data_source=="this_study") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

crustacean_raster_final <- farm_locations %>%
  filter(species_group=="Non-shrimp crustaceans") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0

crustacean_raster <- c(crustacean_raster_before,crustacean_raster_increase,crustacean_raster_final)
names(crustacean_raster) <- c("before","increase","final")

crustacean_prod_raster <- crustacean_raster * tonnage_per_farms$avg_tonnes_per_farm[tonnage_per_farms$species_group=="Non-shrimp crustaceans"]
crustacean_P_raster <- crustacean_prod_raster * nutrient_per_farms$P_prod[nutrient_per_farms$species_group=="Non-shrimp crustaceans"]
crustacean_N_raster <- crustacean_prod_raster * nutrient_per_farms$N_prod[nutrient_per_farms$species_group=="Non-shrimp crustaceans"]

## BIVALVE
bivalve_raster <- farm_locations %>%
  filter(species_group=="Unfed or algae fed bivalve molluscs") %>%
  #add a field for nb of farms (1 for each row) so it can be summed
  mutate(farm_nb=1) %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field="farm_nb", fun="sum",
            background=0) #cells with no points get a 0


## FISH
fish_farms <- farm_locations %>%
  filter(species_group=="General marine fish") %>%
  mutate(region=case_when(continent %in% c("Oceania","Africa","Americas") ~ "global",
                          TRUE ~ continent)) %>%
  left_join(nutrient_per_farms, by=c("species_group","region")) %>%
  mutate(P_excess=P_prod*tonnes_per_farm,
         N_excess=N_prod*tonnes_per_farm)


fish_raster_before <- fish_farms %>%
  filter(data_source=="Clawson et al., 2022") %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field=c("P_excess","N_excess"), fun="sum",
            background=0) #cells with no points get a 0

fish_raster_increase <- fish_farms %>%
  filter(data_source=="this_study") %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field=c("P_excess","N_excess"), fun="sum",
            background=0) #cells with no points get a 0

fish_raster_final <- fish_farms %>%
  vect() %>%
  project(crs_habitat) %>%
  rasterize(raster_template_habitat, field=c("P_excess","N_excess"), fun="sum",
            background=0) #cells with no points get a 0


fish_P_raster <- c(fish_raster_before[["P_excess_sum"]] ,fish_raster_increase[["P_excess_sum"]] ,fish_raster_final[["P_excess_sum"]])
names(fish_P_raster) <- c("before","increase","final")

fish_N_raster <- c(fish_raster_before[["N_excess_sum"]] ,fish_raster_increase[["N_excess_sum"]] ,fish_raster_final[["N_excess_sum"]])
names(fish_N_raster) <- c("before","increase","final")

#### 2.1.2. Total N and P exposure values ####
## PHOSPHORUS
total_P_raster <- fish_P_raster + crustacean_P_raster + shrimp_P_raster + tuna_P_raster + salmon_P_raster
# 99.9th quantile value
exp_P_threshold <- quantile(total_P_raster[["before"]][total_P_raster[["before"]] > 0] , probs = 0.999, na.rm = TRUE)
#normalize by 99.9th quantile value
exp_P_raster <- total_P_raster/exp_P_threshold
exp_P_raster[exp_P_raster > 1] <- 1

## NITRATES
total_N_raster <- fish_N_raster + crustacean_N_raster + shrimp_N_raster + tuna_N_raster + salmon_N_raster
exp_N_threshold <- quantile(total_N_raster[["before"]][total_N_raster[["before"]] > 0] , probs = 0.999, na.rm = TRUE)
#normalize by 99.9th quantile value
exp_N_raster <- total_N_raster/exp_N_threshold
exp_N_raster[exp_N_raster > 1] <- 1

## PHOSPHORUS + NITRATES
total_nutrient_raster <- total_N_raster + total_P_raster
exp_nutrient_threshold <- quantile(total_nutrient_raster[["before"]][total_nutrient_raster[["before"]] > 0] , probs = 0.999, na.rm = TRUE)
#normalize by 99.9th quantile value
exp_nutrient_raster <- total_nutrient_raster/exp_nutrient_threshold
exp_nutrient_raster[exp_nutrient_raster > 1] <- 1

## PHOSPHORUS + NITRATES PER MARICULTURE CATEGORY
nutrient_raster_increase_categories <- c(fish_N_raster[["increase"]]+fish_P_raster[["increase"]],
                                         crustacean_N_raster[["increase"]]+crustacean_P_raster[["increase"]],
                                         shrimp_N_raster[["increase"]]+shrimp_P_raster[["increase"]],
                                         tuna_N_raster[["increase"]]+tuna_P_raster[["increase"]],
                                         salmon_P_raster[["increase"]]+salmon_N_raster[["increase"]])
exp_nutrient_categories <- nutrient_raster_increase_categories / exp_nutrient_threshold 
names(exp_nutrient_categories) <- c("General marine fish","Non-shrimp crustaceans","Shrimps and prawns","Bluefin tuna","Salmonidae fish")

#### 2.2. Impact ####
#### 2.2.1. Impact across mariculture categories - WRITTEN ####
# table to store impact scores (summed across all pixels)
nutrient_impact_before_matrix <- habitat_vuln[1,] %>%
  mutate(across(-1, ~ NA))

nutrient_impact_increase_matrix <- habitat_vuln[1,] %>%
  mutate(across(-1, ~ NA))

nutrient_impact_final_matrix <- habitat_vuln[1,] %>%
  mutate(across(-1, ~ NA))

for(i in 2:ncol(habitat_vuln)){
  # loop over habitats
  this_habitat <- colnames(habitat_vuln)[i]
  this_vuln <- as.numeric(habitat_vuln[habitat_vuln$pressure=="nutrients",i]) # vulnerability of habitat i to organic pollution
  # if the habitat has 0 vulnerability to the pressure, can skip that combination
  if (this_vuln==0) {next}
  this_habitat_raster <- habitat_rasters[[this_habitat]]
  this_nutrient_impact_raster <- exp_nutrient_raster * this_habitat_raster * this_vuln
  saveRDS(this_nutrient_impact_raster, 
          paste("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/nutrient_pollution/impact_nutrient_final_",
                "_",this_habitat,"_20Jan26.rds",sep=""))
  nutrient_impact_before_matrix[1,i] <- global(this_nutrient_impact_raster[["before"]], "sum", na.rm = TRUE)
  nutrient_impact_increase_matrix[1,i] <- global(this_nutrient_impact_raster[["increase"]], "sum", na.rm = TRUE)
  nutrient_impact_final_matrix[1,i] <- global(this_nutrient_impact_raster[["final"]], "sum", na.rm = TRUE)
}

write.csv(nutrient_impact_before_matrix, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/nutrient_pollution/nutrient_impact_before_matrix.csv")
write.csv(nutrient_impact_increase_matrix, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/nutrient_pollution/nutrient_impact_increase_matrix.csv")
write.csv(nutrient_impact_final_matrix, "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/nutrient_pollution/nutrient_impact_final_matrix.csv")



#### 2.2.2. Impact per mariculture categories ####
nutrient_impact_increase_categories <- mariculture_vuln %>%
  mutate(across(-1, ~ NA))

for(i in 2:ncol(habitat_vuln)){
  # loop over habitats
  this_habitat <- colnames(habitat_vuln)[i]
  this_vuln <- as.numeric(habitat_vuln[habitat_vuln$pressure=="nutrients",i]) # vulnerability of habitat i to organic pollution
  # if the habitat has 0 vulnerability to the pressure, can skip that combination
  if (this_vuln==0) {next}
  
  for (k in 1:5){
    this_mariculture <- as.character(mariculture_vuln[k,1])
    this_habitat_raster <- habitat_rasters[[this_habitat]]
    this_exposure <- exp_nutrient_categories[[k]]
    this_nutrient_impact_raster <- this_exposure * this_habitat_raster * this_vuln
    nutrient_impact_increase_categories[k,i] <- global(this_nutrient_impact_raster, "sum", na.rm = TRUE)
  }
}  

#### 2.3. Figures ####
levels_habitat <- rev(c("pelagic","pelagic_deep","shallow_soft","soft_shelf","soft_slope","susp_feeder_reef","soft_deep","rocky_reef",      
                        "kelp_forest","hard_shelf","hard_slope","rocky_intertidal","intertidal_mud","beach","coral","seamounts",     
                        "seagrass","salt_marsh","hard_deep","mangroves"))

#### 2.3.1. Impacts across mariculture categories ####
nutrient_impact_before <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/nutrient_pollution/nutrient_impact_before_matrix.csv",
                                   row.names = 1) %>%
  pivot_longer(-pressure, names_to = "habitat", values_to = "score") %>%
  mutate(habitat=factor(habitat,levels=levels_habitat))

nutrient_impact_increase <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/nutrient_pollution/nutrient_impact_increase_matrix.csv",
                                     row.names = 1) %>%
  pivot_longer(-pressure, names_to = "habitat", values_to = "score") %>%
  mutate(habitat=factor(habitat,levels=levels_habitat))

nutrient_impact_final <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/nutrient_pollution/nutrient_impact_final_matrix.csv",
                                  row.names = 1) %>%
  pivot_longer(-pressure, names_to = "habitat", values_to = "score") %>%
  mutate(habitat=factor(habitat,levels=levels_habitat))

### STACK BARPLOT
mariculture_cat <-  c("#ffffcc","#ffeda0","#feb24c","#fd8d3c","#f03b20","#bd0026")
# before
ggplot(nutrient_impact_before, aes(x = score, y = habitat, fill = pressure)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  scale_fill_viridis_d() +
  theme_minimal() +
  labs(x = "final impacts", y = "",fill = "") 

# increase
ggplot(nutrient_impact_increase, aes(x = score, y = habitat, fill = pressure)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  scale_fill_viridis_d() +
  theme_minimal() +
  labs(x = "final impacts", y = "",fill = "") 

# before + increase
ggplot() +
  geom_bar(nutrient_impact_final,mapping=aes(x = score, y = habitat, fill = pressure),
           position="stack",stat="identity",fill="#fd8d3c",color="black",linewidth=0.1) +
  geom_bar(nutrient_impact_before,mapping=aes(x = score, y = habitat, fill = pressure),
           position="stack",stat="identity",fill="#ffeda0",color="black",linewidth=0.1) +
  theme_minimal() +
  labs(x = "final impacts", y = "",fill = "") 

# final
ggplot(nutrient_impact_final, aes(x = score, y = habitat, fill = pressure)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  scale_fill_viridis_d() +
  theme_minimal() +
  labs(x = "final impacts", y = "",fill = "") 



#### 2.3.2. Impacts per mariculture categories ####
mariculture_cat <-  c("#ffffcc","#ffeda0","#feb24c","#fd8d3c","#f03b20","#bd0026")
levels_pressure <- c("Bluefin tuna","General marine fish","Salmonidae fish",
                     "Unfed or algae fed bivalve molluscs", "Non-shrimp crustaceans","Shrimps and prawns")

nutrient_impact_increase_categories_fig <- nutrient_impact_increase_categories %>%
  pivot_longer(-species_group, names_to = "habitat", values_to = "score") %>%
  mutate(habitat=factor(habitat,levels=levels_habitat),
         species_group=factor(species_group,levels=levels_pressure))

ggplot(nutrient_impact_increase_categories_fig , aes(x = sqrt(score*100), y = habitat, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  scale_fill_manual(values=mariculture_cat)+
  theme_minimal() +
  labs(x = "increase in impacts (sqrt-transformed)", y = "",fill = "")

nutrient_impact_increase_summary <- nutrient_impact_increase_categories_fig %>%
  group_by(species_group) %>%
  summarize(score=sum(score,na.rm=T))

ggplot(nutrient_impact_increase_summary , aes(x = 1, y = sqrt(score*100), fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1) +
  scale_fill_manual(values=mariculture_cat)+
  theme_classic() +
  coord_flip() +
  labs(y = "changes in impacts (sqrt-transformed)", x = "",fill = "")


