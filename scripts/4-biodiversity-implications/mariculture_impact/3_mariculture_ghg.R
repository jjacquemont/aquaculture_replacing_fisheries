library(data.table)
library(janitor)
library(tidyverse)
library(raster)
library(RColorBrewer)
library(furrr)
library(rnaturalearth)

#### 0. Data download ####
# correspondence between fished species and mariculture categories
species_to_cat <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/3-expanding-aquaculture/fished_sp_to_mariculture_cat_30March26.csv")

'file with values of dropped catch per species and gear type produced in "2-fishery-reduction" '
species_gear_drop <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/species_gear_catch_drop_1_30March26.csv") %>%
  
  # from species to mariculture categories
  left_join(species_to_cat,by="species_name") %>%
  group_by(mapping_cat) %>%
  summarize(catch_drop=sum(catch_drop))

# values of GHG for aquaculture
seafood_emission <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/vulnerability/mariculture_emissions.csv") %>%
  janitor::clean_names() %>%
  
  # remove high emissions systems that remain rare (outliers)
  filter(! system %in% c("Raceway","Recirculating tanks")) %>%
  mutate(ghg_midpoint=(ghg_low+ghg_high)/2)



#### 1. Carbon emissions ####
N20_emissions <- 0.791 # kg CO2 eq / kg live fish

levels_mariculture <- c("Tunas","Marine fishes","Salmonids",
                        "Bivalves", "Crustaceans","Shrimps")

# -------- avg emissions by seafood category --------
avg_emissions <- seafood_emission %>%
  group_by(species_group) %>%
  summarize(ghg_mean=mean(ghg_midpoint),
            ghg_high=mean(ghg_high),
            ghg_low=mean(ghg_low),
            n=n())
  
## non-shrimp crustaceans are assigned the same value as shrimps 
avg_emissions <-  bind_rows( avg_emissions, avg_emissions %>% filter(species_group == "Shrimps") %>% 
  mutate(species_group = "Crustaceans")) %>%

  # add nitrification-related emissions
  mutate(ghg_mean=ghg_mean + N20_emissions,
         ghg_high=ghg_high + N20_emissions,
         ghg_low=ghg_low + N20_emissions,
         
         error_high=sum(ghg_high, na.rm=T),
         error_low=sum(ghg_low, na.rm=T)) %>%
  
  mutate(species_group=factor(species_group, levels=levels_mariculture))

## on-farm emissions only
onfarm_emissions <- seafood_emission %>%
  group_by(species_group) %>%
  summarize(ghg_mean_onfarm=mean(ghg_midpoint*percent_energy/100) + N20_emissions,
         ghg_low_onfarm=mean(ghg_low*percent_energy/100)+ N20_emissions,
         ghg_high_onfarm=mean(ghg_high*percent_energy/100)+ N20_emissions) 

onfarm_emissions <-  bind_rows(onfarm_emissions, onfarm_emissions %>% filter(species_group == "Shrimps") %>% 
                               mutate(species_group = "Crustaceans")) %>%
  
  mutate(species_group=factor(species_group, levels=levels_mariculture))


# -------- increased emissions from expanding mariculture  --------
increased_emissions <- species_gear_drop %>%
  left_join(avg_emissions,by=c("mapping_cat"="species_group")) %>%
  
  mutate(tot_ghg_midpoint_kg=catch_drop*ghg_mean*1000, # catch drop in tons, ghg mean per kg
         tot_ghg_high_kg=catch_drop*ghg_high*1000,
         tot_ghg_low_kg=catch_drop*ghg_low*1000,
         mapping_cat=factor(mapping_cat,levels=levels_mariculture),
         
         # calculate values for stacked barplot errorbars
         ghg_high_errorbar=sum(tot_ghg_high_kg),
         ghg_low_errorbar=sum(tot_ghg_midpoint_kg)-sum(tot_ghg_low_kg)) %>%

  left_join(onfarm_emissions %>%
              dplyr::select(species_group,ghg_mean_onfarm,ghg_low_onfarm,ghg_high_onfarm),
            by=c("mapping_cat"="species_group")) %>%
  
  mutate(onfarm_ghg_midpoint_kg=catch_drop*ghg_mean_onfarm*1000, # catch drop in tons, ghg mean per kg
         onfarm_ghg_low_kg=catch_drop*ghg_low_onfarm*1000, 
         onfarm_ghg_high_kg=catch_drop*ghg_high_onfarm*1000) %>%
  
  mutate(mapping_cat=factor(mapping_cat, levels=levels_mariculture))


#### 2. Figures ####
#mariculture_cat <-  c("#ffffcc","#ffeda0","#feb24c","#fd8d3c","#f03b20","#bd0026")


#---------------- stacked barplot - total emissions ----------------
mariculture_ghg_stacked <- ggplot(increased_emissions , aes(x = 1, y = tot_ghg_midpoint_kg/10^9, fill = mapping_cat)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  coord_flip() +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(ymax = ghg_high_errorbar/10^9, ymin=ghg_low_errorbar/10^9),width=0.1)+
  theme_classic() +
  labs(y = "CO2eq  (Mt)", x = "",fill = "")

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_ghg_stacked.png", 
       plot = mariculture_ghg_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)

#---------------- stacked barplot - emissions / kg seafood ----------------
mariculture_per_tonne_ghg_stacked <- ggplot(avg_emissions , aes(x = 1, y = ghg_mean, fill = species_group)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1) +
  coord_flip() +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(ymax = error_high, ymin=error_low),width=0.1)+
  theme_classic() +
  scale_y_continuous(limits = c(0, 60), breaks = c(0, 20,40,60) )+
  labs(y = "tonne CO2eq / tonne seafood", x = "",fill = "")+
  theme(axis.line.x = element_blank(),
        theme(text = element_text(family = "Arial")))

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_per_tonne_ghg_stacked.png", 
       plot = mariculture_per_tonne_ghg_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)

#---------------- barplot by seafood group --------------

# --------------- barplot by seafood group - total emissions from expansion -----------
ggplot(increased_emissions , aes(x = mapping_cat, y = tot_ghg_midpoint_kg/10^9, fill = mapping_cat)) +
  geom_bar(stat="identity",color="black",linewidth=0.1, width=0.7, alpha=0.6) +
  
  # adding info on on-farm emissions
  geom_bar(mapping= aes(x = mapping_cat, y = onfarm_ghg_midpoint_kg/10^9, fill = mapping_cat),
           stat="identity",color="black",linewidth=0.1, width=0.7) +
  geom_text(aes(label=n),hjust=-0.3, vjust=1.5,size=3)+
  coord_flip() +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(ymax = tot_ghg_high_kg/10^9, ymin=tot_ghg_low_kg/10^9),width=0.1)+
  theme_minimal() +
  labs(y = "CO2eq  (Mt)", x = "",fill = "")

#  --------------- barplot by seafood group -  emissions / kg seafood -----------------
ggplot(avg_emissions , aes(x = species_group, y = ghg_mean, fill = species_group)) +
  geom_bar(stat="identity",color="black",linewidth=0.1, width=0.7,alpha=0.6) +
  
  # adding info on on-farm emissions
  geom_bar(onfarm_emissions,
           mapping= aes(x = species_group, y = ghg_mean_onfarm, fill = species_group),
           stat="identity",color="black",linewidth=0.1, width=0.7) +
  coord_flip() +
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(ymax = ghg_high, ymin=ghg_low),width=0.1)+
  theme_minimal() +
  labs(y = "tonne CO2eq/tonne farmed", x = "",fill = "") +
  geom_text(aes(label=n),hjust=-0.3, vjust=1.5,size=3)


# ------------- 3. Summary table -----------------
summary_pressures <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv") %>%
  filter(!(pressure=="ghg" & production=="farming"))

summary_ghg <- avg_emissions %>%
  mutate(production="farming", pressure="ghg") %>%
  # ghg are compared between farming and fishing in tonnes
  dplyr::select(pressure,seafood=species_group,production,mid=ghg_mean,upper=ghg_high,
                lower=ghg_low)

summary_pressures <- rbind(summary_pressures,summary_ghg)

#write_csv(summary_pressures,"/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv")


