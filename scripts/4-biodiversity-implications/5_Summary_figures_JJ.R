
#### 1. Habitat destruction ####
levels_pressure <- c("pel_lb","pel_hb","dem_nd_lb","dem_nd_hb","dem_dest","Bluefin tuna","General marine fish","Salmonidae fish",
                        "Unfed or algae fed bivalve molluscs", "Non-shrimp crustaceans","Shrimps and prawns")

levels_habitat <- rev(c("pelagic","pelagic_deep","shallow_soft","soft_shelf","soft_slope","susp_feeder_reef","soft_deep","rocky_reef",      
                    "kelp_forest","hard_shelf","hard_slope","rocky_intertidal","intertidal_mud","beach","coral","seamounts",     
                    "seagrass","salt_marsh","hard_deep","mangroves"))

fishery_cat <- c("#deebf7","#9ecae1","#807dba","#08519c","#54278f")
mariculture_cat <-  c("#ffffcc","#ffeda0","#feb24c","#fd8d3c","#f03b20","#bd0026")
pressure_colors <- c(fishery_cat,mariculture_cat)



hab_dest_aqua <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/aqua_habitat_dest_summary_15Jan26.csv") %>%
  dplyr::select(-X,-total_impact_hab) %>%
  rename(pressure=species_group) %>%
  mutate(score=sqrt(score))

hab_dest_fishery <-read.csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.1.biodiv-outcomes-fisheries/fishery_habitat_dest_summary_15Jan26.csv")%>%
  dplyr::select(-X) %>%
  mutate(habitat=case_when(habitat=="salt.marsh"~"salt_marsh",
                           habitat=="coral.reef"~"coral",
                           habitat=="d.h.bottom"~"hard_deep",
                           habitat=="inttidalmud"~"intertidal_mud",    
                           habitat=="rky.intidal"~"rocky_intertidal",
                           habitat=="hard.shelf"~"hard_shelf",
                           habitat=="hard.slope"~"hard_slope",
                           habitat=="rocky.reef"~"rocky_reef",
                           habitat=="kelp"~"kelp_forest",
                           habitat=="d.s.benthic"~"soft_deep", 
                           habitat=="suspension.reef"~"susp_feeder_reef",
                           habitat=="s.t.s.bottom"~"shallow_soft",
                           habitat=="soft.slope"~"soft_slope",
                           habitat=="soft.shelf"~"soft_shelf",
                           habitat=="deep.waters"~"pelagic_deep",
                           habitat=="surface.waters"~"pelagic",
                           TRUE~habitat),
         score=-sqrt (score * 100)) # multiply by 100 km2 which is the area of each cell to have values comparable to aquaculture.  

hab_dest_outcome <- hab_dest_aqua %>%
  #left_join(hab_dest_fishery, by=c("habitat"))
  bind_rows(hab_dest_fishery) %>%
  mutate(pressure=factor(pressure,levels=levels_pressure),
         habitat=factor(habitat, levels=levels_habitat))

hab_dest_outcome_summary <- hab_dest_outcome %>%
  group_by(pressure) %>%
  summarize(score=sum(score,na.rm=T))

ggplot(hab_dest_outcome, aes(x = score, y = habitat, fill = pressure)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1) +
  scale_fill_manual(values=pressure_colors)+
  theme_minimal() +
  labs(x = "changes in impacts (sqrt-transformed)", y = "",fill = "pressure")+
  geom_blank(aes(x = 0))+
  scale_x_continuous(limits = c(NA, 100))

ggplot(hab_dest_outcome_summary , aes(x = 1, y = score, fill = pressure)) +
  geom_bar(position="stack",stat="identity",color="black",size=0.1) +
  scale_fill_manual(values=pressure_colors)+
  theme_classic() +
  coord_flip() +
  labs(y = "changes in impacts (sqrt-transformed)", x = "",fill = "")+
  geom_hline(yintercept = -1, color = "white", linewidth = 2)
