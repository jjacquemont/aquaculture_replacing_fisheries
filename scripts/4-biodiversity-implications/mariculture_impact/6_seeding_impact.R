' this script:
(1) determines the proportion contribution of CBA species to each seafood group
(2) calculates seeding needs based on CBA contributions'

#### 0. Data download ####
levels_mariculture <- c("By-catch","Tunas","Marine fishes","Salmonids",
                        "Bivalves", "Crustaceans","Shrimps")

seeding <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/4.2.biodiv-outcomes-aquaculture/seeding/seed_farm_categories_30March26.csv") %>%
  mutate(aquaculture_category=case_when(aquaculture_category=="tunas" ~ "Tunas",
                                        aquaculture_category=="shrimps" ~ "Shrimps",
                                        aquaculture_category=="salmonids" ~ "Salmonids",
                                        aquaculture_category=="crustaceans" ~ "Crustaceans",
                                        aquaculture_category=="bivalves" ~ "Bivalves",
                                        aquaculture_category=="other marine finfish" ~ "Marine fishes")) 
# ----- bycatch values -----
' global tuna fisheries: 5.3% 
REF: Gilman, E., Suuronen, P., Chaloupka, M., 2017. Discards in global tuna fisheries. 
Marine Ecology Progress Series (Halstenbek) 582, 231–252. https://doi.org/10.3354/meps12340.

neglectible for other fisheries given low seeding values'

bycatch <- tibble(aquaculture_category=unique(seeding$aquaculture_category)) %>%
  mutate(bycatch_prop=case_when(aquaculture_category=="Tunas" ~ 0.053,
                                TRUE ~ 0))

#### 1. Biomass extraction ####
# --------- FIG - per tonne of seafood ------------
seeding_pert <- seeding %>%
  distinct(aquaculture_category,prop_cba,number,mean_median,quant25,quant75) %>%
  
   # seeding biomass required to produce 1 tonne of seafood
  mutate(   biomass_pert_median=mean_median*prop_cba,
            biomass_pert_q25=quant25*prop_cba,
            biomass_pert_q75=quant75*prop_cba) %>%

  # add bycatch values
  left_join(bycatch, by="aquaculture_category") %>%
    # tonnes of bycatch = bycatch rate * biomass for seeding
  mutate(bycatch_pert_median=bycatch_prop * biomass_pert_median,
         bycatch_pert_q25=bycatch_prop * biomass_pert_q25,
         bycatch_pert_q75=bycatch_prop * biomass_pert_q75) %>%
  pivot_longer(
    cols = c(biomass_pert_median, biomass_pert_q25, biomass_pert_q75,
      bycatch_pert_median, bycatch_pert_q25, bycatch_pert_q75),
    names_to = c("catch_type", ".value"),
    names_pattern = "(biomass|bycatch)_pert_(median|q25|q75)") %>%

  mutate(group_grey=case_when(catch_type=="biomass" ~ aquaculture_category,
                              TRUE ~ "By-catch")) %>%
 
  group_by(aquaculture_category) %>%
  mutate(tot_biomass_low=sum(q25),
         tot_biomass_high=sum(q75)) %>%
  
  # errors for stacked barplot
  ungroup() %>%
  mutate(estimate_high=sum(q25),
         estimate_low=sum(q75)) %>%
  mutate(aquaculture_category=factor(aquaculture_category,levels=levels_mariculture),
         group_grey=factor( group_grey,levels=levels_mariculture))

## by taxa
  ggplot(seeding_pert, aes(x = median, y =aquaculture_category, fill=group_grey)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.9) +
  theme_minimal() +
  theme(panel.background = element_rect(fill = "white", color = NA),
        plot.background  = element_rect(fill = "white", color = NA)) +
  labs(x = "biomass seeded (tonnes per tonne of farmed seafood)", y = "",fill = "")+
  scale_fill_manual(values = c("By-catch"="grey","Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(xmax = tot_biomass_high, xmin=tot_biomass_low),width=0.1)

  
## stacked 
mariculture_pert_seeding_biomass_stacked <- ggplot(seeding_pert, aes(y = 1, x =median, fill=group_grey)) +
    geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,orientation="y",width=0.9) +
    geom_errorbar(aes(xmax = estimate_high, xmin=estimate_low),width=0.1)+
  scale_fill_manual(values = c("By-catch"="grey","Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
    theme_classic() +
    scale_x_continuous(limits = c(0,20))+
    #coord_transform(x = "sqrt", xlim = c(0,40))+ # in order to match scale from aquafeed
    #coord_flip() +
    
    theme(axis.line.x = element_blank(),
          theme(text = element_text(family = "Arial"))) +
    labs(x = "seeding biomass (tonnes per tonne of farmed seafood)", y = "",fill = "")
  
ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_pert_seeding_biomass_stacked_22April26.png", 
         plot = mariculture_pert_seeding_biomass_stacked,
         width = 5.5, height = 1, units = "in", dpi = 300)
  


# --------- FIG - totals ------------
seeding_biomass <- seeding %>%
  group_by(aquaculture_category,prop_cba,mean_median,quant25,quant75) %>%
  
  # seeding biomass required to produce 1 tonne of seafood
  summarize(catch_drop=sum(catch_drop)) %>%
  mutate(biomass_median=mean_median*prop_cba*catch_drop,
         biomass_q25=quant25*prop_cba*catch_drop,
         biomass_q75=quant75*prop_cba*catch_drop) %>%
  
  # add bycatch values
  left_join(bycatch, by="aquaculture_category") %>%
  # tonnes of bycatch = bycatch rate * biomass for seeding
  mutate(bycatch_median=bycatch_prop * biomass_median,
         bycatch_q25=bycatch_prop * biomass_q25,
         bycatch_q75=bycatch_prop * biomass_q75) %>%
  pivot_longer(
    cols = c(biomass_median, biomass_q25, biomass_q75,
             bycatch_median, bycatch_q25, bycatch_q75),
    names_to = c("catch_type", ".value"),
    names_pattern = "(biomass|bycatch)_(median|q25|q75)") %>%
  
  mutate(group_grey=case_when(catch_type=="biomass" ~ aquaculture_category,
                              TRUE ~ "By-catch")) %>%
  
  group_by(aquaculture_category) %>%
  mutate(tot_biomass_low=sum(q25),
         tot_biomass_high=sum(q75)) %>%
  
  # errors for stacked barplot
  ungroup() %>%
  mutate(estimate_high=sum(q25),
         estimate_low=sum(q75)) %>%
  mutate(aquaculture_category=factor(aquaculture_category,levels=levels_mariculture),
         group_grey=factor( group_grey,levels=levels_mariculture))

## by taxa
ggplot(seeding_biomass, aes(x = median/10^6, y =aquaculture_category, fill=group_grey)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.9) +
  theme_minimal() +
  theme(panel.background = element_rect(fill = "white", color = NA),
        plot.background  = element_rect(fill = "white", color = NA)) +
  labs(x = "biomass seeded (Mt)", y = "",fill = "")+
  scale_fill_manual(values = c("By-catch"="grey","Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(xmax = tot_biomass_high/10^6, xmin=tot_biomass_low/10^6),width=0.1)


## stacked 
mariculture_seeding_biomass_stacked <- ggplot(seeding_biomass, aes(y = 1, x =median/10^6, fill=group_grey)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,orientation="y",width=0.9) +
  geom_errorbar(aes(xmax = estimate_high/10^6, xmin=estimate_low/10^6),width=0.1)+
  scale_fill_manual(values = c("By-catch"="grey","Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  scale_x_continuous(limits = c(0,30), breaks=c(0,10,20,30))+
  #coord_transform(x = "sqrt", xlim = c(0,40))+ # in order to match scale from aquafeed
  #coord_flip() +
  
  theme(axis.line.x = element_blank(),
        theme(text = element_text(family = "Arial"))) +
  labs(x = "biomass seeded (Mt)", y = "",fill = "")

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_seeding_biomass_stacked_22April26.png", 
       plot = mariculture_seeding_biomass_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)



#### 2. Habitat disruption ####
' habitat disruption from seeding seafood group A =
habitat disruption from fishing seafood group A x proportion of seeding of seafood group A'

## total tonnage dropped by seafood group
seafood_drop <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/seafood_group_drop_totals_15April25.csv")


## upload habitat disruption impacts by seafood group generated in '2_Fishery_habitat_impacts'

habitat_disruption <- read.csv("/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv") %>%
  filter(production=="fishing" & pressure == "habitat") %>%
  
  # calculate disruption per tonne produced 
  left_join(seafood_drop, by="seafood") %>%
  mutate(mid_pert=mid/catch_drop_tonnes,
         upper_pert=upper/catch_drop_tonnes,
         lower_pert=lower/catch_drop_tonnes) %>%
  
  left_join(seeding_pert %>%
              filter(catch_type=="biomass") %>%
              dplyr::select(aquaculture_category,median, q25,q75),
            by=c("seafood"="aquaculture_category")) %>%
  
  # calculate proportion of habitat disruption caused by seeding
  mutate(mid_pert_seeding=mid_pert*median,
         upper_pert_seeding=upper_pert*q75,
         lower_pert_seeding=lower_pert*q25) %>%
  
  # calculate upper and lower estimates for stacked barplot
  mutate(estimate_high=sum(upper_pert_seeding),
         estimate_low=sum(lower_pert_seeding)) %>%
  
  mutate(seafood=factor(seafood,levels=levels_mariculture))

# --------- FIG - per tonne of seafood ----------

## by taxa
ggplot(habitat_disruption, aes(x = mid_pert_seeding * 100, y =seafood, fill=seafood)) + # multiply by 100 to convert km2 to ha
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.9) +
  theme_minimal() +
  theme(panel.background = element_rect(fill = "white", color = NA),
        plot.background  = element_rect(fill = "white", color = NA)) +
  labs(x = "habitat disruption from seeding (ha eq)", y = "",fill = "")+
  scale_fill_manual(values = c("By-catch"="grey","Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  geom_errorbar(aes(xmax = upper_pert_seeding*100, xmin=lower_pert_seeding*100),width=0.1)


## stacked 
mariculture_pert_seeding_habitat_stacked <- ggplot(habitat_disruption, aes(y = 1, x =mid_pert_seeding * 100, fill=seafood)) + # multiply by 100 to convert km2 to ha
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,orientation="y",width=0.9) +
  geom_errorbar(aes(xmax = estimate_high*100, xmin=estimate_low*100),width=0.1,linewidth=0.2)+
  scale_fill_manual(values = c("By-catch"="grey","Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  scale_x_continuous(limits = c(0,2), breaks=c(0,1,2))+
  #coord_transform(x = "sqrt", xlim = c(0,40))+ # in order to match scale from aquafeed
  #coord_flip() +
  
  theme(axis.line.x = element_blank(),
        theme(text = element_text(family = "Arial"))) +
  labs(x = "habitat disruption from seeding (ha eq)", y = "",fill = "")

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/mariculture_pert_seeding_habitat_stacked_22April26.png", 
       plot = mariculture_pert_seeding_habitat_stacked,
       width = 5.5, height = 1, units = "in", dpi = 300)

#### 3 - Saving in master file ####
# -------------- biomass extraction --------------
## by seafood group
summary_pressures <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv")

summary_biomass_seeding <- seeding_biomass %>%
  mutate(pressure="biomass_seeding", production="farming") %>%
  dplyr::select(pressure,seafood=group_grey,production,mid=median,
                upper=q75,lower=q25)

summary_pressures <- rbind(summary_pressures,summary_biomass_seeding) %>%
  distinct(pressure,seafood,production,mid,upper,lower)

#write_csv(summary_pressures,"/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv")


# ------------ habitat disruption -------------------
summary_pressures <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv")

summary_habitat_seeding <- habitat_disruption %>%
  mutate(pressure="habitat_seeding", production="farming") %>%
  dplyr::select(pressure,seafood,production,mid=mid_pert_seeding,
                upper=upper_pert_seeding,lower=lower_pert_seeding)

summary_pressures <- rbind(summary_pressures,summary_habitat_seeding) 

#write_csv(summary_pressures,"/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv")





