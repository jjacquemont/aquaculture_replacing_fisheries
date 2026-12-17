
# LEGACY summary figures (totals / mixed units).
# R1 replacement: 5_Summary_figures_R1.R
#   -> graphs/impacts/R1/summary/

library(tidyverse)
library(data.table)
library(dtplyr)
library(viridis)

#### 0. Summary table ####
seafood_drop <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/2-fisheries-reduction/seafood_group_drop_totals_15April25.csv")

pressures <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/scripts/4-biodiversity-implications/summary_pressures.csv") %>%
  # from total pressures to pressures per tonnes
  left_join(seafood_drop, by="seafood") %>%
  
  # ghg and habitat seeding pressures are already saved per tonnes
  mutate(mid_pert=case_when(! pressure %in% c("ghg","habitat_seeding") ~ mid/catch_drop_tonnes,
                            TRUE ~ mid),
         upper_pert=case_when(! pressure %in% c("ghg","habitat_seeding")  ~upper/catch_drop_tonnes,
                              TRUE ~ upper),
         lower_pert=case_when(! pressure %in% c("ghg","habitat_seeding")  ~lower/catch_drop_tonnes,
                              TRUE ~ lower)) 

pressures_diff <- pressures %>%
  mutate(subpressure=pressure,
         pressure=sub("_.*", "", subpressure)) %>%
  
  # calculate the difference between fishing and farming impacts 
  pivot_wider(names_from=c(production), values_from=c(mid_pert,upper_pert,lower_pert)) %>%
  mutate(across(where(is.numeric), ~ replace_na(.x, 0))) %>%
  mutate(diff_mid_pert=mid_pert_fishing-mid_pert_farming,
         diff_upper_pert=upper_pert_fishing-upper_pert_farming,
         diff_lower_pert=lower_pert_fishing-lower_pert_farming) %>%
  
  # sum all elements (aquafeed, seeding, on farm) for a given pressure x seafood
  group_by(pressure,seafood) %>%
  mutate(diff_mid_pert_tot=sum(diff_mid_pert),
         diff_upper_pert_tot=sum(diff_upper_pert),
         diff_lower_pert_tot=sum(diff_lower_pert)) %>%
  ungroup() %>%
  
  mutate(diff_direction=case_when(diff_mid_pert_tot>0 ~ "#025756",
                                      TRUE ~ "red3"))


ggplot(pressures_diff, aes(y=pressure, x= diff_mid_pert,fill=subpressure)) +
  geom_bar(stat="identity",position="stack",color="black",linewidth=0.1,width=0.9)+
  theme_classic()+
  facet_wrap(~ seafood)

ggplot(pressures_diff %>% distinct(pressure,seafood,diff_mid_pert_tot,diff_direction),
       aes(y=pressure, x= diff_mid_pert_tot,fill=diff_direction)) +
  geom_bar(stat="identity",color="black",linewidth=0.1,width=0.9)+
  scale_fill_manual(values=c("#025756","red3")) +
  theme_classic()+
  facet_wrap(~ seafood, nrow=1)

## BEST ONE
ggplot(pressures_diff %>% distinct(pressure,seafood,diff_mid_pert_tot,diff_direction),
       aes(y=seafood, x= diff_mid_pert_tot,fill=diff_direction)) +
  geom_bar(stat="identity",color="black",linewidth=0.1,width=0.9)+
  scale_fill_manual(values=c("#025756","red3")) +
  theme_classic()+
  facet_wrap(~ pressure, nrow=1, scales = "free_x")


ggplot(pressures_diff,aes(y=seafood, x= diff_mid_pert,fill=subpressure)) +
  geom_bar(stat="identity",color="black",linewidth=0.1,width=0.9)+
  #scale_fill_manual(values=c("#025756","red3")) +
  theme_classic()+
  facet_wrap(~ pressure, nrow=1, scales = "free_x")


#### 1. Habitat disruption ####
levels_mariculture <- c("By-catch","Tunas","Marine fishes","Salmonids",
                        "Bivalves", "Crustaceans","Shrimps")

habitat <- pressures %>%
  mutate(subpressure=paste(pressure,"_",production,sep=""),
         pressure=sub("_.*", "", subpressure)) %>%
  filter(pressure=="habitat") %>%
  mutate(across(where(is.numeric),~ ifelse(production == "farming", .x, -.x))) %>%
  group_by(subpressure,production) %>%
  mutate(error_high=sum(upper_pert,na.rm=T),
         error_low=sum(lower_pert,na.rm=T)) %>%
  ungroup() %>%
  mutate(seafood=factor(seafood, levels=levels_mariculture),
         subpressure=factor(subpressure,
                            levels=c("habitat_seeding_farming","habitat_aquafeed_farming",
                                     "habitat_farming","habitat_fishing")))
# ----------- data facts -----------
' decrease in total habitat disruption'
disruption_farming <- habitat %>% filter(production=="farming") %>% pull(mid) %>% sum()
disruption_fishing <- abs(habitat %>% filter(production=="fishing") %>% pull(mid) %>% sum())

(disruption_fishing-disruption_farming)/disruption_fishing

# ----------- graph ----------------
all_habitat_disruption <- ggplot(habitat, aes(x = mid_pert*100, y = subpressure, fill = seafood)) +
  geom_bar(position="stack",stat="identity",color="black",linewidth=0.1,width=0.7) +
  geom_errorbar(aes(xmax = error_high*100, xmin=error_low*100),width=0.1,linewidth=0.2)+
  scale_fill_manual(values = c("Salmonids"="#01665e","Marine fishes"="#c7eae5","Tunas"="#80cdc1",
                               "Crustaceans"="#dfc27d", "Bivalves"="#bf812d","Shrimps"="#8c510a"))+
  theme_classic() +
  theme(axis.line.x = element_blank(),
        theme(text = element_text(family = "Arial"))) +
  labs(x = "habitat disruption (ha eq)", y = "",fill = "") 

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/impacts/all_habitat_disruption_stacked_28Apr26.png", 
       plot = all_habitat_disruption ,
       width = 7, height = 3, units = "in", dpi = 300)


ggplot(hab_dest_outcome, aes(x = score, y = habitat, fill = pressure)) +
  geom_bar(position="stack",stat="identity",color="black",lwd=0.1) +
  scale_fill_manual(values=pressure_colors)+
  theme_minimal() +
  labs(x = "changes in impacts (sqrt-transformed)", y = "",fill = "pressure")+
  geom_blank(aes(x = 0))+
  scale_x_continuous(limits = c(NA, 100))

ggplot(hab_dest_outcome_summary , aes(x = 1, y = score, fill = pressure)) +
  geom_col(position="stack",stat="identity",color="black",lwd=0.1) +
  scale_fill_manual(values=pressure_colors)+
  theme_classic() +
  coord_flip() +
  labs(y = "changes in impacts (sqrt-transformed)", x = "",fill = "")+
  geom_hline(yintercept = -1, color = "white", linewidth = 2)
