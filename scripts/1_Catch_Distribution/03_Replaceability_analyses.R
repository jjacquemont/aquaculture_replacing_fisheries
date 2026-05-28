library(viridis)
library(tidyverse)
library(oharac)
library(terra)
library(sf)
library(patchwork)

#### 0 - Data download ####
#### 0.1. Fishing data ####
# species info and groups
species_info <- read_csv(file.path("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/aquaculture/FAO_2025/CL_FI_SPECIES_GROUPS.csv"),show_col_types = FALSE) %>%
  dplyr::select("3A_Code","Taxonomic_Code","Identifier","Name_En", "Scientific_Name","Major_Group","Yearbook_Group_En","ISSCAAP_Group_En","CPC_Class_En") %>%
  janitor::clean_names() %>%
  mutate(scientific_name=tolower(scientific_name))

# catch_df: original Watson dataset, 
  #catches from 2015 to 2017
catch_df <- read_csv(file.path("/home/shares/aquaculture/input/Watson/v5.0/Catch2015_2019.csv")) %>%
  janitor::clean_names() %>%
  filter(reported_ind!=0)
sum(catch_df$reported_ind)/3
#sum(catch_df$reported_ind[catch_df$i_year==2017]) #77348225
#sum(catch_df$reported_ind[catch_df$i_year==2016]) #75679297
#sum(catch_df$reported_ind[catch_df$i_year==2016]) #76574286

# catch_disag_df: dataset with all catch disaggregated to the species level, from
  # "01_Disaggregating high taxonomic groups.qmd".
  # Still data from 2015 to 2017!!
catch_disag_df <- read_csv(file.path("/home/shares/aquaculture/ARF/jacquemont_2025/generated_data/catches_disaggregated_Oct27_25.csv")) %>%
  filter(reported_ind!=0) %>% 
  # harmonize species scientific names 
  mutate(species_name=str_replace_all(species_name, "_", " ")) %>%
  mutate(species_name=case_when(species_name=="pagrus auratus"~"chrysophrys auratus",
                                species_name=="thyrsites atun"~"leionura atun",
                                TRUE ~ species_name)) %>%
  left_join(species_info %>% dplyr::select("scientific_name","x3a_code"),
            by=c("species_name"="scientific_name")) 

sum(catch_disag_df$reported_ind)/3 #70,558,708

# cell realloc: allocation of Watson cells to locations identified by GFW as containing activities'
cell_realloc <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/fishing_w_reallocated_Gage_GFW_0.5_Nov10_25.csv") %>%
  distinct(lon_centre.x,lat_centre,new_lat,new_lon,cell)

w_country <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_country.csv") %>% 
  janitor::clean_names() 

w_gear_df <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_gear.csv") %>%
  janitor::clean_names() %>%
  distinct(f_gear_code,fleet_gear_name)

#### 0.2. Mariculture data ####

# farmed species (avg over last 3 years), removing algae
species_farmed <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/aquaculture/FAO_2025/Aquaculture_Quantity.csv") %>%
  janitor::clean_names() %>%
  filter(period>2020) %>% # 3 most recent years of data
  group_by(species_alpha_3_code) %>%
  summarize(tons_aqua=sum(value)/3, # tons / year
            environment_alpha_2_code=paste(unique(environment_alpha_2_code), collapse = ", ")) %>%
  left_join(species_info, by=c("species_alpha_3_code"="x3a_code")) %>%
  filter(major_group!="PLANTAE AQUATICAE") %>%
  # remove strictly inland species
  filter(environment_alpha_2_code!="IN")

#write_csv(species_farmed %>%
 #           dplyr::select(species_alpha_3_code,tons_aqua,scientific_name),
  #        "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/farmed_sp_2April26.csv")

# farmed genus
genus_farmed <- species_farmed %>%
  mutate(genus=sub(" .*", "", scientific_name))%>%
  group_by(genus) %>%
  summarize(tons_aqua=sum(tons_aqua))

#### 1. Replaceable catch ####
#### 1.0. Farmed species ####
## total species = 324
species_farmed %>%
  nrow()

# by major group
species_farmed %>%
  # remove strictly inland species
  filter(environment_alpha_2_code!="IN") %>%
  group_by(major_group) %>%
  summarize(nb_species=n())
  
## total species with more than 1t production = 286
species_farmed %>%
  # remove strictly inland species
  filter(environment_alpha_2_code!="IN") %>%
  filter(tons_aqua>1) %>%
  nrow()

# by major group
species_farmed %>%
  # remove strictly inland species
  filter(environment_alpha_2_code!="IN") %>%
  filter(tons_aqua>1) %>%
  group_by(major_group) %>%
  summarize(nb_species=n())

#### 1.1. Fished species ####
fished_species <- catch_disag_df %>%
  group_by(c_number,species_name,x3a_code) %>%
  # divide catches by 3 to average over 3 years of catch
  summarize(reported_ind=sum(reported_ind)/3) %>% 
  # keep only species with over 1 ton of catch
  filter(reported_ind>1)

sum(fished_species$reported_ind) #70,553,195

## total fishery catch per country
country_tot_captures <- fished_species %>%
  group_by(c_number) %>%
  summarize(reported_ind=sum(reported_ind))%>%
  left_join(w_country, by=c("c_number"="cnumber")) %>%
  arrange(desc(reported_ind)) %>%
  mutate(fao_name=case_when(fao_name=="China Main" ~ "China",
                            fao_name=="Russian Fed" ~ "Russia",
                            TRUE~fao_name))

#### 1.2. Fished and farmed species - global - WRITTEN ####
## farmable catch
farmable_catch <- fished_species %>%
  # inner join to only keep farmed species
  inner_join(species_farmed, by=c("x3a_code"="species_alpha_3_code"))

## species with both 1 tonne or more production from aquaculture and fisheries
farmable_species <- farmable_catch %>%
  group_by(major_group,species_name,name_en) %>%
  summarize(caught_ton=sum(reported_ind),farmed_ton=sum(tons_aqua)) %>%
  arrange(desc(caught_ton)) %>%
  mutate(major_group=factor(major_group,levels=rev(c("PISCES","MOLLUSCA","CRUSTACEA","INVERTEBRATA AQUATICA"))))
  
## nb of species both caught and fished: 155
unique(farmable_species$species_name)

## volume of farmable catch
sum(farmable_species$caught_ton) # 9,173,041

## prop of total catch
sum(farmable_species$caught_ton)/sum(fished_species$reported_ind)*100 # 13%

## by major group
farmable_species %>%
  group_by(major_group) %>%
  summarize(nb_species=n())

#write_csv(farmable_species,
#         "/home/jacquemont/aquaculture_replacing_fisheries/results/1-Replaceability/fish_and_farmed_sp_4May26.csv")


# ------------- Figure 1C --------------------
## all species
farmable_species_graph <- farmable_species %>%
  ungroup() %>%
  slice(1:20) %>%
  mutate(name_en=factor(name_en,levels=rev(unique(name_en)))) %>%
  pivot_longer(cols = c(caught_ton, farmed_ton),
               names_to = "prod_type", values_to = "tons") %>%
  arrange(desc(name_en)) %>%
  mutate(prod_type=factor(prod_type,levels=c( "farmed_ton","caught_ton")))

ggplot(farmable_species_graph,aes(x=name_en,y=tons,fill=prod_type)) +
  geom_bar(stat="identity",position="dodge",width=0.6)+
  coord_flip()+
  scale_y_log10()+
  theme_classic()+
  scale_fill_manual(values=c("steelblue","tan"))

## fish
farmable_species_fish <- farmable_species %>%
  filter(major_group=="PISCES") %>%
  ungroup() %>%
  slice(1:10) %>%
  mutate(name_en=case_when(name_en=="Pink(=Humpback) salmon" ~ "Pink salmon",
                           name_en=="Chum(=Keta=Dog) salmon" ~ "Chum salmon",
                           name_en=="Sockeye(=Red) salmon" ~ "Sockeye salmon",
                           TRUE ~ name_en),
    name_en=factor(name_en,levels=rev(unique(name_en)))) %>%
  pivot_longer(cols = c(caught_ton, farmed_ton),
               names_to = "prod_type", values_to = "tons") %>%
  arrange(desc(name_en)) %>%
  mutate(prod_type=factor(prod_type,levels=c( "farmed_ton","caught_ton")))

farmable_fish_plot <- ggplot(farmable_species_fish,
                             aes(x=name_en,y=tons,fill=prod_type)) +
  geom_bar(stat="identity",position="dodge",width=0.6)+
  coord_flip()+
  scale_y_log10(labels = scales::comma)+
  theme_classic()+
  theme(legend.position = "none",
        axis.text = element_text(size = 11))+
  scale_fill_manual(values=c("steelblue","tan"))+
  labs(y="Tonnes",x="")
farmable_fish_plot

## crustacean
farmable_species_crustaceans <- farmable_species %>%
  filter(major_group=="CRUSTACEA") %>%
  ungroup() %>%
  slice(1:10) %>%
  mutate(name_en=factor(name_en,levels=rev(unique(name_en)))) %>%
  pivot_longer(cols = c(caught_ton, farmed_ton),
               names_to = "prod_type", values_to = "tons") %>%
  arrange(desc(name_en)) %>%
  mutate(prod_type=factor(prod_type,levels=c( "farmed_ton","caught_ton")))

farmable_crustacean_plot <-ggplot(farmable_species_crustaceans,
                                  aes(x=name_en,y=tons,fill=prod_type)) +
  geom_bar(stat="identity",position="dodge",width=0.6)+
  coord_flip()+
  scale_y_log10(labels = scales::comma, breaks=c(10,1000,1000000)) +
  theme_classic()+
  theme(legend.position = "none",
        axis.text = element_text(size = 11))+
  scale_fill_manual(values=c("steelblue","tan"))+
  labs(y="Tonnes",x="")
farmable_crustacean_plot

## mollusk
farmable_species_mollusc <- farmable_species %>%
  filter(major_group=="MOLLUSCA") %>%
  ungroup() %>%
  slice(1:10) %>%
  mutate(name_en=case_when(name_en=="Northern quahog(=Hard clam)" ~ "Hard clam",
                           TRUE ~ name_en),
         name_en=factor(name_en,levels=rev(unique(name_en)))) %>%
  pivot_longer(cols = c(caught_ton, farmed_ton),
               names_to = "prod_type", values_to = "tons") %>%
  arrange(desc(name_en)) %>%
  mutate(prod_type=factor(prod_type,levels=c( "farmed_ton","caught_ton")))

farmable_mollusc_plot <-ggplot(farmable_species_mollusc,
                               aes(x=name_en,y=tons,fill=prod_type)) +
  geom_bar(stat="identity",position="dodge",width=0.6)+
  coord_flip()+
  scale_y_log10(labels = scales::comma) +
  theme_classic()+
  theme(legend.position = "none",
        axis.text= element_text(size = 11))+
  scale_fill_manual(values=c("steelblue","tan"))+
  labs(y="Tonnes",x="")
farmable_mollusc_plot

fig1C <- farmable_fish_plot + farmable_crustacean_plot + farmable_mollusc_plot
fig1C

ggsave(plot=fig1C,"/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/fig1C_27May26.png",
       height=3.5,width=11.5, dpi=300)

#### 1.3. Fished and farmed species - by country ####
## farmable catch by country
farmable_catch_species <-  farmable_catch %>%
  group_by(c_number) %>%
  summarize(replaceable_catch=sum(reported_ind)) %>%
  left_join(country_tot_captures) %>%
  mutate(prop_replaceable=replaceable_catch/reported_ind*100) %>%
  mutate(fao_name=case_when(fao_name=="China Main" ~ "China",
                                   fao_name=="Russian Fed" ~ "Russia",
                                   TRUE~fao_name),
                fao_name=factor(fao_name,levels=rev(country_tot_captures$fao_name))) %>%
  arrange(desc(reported_ind))


## figure 
ggplot(farmable_catch_species[0:20,])+
  geom_bar(stat="identity",aes(x=fao_name,y=reported_ind),fill="tan",width=0.7)+
  geom_bar(stat="identity",aes(x=fao_name,y=replaceable_catch),fill="steelblue",width=0.7)+
  coord_flip()+
  theme_classic()+
  geom_text(aes(label=round(prop_replaceable,0), x=fao_name,y=replaceable_catch),
            hjust = -0.5, vjust=0.5, #position above bar
            color="black", size=3)+
  labs(x="", y="catch (tons / year)") 

## nb of species farmed and fished by country
country_species_farmable <- farmable_catch %>%
  ungroup() %>%
  distinct(c_number,species_name,major_group)%>%
  left_join(w_country, by=c("c_number"="cnumber")) %>%
  group_by(fao_name,major_group) %>%
  summarize(nb_species=n()) %>%
  mutate(fao_name=case_when(fao_name=="China Main" ~ "China",
                            fao_name=="Russian Fed" ~ "Russia",
                            TRUE~fao_name),
    fao_name=factor(fao_name,levels=rev(unique(farmable_catch_species $fao_name)))) %>%
  arrange(desc(fao_name))

# ------ Figure 1A: number of species fished & farmed by country -------
# by country
fig1A_countries <- ggplot(country_species_farmable[0:61,])+
  geom_bar(stat="identity",aes(x=fao_name,y=nb_species,fill=major_group),width=0.6,
           color="black",linewidth=0.3)+
  scale_fill_manual(values = c("PISCES"="#01665e",
                               "INVERTEBRATA AQUATICA"="#dfc27d", "MOLLUSCA"="#bf812d","CRUSTACEA"="#8c510a"))+
  coord_flip()+
  theme_classic()+
  theme(axis.text = element_text(size = 10))+
  labs(x="", y="Number of species") 
fig1A_countries

ggsave(plot=fig1A_countries,"/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/fig1A_countries_27May26.png",
       height=5,width=6, dpi=300)

# global taxa composition, by volume caught
ggplot(farmable_species %>% 
         group_by(species_name,major_group) %>% 
         summarize(caught_ton=sum(caught_ton))%>% 
         arrange(desc(caught_ton)))+
  geom_bar(stat="identity",aes(x=1,y=caught_ton,fill=major_group),width=0.6,
           color="black",linewidth=0.1)+
  scale_fill_manual(values = c("PISCES"="#01665e",
                               "INVERTEBRATA AQUATICA"="#dfc27d", "MOLLUSCA"="#bf812d","CRUSTACEA"="#8c510a"))+
  coord_flip()+
  theme_classic()+
  labs(x="", y="tonnes of wild caught") 

# ------ Figure 1A: number of species fished & farmed globally -------
fig1A_global <- ggplot(farmable_species %>% 
         group_by(major_group) %>% 
         summarize(species_nb=n()))+
  geom_bar(stat="identity",aes(x=1,y=species_nb,fill=major_group),width=0.6,
           color="black",linewidth=0.1)+
  scale_fill_manual(values = c("PISCES"="#01665e",
                               "INVERTEBRATA AQUATICA"="#dfc27d", "MOLLUSCA"="#bf812d","CRUSTACEA"="#8c510a"))+
  coord_flip()+
  theme_classic()+
  theme(legend.position = "none")+
  labs(x="", y="Number of species") 
fig1A_global

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/fig1A_global_27May26.png", 
       plot = fig1A_global,
       width = 5, height = 1, units = "in", dpi = 300)

#### 1.4. replaceable genus catch per country ####
genus_fished <- fished_species %>%
  mutate(genus=sub(" .*", "", species_name)) %>%
  group_by(c_number,genus,species_name) %>%
  summarize(reported_ind=sum(reported_ind))

farmable_catch_genus <- genus_fished %>%
  inner_join(genus_farmed, by="genus") %>% 
  group_by(c_number) %>%
  summarize(replaceable_catch_genus=sum(reported_ind)) %>%
  left_join(country_tot_captures) %>%
  mutate(prop_replaceable_genus=replaceable_catch_genus/reported_ind*100) %>%
  mutate(fao_name=factor(fao_name,levels=rev(country_tot_captures$fao_name)))%>%
  arrange(desc(reported_ind)) %>%
  left_join(farmable_catch_species %>% 
              dplyr::select(replaceable_catch_sp=replaceable_catch,
                            prop_replaceable_sp=prop_replaceable,
                            fao_name), by ="fao_name")

# write.csv(farmable_catch_genus, "/home/jacquemont/aquaculture_replacing_fisheries/results/1-Replaceability/fig1B_prop_replaceable_countries.csv")

# --------- Fig 1B - by country ------------
farmable_catch_genus_compo <- genus_fished %>%
  inner_join(genus_farmed, by="genus") %>% 
  group_by(genus) %>%
  mutate(replaceable_catch_genus=sum(reported_ind)) %>%
  ungroup() %>%
  left_join(farmable_species, by="species_name") %>%
  group_by(species_name,genus,replaceable_catch_genus,farmed_ton) %>%
  summarize(fished_ton=sum(reported_ind))

fig1B_country <- ggplot(farmable_catch_genus[0:20,])+
  geom_bar(stat="identity",aes(x=fao_name,y=reported_ind/10^6),fill="tan",width=0.7)+
  geom_bar(stat="identity",aes(x=fao_name,y=replaceable_catch_genus/10^6),fill="steelblue",width=0.7)+
  geom_bar(data=farmable_catch_species[0:20,],stat="identity",aes(x=fao_name,y=replaceable_catch/10^6),
           fill="lightblue2",width=0.7)+
  coord_flip(clip="off")+
  theme_classic()+
  theme(plot.margin = margin(5, 40, 5, 5),
        theme(axis.text = element_text(size = 11)))+
  geom_text(aes(label=paste(round(prop_replaceable_sp,0),"%, ",
                            round(prop_replaceable_genus,0),"%", sep=""),
                x=fao_name,y=reported_ind/10^6),
            hjust = -0.1, vjust=0.4,color="black", size=3)+
  labs(x="", y=expression("Million tonnes year"^{ - 1}))
fig1B_country 

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/Fig1B_country_27May26.png", 
       plot = fig1B_country,height=5,width=4, dpi = 300)


# ---------- Fig 1B - global ------------
tot_capture <- sum(country_tot_captures$reported_ind) # 70,553,195
tot_farmable_sp <- sum(farmable_catch_species$replaceable_catch) # 9,173,041
tot_farmable_sp/tot_capture * 100 # 13%

tot_farmable_genus <- sum(farmable_catch_genus$replaceable_catch_genus) # 21,381,127
tot_farmable_genus/tot_capture * 100 # 30%

fig1B_global <- ggplot()+
  geom_bar(stat="identity",aes(x=0.8,y=tot_capture/10^6),fill="tan",width=0.6)+
  geom_bar(stat="identity",aes(x=0.75,y=tot_farmable_genus/10^6),fill="steelblue",width=0.5)+
  geom_bar(stat="identity",aes(x=0.7,y=tot_farmable_sp/10^6),fill="lightblue2",width=0.4)+
  coord_flip()+
  theme_classic()+
  theme(legend.position = "none")+
  labs(x="", y=expression("Million tonnes year"^{ - 1}))
fig1B_global

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/fig1B_global_27May26.png", 
       plot = fig1B_global,
       width = 4, height = 1.1, units = "in", dpi = 300)


#### 2. Spatial distribution -- RUN ####
#-----2.1. Before spatial reallocation -- RUN -------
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
  inner_join(genus_farmed, by="genus") %>%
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
ext <- ext(min(prop_replaceable_map$lon_centre,na.rm = T),
           max(prop_replaceable_map$lon_centre,na.rm = T),
           min(prop_replaceable_map$lat_centre,na.rm = T),
           max(prop_replaceable_map$lat_centre,na.rm = T))

r_template_0.5 <- rast(ext, resolution=0.5, crs="EPSG:4326")
vir_colors <- rev(viridis(100))
my_colors <- c("white", vir_colors)

cells_w_vect_0.5 <- vect(prop_replaceable_map, geom=c("lon_centre","lat_centre"),crs="EPSG:4326")
cells_w_rast_0.5 <-  rasterize(cells_w_vect_0.5, r_template_0.5, field= "prop_rep_sp")
plot(cells_w_rast_0.5, col=my_colors)

#---------- 2.2. After spatial reallocation -- RUN ------------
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

'----  data verification -------
sum(prop_replaceable_map_realloc$reported_ind_tot) # should still be 70,558,708
#sum(prop_replaceable_map_realloc$replaceable_sp)/sum(prop_replaceable_map_realloc$reported_ind_tot)*100 # still 13%: great
#sum(prop_replaceable_map_realloc$replaceable_genus)/sum(prop_replaceable_map_realloc$reported_ind_tot)*100 # still 30%: great'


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
ext <- ext(min(prop_replaceable_map_realloc$new_lon,na.rm = T),
           max(prop_replaceable_map_realloc$new_lon,na.rm = T),
           min(prop_replaceable_map_realloc$new_lat,na.rm = T),
           max(prop_replaceable_map_realloc$new_lat,na.rm = T))

r_template_0.5 <- rast(ext, resolution=0.5, crs="EPSG:4326")
vir_colors <- rev(viridis(100))
my_colors <- c("white", vir_colors)

cells_w_vect_0.5_realloc <- vect(prop_replaceable_map_realloc, geom=c("new_lon","new_lat"),crs="EPSG:4326")

# species
cells_w_rast_0.5_realloc_sp <-  rasterize(cells_w_vect_0.5_realloc, r_template_0.5, field= "prop_rep_sp")
plot(cells_w_rast_0.5_realloc_sp, col=my_colors)

# genus
cells_w_rast_0.5_realloc_genus <-  rasterize(cells_w_vect_0.5_realloc, r_template_0.5, field= "prop_rep_genus")
plot(cells_w_rast_0.5_realloc_genus, col=my_colors)

#### 3. Replaceable proportion by other factors (after reallocation) ####
#### 3.1. Data download and conversion -- RUN ####
## EEZ 
EEZ <- st_read("/home/jacquemont/transversal-data/EEZ/eez_v12.shp")
# st_crs(EEZ) # WGS 84, EPSG 4326
template_rast <-  rast(EEZ, resolution = 0.5) 
EEZ_rast <- rasterize(EEZ,template_rast, field="ISO_SOV1")
eez_table_w <- terra::extract(EEZ_rast, cells_w_vect_0.5_realloc, 
                              weights = F, exact = F, xy=T)

## high seas
highseas_vect <- st_read("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/high_seas/high_seas.shp") %>%
    st_transform(4326) # reproject to WGS84 lon/lat

highseas_rast <- rasterize(vect(highseas_vect),template_rast, field=1,
                           background=NA)

highseas_table_w <- terra::extract(highseas_rast, cells_w_vect_0.5_realloc,
                              weights = F, exact = F, xy=T) %>%
  mutate(highseas = ifelse(is.na(layer), 0, 1))


## FAO
FAO_vect <- st_read("/home/jacquemont/transversal-data/FAO_Fishing_Areas/FAO_Major_Fishing_Areas.shp")
FAO_vect <- st_transform(FAO_vect, 4326) # reproject to WGS84 lon/lat
FAO_rast <- rasterize(FAO_vect,template_rast, field="F_CODE")
fao_table_w <- terra::extract(FAO_rast, cells_w_vect_0.5_realloc,
                              weights = F, exact = F, xy=T)

## bathymetry
bathymetry <- rast("/home/jacquemont/transversal-data/raw_bathy.tif")
bathy_table_w <- terra::extract(bathymetry, cells_w_vect_0.5_realloc,
                                weights = F, exact = F, xy=T)
## join
replaceable_map_info <- prop_replaceable_map_realloc %>%
  cbind(bathy_table_w %>% dplyr::select(bathymetry_classified3R),
        eez_table_w %>% dplyr::select(ISO_SOV1),
        fao_table_w %>% dplyr::select(F_CODE),
        highseas_table_w %>% dplyr::select(highseas))

#write.csv(replaceable_map_info, "/home/jacquemont/aquaculture_replacing_fisheries/results/1-Replaceability/fig2B_replaceable_gear_depth_basins_28May26.csv")

#### 3.2. Results by EEZ ####
replaceable_map_EEZ <- replaceable_map_info %>%
  group_by(ISO_SOV1) %>%
  summarize(reported_ind_tot=sum(reported_ind_tot),
            replaceable_sp=sum(replaceable_sp),
            replaceable_genus=sum(replaceable_genus)) %>%
  filter(!is.na(ISO_SOV1)) %>% #filters out cells falling outside EEZs
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100) %>%
  arrange(desc(reported_ind_tot)) %>%
  mutate(ISO_SOV1=factor(ISO_SOV1,levels=rev(ISO_SOV1)))

ggplot(replaceable_map_EEZ[0:20,])+
  geom_bar(stat="identity",aes(x=ISO_SOV1,y=reported_ind_tot),fill="tan",width=0.7)+
  geom_bar(stat="identity",aes(x=ISO_SOV1,y=replaceable_genus),fill="steelblue",width=0.7)+
  geom_bar(stat="identity",aes(x=ISO_SOV1,y=replaceable_sp),fill="lightblue2",width=0.7)+
  coord_flip()+
  theme_classic()+
  geom_text(aes(label=round(prop_rep_genus,0), x=ISO_SOV1, y=replaceable_genus),
            hjust = -0.5, vjust=0.5, #position above bar
            color="black", size=3)+
  labs(x="", y="catch (tons / year)")

#### ------- for high seas specifically ---------
replaceable_map_info <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/results/1-Replaceability/fig2B_replaceable_gear_depth_basins_28May26.csv")
replaceable_highseas <- replaceable_map_info %>%
  group_by(highseas) %>%
  summarize(reported_ind_tot=sum(reported_ind_tot),
            replaceable_sp=sum(replaceable_sp),
            replaceable_genus=sum(replaceable_genus)) %>%
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100)


#### 3.3. Results by bathymetry ####
#### 3.3.1. Bathymetry, all gear types ####
replaceable_map_info <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/results/1-Replaceability/fig2B_replaceable_gear_depth_basins_28May26.csv")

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
  group_by(loiczid,species_name) %>%
  summarize(reported_ind=sum(reported_ind)) %>% 
  mutate(species_name=str_replace_all(species_name, "_", " ")) %>%
  # modify species name mismatch
  mutate(species_name=case_when(species_name=="pagrus auratus"~"chrysophrys auratus",
                                species_name=="thyrsites atun"~"leionura atun",
                                TRUE ~ species_name)) %>%
  left_join(CL_FI_sp_2025, by=c("species_name"="scientific_name")) %>%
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

ggplot(replaceable_bathy_compo,aes(x=bathymetry_classified3R,y=reported_ind,label=initials)) +
  geom_bar(stat="identity",position="stack",fill="lightblue2",color="black",size=0.1,width=0.7) +
  geom_text(aes(label=ifelse(reported_ind > 30000, initials, "")),
            position = position_stack(vjust = 0.5),
            #hjust = 1, vjust=0.5, #position above bar
            color="black", size=2)+
  coord_flip()+
  theme_classic()+
  #scale_fill_viridis_d()+
  scale_x_discrete(position="top")+
  scale_y_reverse()

#### 3.3.2. Bathymetry, for benthic gear types ####

replaceable_map_info <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/results/1-Replaceability/fig2B_replaceable_gear_depth_basins_28May26.csv")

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
  inner_join(genus_farmed, by="genus") %>%
  group_by(loiczid) %>%
  summarize(replaceable_genus=sum(reported_ind)) 

## data prep for figure
benthic_replaceable <- benthic_tot %>%
  left_join(benthic_replaceable_genus, by="loiczid") %>%
  left_join(benthic_replaceable_sp, by="loiczid") %>%
  left_join(cell_realloc, by=c("loiczid"="cell")) %>%
  left_join(replaceable_map_info %>% dplyr::select(new_lat,new_lon,bathymetry_classified3R),
            by=c("new_lat","new_lon")) %>%
  # group all depths below -3500 together (join -11,000 and -6,000)
  mutate(bathymetry_classified3R=case_when(bathymetry_classified3R==-11000~ -6000,
                                             TRUE ~bathymetry_classified3R)) %>%
  group_by(bathymetry_classified3R) %>%
  summarize(reported_ind_tot=sum(reported_ind_tot,na.rm=T),
            replaceable_sp=sum(replaceable_sp,na.rm=T),
            replaceable_genus=sum(replaceable_genus,na.rm=T)) %>%
  filter(!is.na(bathymetry_classified3R)) %>% #filters out cells falling outside defined bathymetric zones
  mutate(prop_rep_sp=replaceable_sp/reported_ind_tot*100,
         prop_rep_genus=replaceable_genus/reported_ind_tot*100) %>%
  mutate(bathymetry_classified3R=factor(bathymetry_classified3R,
                                        levels=rev(c("-30","-60","-150","-300","-1000","-3500","-6000"))))

## figure
farmable_depth <- ggplot(benthic_replaceable)+
  geom_bar(stat="identity",aes(x=bathymetry_classified3R,y=reported_ind_tot/1000000),fill="tan",width=0.5)+
  geom_bar(stat="identity",aes(x=bathymetry_classified3R,y=replaceable_genus/1000000),fill="steelblue",width=0.5)+
  geom_bar(stat="identity",aes(x=bathymetry_classified3R,y=replaceable_sp/1000000),fill="lightblue2",width=0.5)+
  coord_flip()+
  theme_classic()+
  geom_text(aes(label=paste(round(prop_rep_sp,0),", ",round(prop_rep_genus,0),"%", sep=""),
                x=bathymetry_classified3R, y=max(reported_ind_tot/1000000)),
            hjust = 1.5, vjust=0.5, #position above bar
            color="black", size=3)+
  labs(x="", y=expression("Million tonnes year"^{ - 1}))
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

#### 3.4. Results by FAO region ####
fao_regions <- data.frame(
  code = as.character(c(18,21,27,31,34,37,41,47,48,51,57,58,61,67,71,77,81,87,88)),
  fao_region = c( "Arctic Sea","Northwest Atlantic","Northeast Atlantic", "Western Central Atlantic",
    "Eastern Central Atlantic", "Mediterranean and Black Sea","Southwest Atlantic",
    "Southeast Atlantic", "Antarctic Atlantic", "Western Indian Ocean",
    "Eastern Indian Ocean", "Antarctic Indian Ocean", "Northwest Pacific",
    "Northeast Pacific","Western Central Pacific", "Eastern Central Pacific",
    "Southwest Pacific","Southeast Pacific","Antarctic Pacific" ))

replaceable_map_info <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/results/1-Replaceability/fig2B_replaceable_gear_depth_basins_28May26.csv")

replaceable_map_FAO <- replaceable_map_info %>%
  filter(!is.na(F_CODE)) %>% #filters out cells falling outside of FAO regions
  mutate(F_CODE_major=sub("\\..*", "", as.character(F_CODE))) %>%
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
  geom_bar(stat="identity",aes(x=fao_region,y=reported_ind_tot/1000000),fill="tan",width=0.7)+
  geom_bar(stat="identity",aes(x=fao_region,y=replaceable_genus/1000000),fill="steelblue",width=0.7)+
  geom_bar(stat="identity",aes(x=fao_region,y=replaceable_sp/1000000),fill="lightblue2",width=0.7)+
  coord_flip()+
  theme_classic()+
  geom_text(aes(label=paste(round(prop_rep_sp,0),", ",round(prop_rep_genus,0),"%", sep=""),
                x=fao_region, y=max(reported_ind_tot/1000000)),
            hjust = 1.5, vjust=0.5, #position above bar
            color="black", size=3)+
  labs(x="", y=expression("Million tonnes year"^{ - 1}))
farmable_fao

#### 3.5. Results by gear type ####
w_gear_df <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_gear.csv") %>%
  janitor::clean_names() %>%
  distinct(f_gear_code,fleet_gear_name)

## total catch per pixel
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
  inner_join(genus_farmed, by="genus") %>%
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
  geom_bar(stat="identity",aes(x=fleet_gear_name,y=reported_ind_tot/1000000),fill="tan",width=0.7)+
  geom_bar(stat="identity",aes(x=fleet_gear_name,y=replaceable_genus/1000000),fill="steelblue",width=0.7)+
  geom_bar(stat="identity",aes(x=fleet_gear_name,y=replaceable_sp/1000000),fill="lightblue2",width=0.7)+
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

cells_2d <- vect(map_2d, geom=c("new_lon","new_lat"),crs="EPSG:4326")

# species
cells_2d_sp <-  rasterize(cells_2d, r_template_0.5, field= "color_sp")
plot(cells_2d_sp, col=twoDpalette)

# genus
cells_2d_genus <-  rasterize(cells_2d, r_template_0.5, field= "color_genus")
plot(cells_2d_genus, col=twoDpalette)


#### 5. Replaceable catch composition of different regions ####
catch_compo <- catch_disag_df %>%
  group_by(loiczid,species_name) %>%
  summarize(reported_ind=sum(reported_ind)/3) %>%
  left_join(prop_replaceable_map, by="loiczid")

# Antarctic
catch_compo1 <- catch_compo %>%
  filter(lon_centre> 20 & lon_centre< 60 & lat_centre> -50 & lat_centre< -40) %>%
  #filter(prop_rep_genus>60) %>%
  group_by(species_name) %>%
  summarize(reported_ind=sum(reported_ind))

# Gulf of California
catch_compo2 <- catch_compo %>%
  filter(lon_centre> -120 & lon_centre< -100 & lat_centre>15 & lat_centre<20) %>%
  filter(prop_rep_genus>60) %>%
  group_by(species_name) %>%
  summarize(reported_ind=sum(reported_ind))

# Indian Ocean
catch_compo3 <- catch_compo %>%
  filter(lon_centre> 50 & lon_centre< 65 & lat_centre>15 & lat_centre<20) %>%
  #filter(prop_rep_genus>60) %>%
  group_by(species_name) %>%
  summarize(reported_ind=sum(reported_ind))

# East Australia
catch_compo4 <- catch_compo %>%
  filter(lon_centre> 150 & lon_centre< 160 & lat_centre> -40 & lat_centre< -25) %>%
  filter(prop_rep_genus>60) %>%
  group_by(species_name) %>%
  summarize(reported_ind=sum(reported_ind))

# NW Pacific
catch_compo5 <- catch_compo %>%
  filter(lon_centre> -135 & lon_centre< -120 & lat_centre> 40 & lat_centre< 50) %>%
  #filter(prop_rep_genus>60) %>%
  group_by(species_name) %>%
  summarize(reported_ind=sum(reported_ind))

# NW Atlantic
catch_compo6 <- catch_compo %>%
  filter(lon_centre> -20 & lon_centre< 0 & lat_centre> 40 & lat_centre< 50) %>%
  filter(prop_rep_genus>60) %>%
  group_by(species_name) %>%
  summarize(reported_ind=sum(reported_ind))

