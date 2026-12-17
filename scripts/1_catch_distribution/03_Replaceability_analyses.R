library(viridis)
library(tidyverse)
library(ggpattern)
library(oharac)
library(terra)
library(sf)
library(patchwork)

# ------------ 0. Data download ------------
# ------------ 0.1 Mariculture data ------------
species_info <- read_csv("/home/jacquemont/transversal-data/FAO_production_2026/CL_FI_SPECIES_GROUPS.csv") %>%
  janitor::clean_names() %>%
  dplyr::select(species_alpha_3_code = x3a_code,
                common = name_en,
                species = scientific_name,
                major_group,
                isscaap = isscaap_group_en,
                yearbook = yearbook_group_en)

country <- read_csv("/home/jacquemont/transversal-data/FAO_production_2026/CL_FI_COUNTRY_GROUPS.csv") %>%
  janitor::clean_names() %>%
  dplyr::select(country_un_code = un_code,
                country = name_en,
                iso3 = iso3_code,
                continent = continent_group_en)

area <- read_csv("/home/jacquemont/transversal-data/FAO_production_2026/CL_FI_WATERAREA_GROUPS.csv") %>%
  janitor::clean_names() %>%
  dplyr::select(area_code = code,
                area = name_en,
                inland_marine = inland_marine_group_en)

source_det <- read_csv("/home/jacquemont/transversal-data/FAO_production_2026/CL_FI_PRODUCTION_SOURCE_DET.csv") %>%
  janitor::clean_names() %>%
  dplyr::select(production_source_det_code = code,
                production_source = name_en)

status <- read_csv("/home/jacquemont/transversal-data/FAO_production_2026/CL_FI_SYMBOL_SDMX.csv") %>%
  janitor::clean_names() %>%
  dplyr:: select(status = symbol,
                 status_name = name_en)

farmed_prod  <- read_csv("/home/jacquemont/transversal-data/FAO_production_2026/Global_production_quantity.csv") %>%
  janitor::clean_names() %>%
  left_join(species_info, by = "species_alpha_3_code") %>%
  left_join(country, by = "country_un_code") %>%
  left_join(area, by = "area_code") %>%
  left_join(source_det, by = "production_source_det_code") %>%
  left_join(status, by = "status") %>%
  
  # remove marine algae, keep marine areas, keep farming only
  filter(production_source_det_code %in% c("MARINE","BRACKISHWATER"),
         inland_marine=="Marine areas",
         major_group != "PLANTAE AQUATICAE", 
         measure == "Q_tlw",
         period>2019,
         value>0) %>%  
  mutate(genus = str_to_lower(word(coalesce(species, common), 1)))

write_csv(farmed_prod,"/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/R1_mariculture_prod_2019_24.csv")

# ------------ 0.2. Fishing catch ---------
## ------------ a - Watson catch dataset, before disaggregation ---------
### ------------ species info and cross-over tables ----------
# catch_df: original Watson dataset, from 2015 to 2017
w_country <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_country.csv") %>% 
  janitor::clean_names() 

w_gear_df <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_gear.csv") %>%
  janitor::clean_names() %>%
  distinct(f_gear_code,fleet_gear_name)

w_taxa_df <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Codes_taxa.csv") %>%
  janitor::clean_names() %>%
  mutate(taxonkey = as.character(taxonkey),
         taxon_name = str_to_lower(str_squish(taxon_name)),
         tax_level = as.integer(tax_level))

watson_worms_taxa <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/raw-data/disaggregation_Casey/_raw/worms_to_watson_lookup.csv") %>%
  mutate(worms_name = str_to_lower(str_squish(worms_name)),
         taxonkey = as.character(taxonkey)) %>%
  distinct(taxonkey, .keep_all = TRUE)

# species_info keeps FAO capitalization in `species`. Matching uses lowercase names.
# Names shared by more than one 3-alpha code are left unmatched so catch rows are not duplicated.
fao_lookup <- species_info %>%
  mutate(species_name = str_to_lower(str_squish(species))) %>%
  filter(!is.na(species_name), species_name != "") %>%
  distinct(species_name, species_alpha_3_code) %>%
  group_by(species_name) %>%
  filter(n_distinct(species_alpha_3_code) == 1) %>%
  ungroup() %>%
  distinct(species_name, x3a_code = species_alpha_3_code)

fao_names <- unique(str_to_lower(str_squish(species_info$species)))
watson_fao <- c(
  "thyrsites atun" = "leionura atun",
  "pagrus auratus" = "chrysophrys auratus",
  "limanda ferruginea" = "myzopsetta ferruginea",
  "panopea abrupta" = "panopea generosa",
  "pleuroncodes monodon" = "grimothea monodon",
  "leucoraja erinacea" = "leucoraja erinaceus",
  "cervimunida johni" = "grimothea johni",
  "zearaja nasuta" = "dipturus nasutus",
  "alectis alexandrinus" = "scyris alexandrina",
  "carangoides bajad" = "flavocaranx bajad",
  "oblada melanura" = "oblada melanurus",
  "deania calcea" = "deania calceus",
  "cheilodactylus variegatus" = "chirodactylus variegatus",
  "meuschenia scaber" = "meuschenia scabra",
  "ensis directus" = "ensis leei",
  "carangoides fulvoguttatus" = "turrum fulvoguttatum"
)

###--------- data table -----------
catch_df <- read_csv("/home/shares/aquaculture/input/Watson/v5.0/Catch2015_2019.csv") %>%
  janitor::clean_names() %>%
  mutate(taxonkey = as.character(taxonkey)) %>%
  left_join(w_taxa_df %>% dplyr::select(taxonkey, taxon_name, tax_level), by = "taxonkey") %>%
  left_join(watson_worms_taxa %>% dplyr::select(taxonkey, worms_name), by = "taxonkey") %>%
  mutate(species_name = case_when(
    tax_level < 6 ~ taxon_name,
    taxon_name %in% names(watson_fao) ~ unname(watson_fao[taxon_name]),
    taxon_name %in% fao_names ~ taxon_name,
    worms_name %in% fao_names ~ worms_name,
    TRUE ~ taxon_name))

sum(catch_df$reported_ind)/3
#sum(catch_df$reported_ind[catch_df$i_year==2017]) #77348225
#sum(catch_df$reported_ind[catch_df$i_year==2016]) #75679297
#sum(catch_df$reported_ind[catch_df$i_year==2015]) #76574286

# ------------ b - Watson catch dataset, after disaggregation ---------
# catch_disag_df: dataset with all catch disaggregated to the species level, from
  # "01_Disaggregating_taxa_R1.R".
  # Still data from 2015 to 2017

# table of equivalence to FAO species
# After that join, any row with x3a_code missing is a species that FAO does not list
## (from the disaggregation process)

fao_synonym <- c(
  "pagrus auratus"          = "chrysophrys auratus",
  "thyrsites atun"          = "leionura atun",
  "ammodytes hexapterus"    = "ammodytes personatus",
  "arius latiscutatus"      = "carlarius latiscutatus",
  "sciades sona"            = "hemiarius sona",
  "limanda ferruginea"      = "myzopsetta ferruginea",
  "pleuroncodes monodon"    = "grimothea monodon",
  "carangoides bajad"       = "flavocaranx bajad",
  "secutor insidiator"      = "deveximentum insidiator",
  "secutor ruconius"        = "deveximentum ruconius",
  "bathyraja parmifera"     = "arctoraja parmifera",
  "cervimunida johni"       = "grimothea johni",
  "raja velezi"             = "rostroraja velezi",
  "raja texana"             = "rostroraja texana",
  "raja equatorialis"       = "rostroraja equatorialis",
  "stegostoma fasciatum"    = "stegostoma tigrinum",
  "metasepia tullbergi"     = "ascarosepion tullbergi",
  "arca imbricata"          = "lamarcka imbricata",
  "arca ventricosa"         = "lamarcka ventricosa",
  "zearaja nasuta"          = "dipturus nasutus",
  "hemiramphus convexus"    = "oxyporhamphus convexus")

catch_disag_df <- read_csv(file.path("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/catches_disaggregated_R1.csv")) %>%
  filter(reported_ind != 0) %>%
  mutate(species_name = str_replace_all(species_name, "_", " "),
         species_name = recode(species_name, !!!fao_synonym)) %>%
  left_join(fao_lookup, by = "species_name")

sum(catch_disag_df$reported_ind)/3 # 70,374,819

# ------------ c - Catch after reallocation ---------
# cell realloc: allocation of Watson cells to locations identified by GFW as containing activities'
cell_realloc <- read_csv("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/catch_reallocated_0.5_Nov26_R1.csv") %>%
  distinct(lon_centre, lat_centre, new_lat, new_lon, cell)


#----------- 1. Farmed species -------------
species_farmed <- farmed_prod %>%
  group_by(species_alpha_3_code,genus,major_group,species,common) %>%
  # calculate how many years the species has been farmed
  mutate(n_years=n_distinct(period)) %>%
  ungroup() %>%
  group_by(species_alpha_3_code,genus,major_group,species,common,n_years) %>%
  summarise(farmed_5y_t=sum(value,na.rm=T),
            farmed_avg_t=sum(value,na.rm=T)/5,
            .groups = "drop") %>% # tonnes / year
  filter(farmed_5y_t>1)

## 319 taxa groups
unique(species_farmed$species)

## 158 taxa groups with over 1000 tonnes
unique(species_farmed %>% filter(farmed_5y_t>1000) %>% pull(species))

## 99 taxa groups with over 2900 tonnes avg and 5 years of production
unique(species_farmed %>% filter(farmed_avg_t>2900 & n_years>4) %>% pull(species))

#------------- 2. Overlap in fished and farmed species -------------
## ----------- 2.1. fished species -----------------
## fished species 
fished_species <- catch_disag_df %>%
  group_by(species_name,x3a_code) %>%
  # divide catches by 3 to average over 3 years of catch
  summarise(reported_ind=sum(reported_ind)/3) %>% 
  # keep only species with over 1 tonne of yearly catch
  filter(reported_ind>1)

sum(fished_species$reported_ind) #70,374,174

## fished species by country
fished_species_country <- catch_disag_df %>%
  group_by(c_number,species_name,x3a_code) %>%
  # divide catches by 3 to average over 3 years of catch
  summarise(reported_ind=sum(reported_ind)/3) %>% 
  # keep only species with over 1 ton of catch
  filter(reported_ind>1)

sum(fished_species_country$reported_ind) #70,369,278

## total fishery catch per country
country_tot_fished <- fished_species_country %>%
  group_by(c_number) %>%
  summarise(reported_ind=sum(reported_ind,na.rm=T))%>%
  left_join(w_country, by=c("c_number"="cnumber")) %>%
  arrange(desc(reported_ind)) %>%
  mutate(fao_name=case_when(fao_name=="China Main" ~ "China",
                            fao_name=="Russian Fed" ~ "Russia",
                            TRUE~fao_name))

## ----------- 2.2. Fished and farmed species - global - WRITTEN ####
### ---------- a - 1 tonne threshold ---------------
farmable_catch_1t <- fished_species %>%
  # inner join to only keep farmed species
  inner_join(species_farmed, by=c("x3a_code"="species_alpha_3_code"))%>%
  mutate(fished_t=reported_ind) %>%
  arrange(desc(fished_t)) %>%
  mutate(major_group=factor(major_group,
                            levels=rev(c("PISCES","MOLLUSCA","CRUSTACEA","INVERTEBRATA AQUATICA"))))
  
## nb of species both caught and fished
unique(farmable_catch_1t$species_name) # 165 total
unique(farmable_catch_1t$genus) # 118 total

## volume of farmable catch
sum(farmable_catch_1t$fished_t) # 8,961,297

## prop of total catch
sum(farmable_catch_1t$fished_t)/sum(fished_species$reported_ind)*100 # 12.7

## by major group
farmable_catch_1t  %>%
  group_by(major_group) %>%
  summarize(nb_species=n())

### ---------- b - 1000 tonne threshold ---------------
farmable_catch_1000t <- farmable_catch_1t %>%
  filter(farmed_5y_t>1000)

## nb of species both caught and fished
unique(farmable_catch_1000t$species_name) # 83 total

## volume of farmable catch
sum(farmable_catch_1000t$fished_t) # 6,005,476

## prop of total catch
sum(farmable_catch_1000t$fished_t)/sum(fished_species$reported_ind)*100 # 8.5

## by major group
farmable_catch_1000t %>%
  group_by(major_group) %>%
  summarize(nb_species=n())

### ---------- c - 2900 tonne threshold & 5 years ---------------
farmable_catch_2900t <- farmable_catch_1t %>%
  filter(farmed_avg_t>2900 & n_years>4)

## nb of species both caught and fished
unique(farmable_catch_2900t$species_name) # 56 total

## volume of farmable catch
sum(farmable_catch_2900t$fished_t) # 3,421,290

## prop of total catch
sum(farmable_catch_2900t$fished_t)/sum(fished_species$reported_ind)*100 # 4.9

## by major group
farmable_catch_2900t %>%
  group_by(major_group) %>%
  summarise(nb_species=n())

### ---------- by country -----------
## with low 1 tonne threshold
farmable_catch_species_country <- fished_species_country %>%
  inner_join(species_farmed %>% ungroup() %>% distinct(species_alpha_3_code),
             by=c("x3a_code"="species_alpha_3_code")) %>%
  group_by(c_number) %>%
  summarise(replaceable_catch=sum(reported_ind), .groups="drop") %>%
  left_join(country_tot_fished, by="c_number") %>%
  mutate(prop_replaceable=replaceable_catch/reported_ind*100,
         fao_name=factor(fao_name, levels=rev(country_tot_fished$fao_name))) %>%
  arrange(desc(reported_ind))

## with high 2900 tonne & 5 year threshold
## Species-level catch split by farming threshold, for the hatched Figure 1B bars.

farmable_catch_species_country_threshold <- fished_species_country %>%
  inner_join(species_farmed %>% ungroup() %>%
               distinct(species_alpha_3_code, farmed_avg_t, n_years),
             by=c("x3a_code"="species_alpha_3_code")) %>%
  mutate(farming=if_else(farmed_avg_t>2900 & n_years>4,
                         "Strongly established",
                         "Not strongly established"),
         farming=factor(farming, levels=rev(c("Strongly established","Not strongly established")))) %>%
  group_by(c_number, farming) %>%
  summarise(replaceable_catch=sum(reported_ind), .groups="drop") %>%
  left_join(country_tot_fished %>% dplyr::select(c_number, fao_name), by="c_number") %>%
  mutate(fao_name=factor(fao_name, levels=levels(farmable_catch_species_country$fao_name)))


# --------- 3. overlap in farmed and fished genera ------------
## Genera already farmed (>1 t). Later map and gear sections join on genus.
## A genus is strongly established when its combined production exceeds 2,900 t
## and its longest species record exceeds 5 years.
genus_farmed <- species_farmed %>% ungroup() %>%
  group_by(genus,major_group) %>%
  summarise(farmed_5y_t=sum(farmed_5y_t,na.rm=T),
            farmed_avg_t=sum(farmed_avg_t,na.rm=T),
            n_years=max(n_years), .groups="drop") %>%
  mutate(farming=if_else(farmed_avg_t>2900 & n_years>4,
                         "Strongly established",
                         "Not strongly established"),
         farming=factor(farming, levels=c("Strongly established","Not strongly established")))

genus_fished <- fished_species_country %>%
  mutate(genus=sub(" .*", "", species_name)) %>%
  group_by(c_number,genus) %>%
  summarise(reported_ind=sum(reported_ind,na.rm=T), .groups="drop")

### ---------- a - 1 tonne threshold ---------------
farmable_genus_1t <- genus_fished %>%
  group_by(genus) %>%
  summarise(fished_t=sum(reported_ind,na.rm=T)) %>%
  # inner join to only keep farmed species
  inner_join(genus_farmed, by=c("genus"))%>%
  arrange(desc(fished_t)) %>%
  mutate(major_group=factor(major_group,
                            levels=rev(c("PISCES","MOLLUSCA","CRUSTACEA","INVERTEBRATA AQUATICA"))))
  
## nb of species both caught and fished
unique(farmable_genus_1t$genus) # 118 total

## volume of farmable catch
sum(farmable_genus_1t$fished_t) # 20,581,763

## prop of total catch
sum(farmable_genus_1t$fished_t)/sum(fished_species$reported_ind)*100 # 29%

## by major group
farmable_genus_1t  %>%
  group_by(major_group) %>%
  summarize(nb_species=n())

### ---------- b - 1000 tonne threshold ---------------
farmable_genus_1000t <- farmable_genus_1t %>%
  filter(farmed_5y_t>1000)

## nb of species both caught and fished
unique(farmable_genus_1000t$genus) # 69 total

## volume of farmable catch
sum(farmable_genus_1000t$fished_t) # 18,305,442

## prop of total catch
sum(farmable_genus_1000t$fished_t)/sum(fished_species$reported_ind)*100 # 26

## by major group
farmable_genus_1000t %>%
  group_by(major_group) %>%
  summarize(nb_species=n())

### ---------- c - 2900 tonne threshold & 5 years ---------------
farmable_genus_2900t <- farmable_genus_1t %>%
  filter(farmed_avg_t>2900 & n_years>4)

## nb of species both caught and fished
unique(farmable_genus_2900t$genus) # 46 total

## volume of farmable catch
sum(farmable_genus_2900t$fished_t) # 13,654,660

## prop of total catch
sum(farmable_genus_2900t$fished_t)/sum(fished_species$reported_ind)*100 # 19%

## by major group
farmable_genus_2900t %>%
  group_by(major_group) %>%
  summarize(nb_species=n())


### ---------- by country ---------------
farmable_catch_genus_country <- genus_fished %>%
  inner_join(genus_farmed %>% distinct(genus), by="genus") %>%
  group_by(c_number) %>%
  summarise(replaceable_catch_genus=sum(reported_ind), .groups="drop") %>%
  left_join(country_tot_fished, by="c_number") %>%
  mutate(prop_replaceable_genus=replaceable_catch_genus/reported_ind*100,
         fao_name=factor(fao_name, levels=rev(country_tot_fished$fao_name))) %>%
  arrange(desc(reported_ind)) %>%
  left_join(farmable_catch_species_country %>%
              dplyr::select(replaceable_catch_sp=replaceable_catch,
                            prop_replaceable_sp=prop_replaceable,
                            fao_name), by="fao_name")

## Genus-level catch split by the same farming rule, using the genus totals above.
farmable_catch_genus_country_threshold <- genus_fished %>%
  inner_join(genus_farmed %>%
               group_by(genus) %>%
               summarise(farming=if_else(any(farming=="Strongly established"),
                                         "Strongly established",
                                         "Not strongly established"),
                         .groups="drop") %>%
               mutate(farming=factor(farming, levels=c("Strongly established",
                                                       "Not strongly established"))),
             by="genus") %>%
  group_by(c_number, farming) %>%
  summarise(replaceable_catch_genus=sum(reported_ind), .groups="drop") %>%
  left_join(country_tot_fished %>% dplyr::select(c_number, fao_name), by="c_number") %>%
  mutate(fao_name=factor(fao_name, levels=levels(farmable_catch_genus_country$fao_name)),
         farming=factor(farming, levels=rev(c("Strongly established","Not strongly established"))))

##-----------d. summary table ----------------
genus_catch_totals <- farmable_genus_1t %>%
  dplyr::select(genus,
         catch_genus_substitution_t = fished_t,
         genus_readiness = farming)

species_catch_in_genus <- farmable_catch_1t %>%
  group_by(genus) %>%
  summarise(catch_species_substitution_t = sum(fished_t), .groups = "drop")

overlap_table <- bind_rows(
  farmable_catch_1t %>%
    left_join(genus_catch_totals, by = "genus") %>%
    transmute(
      tax_level = "species",
      taxon = species_name,
      genus, major_group, common,
      mariculture_readiness = if_else(
        farmed_avg_t > 2900 & n_years > 4,
        "Strongly established", "Not strongly established"),
      catch_species_substitution_t = fished_t,
      catch_genus_substitution_t,
      farmed_avg_t, n_years),
  farmable_genus_1t %>%
    left_join(species_catch_in_genus, by = "genus") %>%
    transmute(
      tax_level = "genus",
      taxon = genus,
      genus, major_group,
      common = NA_character_,
      mariculture_readiness = as.character(farming),
      catch_species_substitution_t = coalesce(catch_species_substitution_t, 0),
      catch_genus_substitution_t = fished_t,
      farmed_avg_t, n_years)) %>%
  arrange(tax_level, desc(catch_genus_substitution_t),
          desc(catch_species_substitution_t))

sum(overlap_table$catch_species_substitution_t)

## 21 Mt of farmable catch at genus level, OK
sum(overlap_table %>% ungroup() %>% distinct (genus,catch_genus_substitution_t) %>% 
      pull(catch_genus_substitution_t)) / 10^6

# ---------- 4. figures --------------
## ------------- Figure 1C: species fished and farmed --------------------
## all species
farmable_species_graph <- farmable_catch_1t %>%
  ungroup() %>%
  mutate(common=case_when(common=="Coho(=Silver) salmon" ~ "Coho salmon",
                                   common=="Chum(=Keta=Dog) salmon" ~ "Chum salmon",
                                   common=="Sockeye(=Red) salmon" ~ "Sockeye salmon",
                                   common=="Pink(=Humpback) salmon" ~ "Pink salmon",
                                   TRUE ~ common),
    common=factor(common,levels=rev(unique(common)))) %>%
  pivot_longer(cols = c(fished_t, farmed_avg_t),
               names_to = "prod_type", values_to = "tonnes") %>%
  arrange(desc(common)) %>%
  mutate(prod_type=factor(prod_type,levels=c("farmed_avg_t","fished_t")))

## fish

farmable_fish_graph <- farmable_species_graph %>%
  ungroup() %>%
  filter(major_group=="PISCES")

farmable_fish_plot <- ggplot(farmable_fish_graph[0:20,],
                             aes(x=common,y=tonnes,fill=prod_type)) +
  geom_bar(stat="identity",position="dodge",width=0.6)+
  coord_flip()+
  scale_y_log10(
    labels = function(x) parse(text = paste0("10^", log10(x))))+
  theme_classic()+
  theme(legend.position = "none",
        axis.text = element_text(size = 11))+
  scale_fill_manual(values=c("tan","steelblue"))+
  labs(y="Tonnes",x="")
farmable_fish_plot

## crustacean
farmable_crust_graph <- farmable_species_graph %>%
  ungroup() %>%
  filter(major_group=="CRUSTACEA")

farmable_crust_plot <-ggplot(farmable_crust_graph[0:20,],
                                  aes(x=common,y=tonnes,fill=prod_type)) +
  geom_bar(stat="identity",position="dodge",width=0.6)+
  coord_flip()+
  scale_y_log10(
    labels = function(x) parse(text = paste0("10^", log10(x))))+
  theme_classic()+
  theme(legend.position = "none",
        axis.text = element_text(size = 11))+
  scale_fill_manual(values=c("tan","steelblue"))+
  labs(y="Tonnes",x="")
farmable_crust_plot

## mollusk
farmable_mollusc_graph <- farmable_species_graph %>%
  ungroup() %>%
  filter(major_group=="MOLLUSCA") %>%
  mutate(common=case_when(common=="Northern quahog(=Hard clam)" ~ "Hard clam",
                           TRUE ~ common),
         common=factor(common,levels=rev(unique(common))))

farmable_mollusc_plot <-ggplot(farmable_mollusc_graph[0:20,],
                               aes(x=common,y=tonnes,fill=prod_type)) +
  geom_bar(stat="identity",position="dodge",width=0.6)+
  coord_flip()+
  scale_y_log10(
    labels = function(x) parse(text = paste0("10^", log10(x))))+
  theme_classic()+
  theme(legend.position = "none",
        axis.text= element_text(size = 11))+
  scale_fill_manual(values=c("tan","steelblue"))+
  labs(y="Tonnes",x="")
farmable_mollusc_plot

fig1C <- farmable_fish_plot + farmable_crust_plot + farmable_mollusc_plot
fig1C

#ggsave(plot=fig1C,"/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/R1/fig1C_Nov26_R1.png",height=3.5,width=11.5, dpi=300)

## ------------- Figure 1A: number of species fished & farmed ---------------
### ------------ by country ----------
## Solid sub-bar: strongly established farming (>2,900 t and 5 years).
## Hatched sub-bar: other farmable species (>1 t farmed).
group_colours <- c("PISCES"="#01665e",
                   "INVERTEBRATA AQUATICA"="#dfc27d",
                   "MOLLUSCA"="#bf812d",
                   "CRUSTACEA"="#8c510a")

country_sp_farmable <- fished_species_country %>%
  inner_join(species_farmed, by=c("x3a_code"="species_alpha_3_code")) %>%
  distinct(c_number,species_name,major_group,farmed_avg_t,n_years) %>%
  mutate(farming=if_else(farmed_avg_t>2900 & n_years>4,
                         "Strongly established",
                         "Not strongly established"),
         farming=factor(farming, levels=rev(c("Strongly established","Not strongly established")))) %>%
  left_join(w_country, by=c("c_number"="cnumber")) %>%
  group_by(fao_name,major_group,farming) %>%
  summarise(nb_species=n(), .groups="drop") %>%
  mutate(fao_name=case_when(fao_name=="China Main" ~ "China",
                            fao_name=="Russian Fed" ~ "Russia",
                            TRUE~fao_name))

top_fao <- country_tot_fished %>%
  distinct(fao_name) %>%
  filter(fao_name %in% country_sp_farmable$fao_name) %>%
  slice_head(n=15) %>%
  pull(fao_name)

country_sp_farmable <- country_sp_farmable %>%
  group_by(major_group,fao_name) %>%
  summarise(nb_species=sum(nb_species)) %>%
  filter(fao_name %in% top_fao) %>%
  mutate(fao_name=factor(fao_name, levels=rev(top_fao)),
         major_group=factor(major_group, levels=levels(farmable_catch_1t$major_group)))

fig1A_countries <- ggplot(country_sp_farmable)+
  geom_col(aes(x=fao_name, y=nb_species, fill=major_group),
           position=position_stack(),colour="black", linewidth=0.1, width=0.6)+
           #              colour="black", linewidth=0.1, width=0.6,
  #geom_col(aes(x=fao_name, y=nb_species, fill=major_group, pattern=farming,
   #                    group=interaction(farming, major_group)),
    #               position=position_stack(), #reverse=TRUE),
     #              colour="black", linewidth=0.1, width=0.6,
      #             pattern_density=0.2, pattern_spacing=grid::unit(1.5, "pt"), pattern_angle=45,
       #            pattern_fill="grey15", pattern_colour=NA)+
  coord_flip()+
  scale_fill_manual(values=group_colours, name="Group")+
  coord_flip()+
  theme_classic()+
  theme(axis.text = element_text(size = 10))+
  labs(x="", y="Number of species")
fig1A_countries

ggsave(plot=fig1A_countries,"/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/R1/fig1A_countries_Nov26_R1.png",
       height=5,width=6, dpi=300)

# global taxa composition, by volume caught
ggplot(farmable_catch_1t %>%
         arrange(desc(fished_t)))+
  geom_bar(stat="identity",aes(x=1,y=fished_t,fill=major_group),width=0.6,
           color="black",linewidth=0.1)+
  scale_fill_manual(values = c("PISCES"="#01665e",
                               "INVERTEBRATA AQUATICA"="#dfc27d", "MOLLUSCA"="#bf812d","CRUSTACEA"="#8c510a"))+
  coord_flip()+
  theme_classic()+
  labs(x="", y="tonnes of wild caught") 

### ------------ globally ----------
fig1A_global_df <- farmable_catch_1t %>%
  mutate(farming=if_else(farmed_avg_t>2900 & n_years>4,
                         "Strongly established",
                         "Not strongly established"),
         farming=factor(farming, levels=rev(c("Strongly established","Not strongly established")))) %>%
  group_by(major_group,farming) %>%
  summarise(species_nb=n(), .groups="drop")

outline_df <- fig1A_global_df %>%
  group_by(major_group) %>%
  summarise(species_nb = sum(species_nb), .groups = "drop") %>%
  mutate(major_group = factor(major_group,
                              levels = levels(fig1A_global_df$major_group)))

fig1A_global <- ggplot(fig1A_global_df)+
  geom_col_pattern(aes(x=1, y=species_nb, fill=major_group, pattern=farming,
                       group=interaction(farming, major_group)),
                   position=position_stack(reverse=FALSE),
                   colour="black", linewidth=0, width=0.6,
                   pattern_density=0.4, pattern_spacing=grid::unit(3, "pt"), pattern_angle=45,
                   pattern_fill="grey15", pattern_colour=NA)+
  # just to set black outline between taxonomic groups
  geom_col(data=outline_df,aes(x=1, y=species_nb,fill=major_group),
    position = position_stack(reverse=FALSE), colour = "black",
    linewidth = 0.3, width = 0.6, alpha=0)+
  scale_fill_manual(values=group_colours, name="Group")+
  scale_pattern_manual(values=c("Strongly established"="stripe",
                                "Not strongly established"="none"),
                       name="Farming")+
  guides(fill=guide_legend(override.aes=list(pattern="none")),
         pattern=guide_legend(override.aes=list(fill="grey70")))+
  scale_x_continuous(breaks=NULL)+
  coord_flip()+
  theme_classic()+
  theme(legend.position = "none")+
  labs(x="", y="Number of species")
fig1A_global

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/R1/fig1A_global_Nov26_R1.png", 
       plot = fig1A_global,
       width = 4, height = 1.1, units = "in", dpi = 300)

## --------- Fig 1B - volume of farmable catches ------------
### -------- by country ---------
farmable_catch_genus_compo <- fished_species_country %>%
  mutate(genus=sub(" .*", "", species_name)) %>%
  inner_join(genus_farmed %>% distinct(genus), by="genus") %>%
  group_by(genus) %>%
  mutate(replaceable_catch_genus=sum(reported_ind)) %>%
  ungroup() %>%
  left_join(farmable_catch_1t %>% ungroup() %>% distinct(species_name, farmed_avg_t),
            by="species_name") %>%
  group_by(species_name,genus,replaceable_catch_genus,farmed_avg_t) %>%
  summarise(fished_t=sum(reported_ind), .groups="drop")

top_1b <- farmable_catch_species_country$fao_name[1:15]
top_genus_1b <- farmable_catch_genus_country$fao_name[1:15]

fig1B_country <- ggplot(farmable_catch_genus_country[1:15,])+
  geom_bar(stat="identity",aes(x=fao_name,y=reported_ind/10^6),fill="steelblue",width=0.75)+
  geom_col_pattern(data=farmable_catch_genus_country_threshold %>% filter(fao_name %in% top_genus_1b),
                   aes(x=fao_name, y=replaceable_catch_genus/10^6, pattern=farming),
                   fill="#FFDBE9",
                   position=position_stack(),
                   colour="black", linewidth=0, width=0.75,
                   pattern_density=0.2, pattern_spacing=grid::unit(1.5, "pt"),
                   pattern_angle=45, pattern_fill="grey15", pattern_colour=NA)+
  geom_col_pattern(data=farmable_catch_species_country_threshold %>% filter(fao_name %in% top_1b),
                   aes(x=fao_name, y=replaceable_catch/10^6, pattern=farming),
                   fill="#bf812d",
                   position=position_stack(),
                   colour="black", linewidth=0, width=0.75,
                   pattern_density=0.2, pattern_spacing=grid::unit(1.5, "pt"),
                   pattern_angle=45, pattern_fill="grey15", pattern_colour=NA)+
  scale_pattern_manual(values=c("Strongly established"="stripe",
                                "Not strongly established"="none"),
                       name="Farming")+
  guides(pattern=guide_legend(override.aes=list(fill="white",color="black")))+
  coord_flip(clip="off")+
  theme_classic()+
  theme(plot.margin = margin(5, 40, 5, 5),
        axis.text = element_text(size = 11),
        legend.position = "bottom")+
  geom_text(aes(label=paste(round(prop_replaceable_sp,0),"%, ",
                            round(prop_replaceable_genus,0),"%", sep=""),
                x=fao_name,y=reported_ind/10^6),
            hjust = -0.1, vjust=0.4,color="black", size=3)+
  labs(x="", y=expression("Million tonnes year"^{ - 1}))
fig1B_country

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/R1/Fig1B_country_Nov26_R1.png",
       plot = fig1B_country,height=5,width=4, dpi = 300)


## ---------- globally ------------
tot_capture <- sum(country_tot_fished$reported_ind)
tot_farmable_sp <- sum(farmable_catch_species_country$replaceable_catch)
tot_farmable_sp/tot_capture * 100

tot_farmable_genus <- sum(farmable_catch_genus_country$replaceable_catch_genus)
tot_farmable_genus/tot_capture * 100

fig1B_global_genus <- farmable_catch_genus_country_threshold %>%
  group_by(farming) %>%
  summarise(replaceable_catch_genus=sum(replaceable_catch_genus), .groups="drop") %>%
  mutate(farming=factor(farming, levels=rev(c("Strongly established","Not strongly established"))))

fig1B_global_sp <- farmable_catch_species_country_threshold %>%
  group_by(farming) %>%
  summarise(replaceable_catch=sum(replaceable_catch), .groups="drop")%>%
  mutate(farming=factor(farming, levels=rev(c("Strongly established","Not strongly established"))))

fig1B_global <- ggplot()+
  geom_bar(stat="identity",aes(x=0.8,y=tot_capture/10^6),fill="steelblue",width=0.6)+
  geom_col_pattern(data=fig1B_global_genus,
                   aes(x=0.75, y=replaceable_catch_genus/10^6,pattern=farming),
                   fill="#FFDBE9",
                   position=position_stack(),
                   colour="black", linewidth=0, width=0.5,
                   pattern_density=0.3, pattern_spacing=grid::unit(2, "pt"),
                   pattern_angle=45, pattern_fill="grey15", pattern_colour=NA)+
  geom_col_pattern(data=fig1B_global_sp,
                   aes(x=0.7, y=replaceable_catch/10^6, pattern=farming),
                   fill="#bf812d",
                   position=position_stack(),
                   colour="black", linewidth=0, width=0.4,
                   pattern_density=0.3, pattern_spacing=grid::unit(2, "pt"),
                   pattern_angle=45, pattern_fill="grey15", pattern_colour=NA)+
  scale_pattern_manual(values=c("Strongly established"="stripe",
                                "Not strongly established"="none"),
                       name="Farming")+
  coord_flip()+
  theme_classic()+
  theme(legend.position = "none")+
  labs(x="", y=expression("Million tonnes year"^{ - 1}))
fig1B_global

ggsave("/home/jacquemont/aquaculture_replacing_fisheries/graphs/manuscript_figures/R1/fig1B_global_Nov26_R1.png",
       plot = fig1B_global,
       width = 4, height = 1.1, units = "in", dpi = 300)

# ------------ 5. Write datasets for 05_spatial_distribution_replaceability.R ------------
# Saved here so the spatial script does not rebuild the FAO match or the farmed tables.
dir.create("/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data",
           recursive = TRUE, showWarnings = FALSE)

write_csv(species_farmed,
          "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/R1_species_farmed_1t.csv")
write_csv(genus_farmed,
          "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/R1_genus_farmed_1t.csv")
write_csv(catch_disag_df %>%
            dplyr::select(loiczid, c_number, f_gear_code, species_name, x3a_code, reported_ind),
          "/home/jacquemont/aquaculture_replacing_fisheries/data/generated-data/1-tidying-data/R1_catch_disag_fao.csv")
