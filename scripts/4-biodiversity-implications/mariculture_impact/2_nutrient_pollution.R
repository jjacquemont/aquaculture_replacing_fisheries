library(data.table)
library(janitor)
library(tidyverse)
library(raster)
library(RColorBrewer)
library(furrr)
library(rnaturalearth)

# ----------------- 0. Data download ---------------------------

#------------------ 1. Nutrient discharge values --------------- 

' Values from Table 7C category "Salmon,  trout, smelts, in Bouwman et al., 2013:
Hindcasts and Future Projections of Global Inland and Coastal Nitrogen and Phosphorus Loads Due to Finfish Aquaculture'
salmon_N <- c(52,47,42,30,58,72,48,52,54,65,56,40,47,71,48,57,41,48,95,102,124)
salmon_P <- c(9,9,12,11,10,7.5,15.2,17,5,6,20,22,26)

tuna_N <- c(260,502)

other_fishes_N <- c(80,87,67,66,72,72,102,35,61,65,321,52,103,34,67,165,195,177,265)
other_fishes_P <- c(11,17,11,16)

# kg N and P removed per tonnes of shellfish harvested
# van der Schatte et al., 2020: A global review of the ecosystem services provided by bivalve aquaculture
# Table 11 in publication

bivalve_N <- c(-2.92,-6.66,-2.33,-4.17)
bivalve_P <- c(-0.29,-0.492,-0.453,-0.479)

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

bivalves_N_table <- tibble(N_discharge=bivalve_N) %>%
  summarize(mean=mean(N_discharge),
            q25 = quantile(N_discharge, 0.25, na.rm = TRUE),
            q75 = quantile(N_discharge, 0.75, na.rm = TRUE),
            median=quantile(N_discharge, 0.5, na.rm = TRUE),
            n=n()) %>%
  mutate(seafood="Bivalves",nutrient="N")

bivalves_P_table <- tibble(P_discharge=bivalve_P) %>%
  summarize(mean=mean(P_discharge),
            q25 = quantile(P_discharge, 0.25, na.rm = TRUE),
            q75 = quantile(P_discharge, 0.75, na.rm = TRUE),
            median=quantile(P_discharge, 0.5, na.rm = TRUE),
            n=n()) %>%
  mutate(seafood="Bivalves",nutrient="P")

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


# ---------- 2. Per-tonne nutrient pressure table ----------
# One row per seafood group for N, for P, and for N+P.
# mid is the group median. low and high are the bounds already calculated
# above (sample quartiles where a sample was available, published bounds otherwise).
# Negative bivalve values are net removal at harvest.

proj <- "/home/jacquemont/aquaculture_replacing_fisheries"
pressure_path <- file.path(proj, "results/4-fishing-pressures/pressure_per_tonne_R1.csv")
fig_dir <- file.path(proj, "graphs/impacts/R1")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

pressure_cols <- c(
  "pressure", "seafood", "production", "grid", "component", "habitat", "taxon",
  "unit", "mid", "low", "high")

nutrient_levels <- c("N", "P", "N+P")

nutrient_per_tonne <- bind_rows(
  N_discharge %>% transmute(
    seafood = as.character(seafood), component = "N",
    mid = median, low = q25, high = q75),
  P_discharge %>% transmute(
    seafood = as.character(seafood), component = "P",
    mid = median, low = q25, high = q75),
  tot_discharge %>% transmute(
    seafood = as.character(seafood), component = "N+P",
    mid = median, low = q25, high = q75)) %>%
  mutate(
    pressure = "nutrients",
    production = "farming",
    grid = NA_character_,
    habitat = NA_character_,
    taxon = NA_character_,
    unit = "kg per tonne",
    seafood = factor(seafood, levels = levels_mariculture),
    component = factor(component, levels = nutrient_levels)) %>%
  arrange(component, seafood)

if (file.exists(pressure_path)) {
  old <- read_csv(pressure_path, show_col_types = FALSE) %>%
    mutate(across(c(habitat, taxon), as.character))
  old <- anti_join(
    old,
    nutrient_per_tonne %>% distinct(pressure, production),
    by = c("pressure", "production"))
  pressure_out <- bind_rows(old, nutrient_per_tonne %>% dplyr::select(all_of(pressure_cols)))
} else {
  pressure_out <- nutrient_per_tonne %>% dplyr::select(all_of(pressure_cols))
}

write_csv(pressure_out, pressure_path)
message("Wrote ", pressure_path)

# The error bar on each stacked bar is the sum of the group bounds.
stack_error <- nutrient_per_tonne %>%
  group_by(component) %>%
  summarise(low = sum(low), high = sum(high), .groups = "drop")

# ---------- 3. Figures: stacked bars, and dots with ranges ----------
## --------- 3.1. Stacked barplot -------------
seafood_colours <- c(
  "Salmonids" = "#01665e", "Marine fishes" = "#c7eae5", "Tunas" = "#80cdc1",
  "Crustaceans" = "#dfc27d", "Bivalves" = "#bf812d", "Shrimps" = "#8c510a")

nutrient_stacked <- ggplot(nutrient_per_tonne, aes(x = mid, y = 1, fill = seafood)) +
  geom_bar(position = "stack", stat = "identity", color = "black",
           linewidth = 0.1, width = 0.6, orientation = "y") +
  geom_errorbar(
    data = stack_error,
    aes(xmin = low, xmax = high, y = 1),
    inherit.aes = FALSE, width = 0.15, linewidth = 0.3) +
  geom_vline(xintercept = 0, linewidth = 0.2) +
  facet_wrap(~ component, scales = "free_x", ncol = 1) +
  scale_fill_manual(values = seafood_colours) +
  theme_classic() +
  theme(
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.text.y = element_blank(),
    strip.background = element_blank()) +
  labs(x = "kg per tonne farmed", y = "", fill = "")
nutrient_stacked 

ggsave(
  file.path(fig_dir, "nutrient_stacked_per_tonne_R1.png"),
  nutrient_stacked, width = 6.5, height = 3, units = "in", dpi = 300)

## --------- 3.2. Dots and range -------------
nutrient_range <- ggplot(
  nutrient_per_tonne,
  aes(x = mid, xmin = low, xmax = high, y = seafood)) +
  geom_vline(xintercept = 0, linewidth = 0.2) +
  geom_pointrange() +
  facet_wrap(~ component, scales = "free_x", nrow = 1) +
  theme_classic() +
  theme(strip.background = element_blank()) +
  labs(x = "kg per tonne farmed", y = "")
nutrient_range

ggsave(
  file.path(fig_dir, "nutrient_range_per_tonne_R1.png"),
  nutrient_range, width = 9, height = 3.5, units = "in", dpi = 300)
