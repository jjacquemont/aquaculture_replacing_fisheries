# Probability that mariculture pressures are lower than capture fisheries (R1).
#
# For each seafood x pressure (habitat, biomass, GHG), fit independent
# lognormal distribution to the fishing and farming intensity ranges, then compute
#   P(farming < fishing)
#
# Distributional assumptions
# --------------------------
# - mid  = mean of the lognormal: E[X] = exp(mu + sigma^2 / 2)
# - low  = 25th percentile (Q1)
# - high = 75th percentile (Q3)
# - sigma is calculated from the quartile ratio on the log scale:
#     log(Q3 / Q1) = 2 * qnorm(0.75) * sigma
# - mu is calculated from the mean constraint:
#     mu = log(mid) - sigma^2 / 2
# - fishing and farming draws are independent, so
#     P(A < F) = P(log A - log F < 0)
#              = pnorm(0, mean = mu_A - mu_F, sd = sqrt(sigma_A^2 + sigma_F^2))
#
# Totals match Fig 4A / 5_Summary_figures_R1.R:
# - habitat fishing: grid = reallocated, habitat = overall
# - habitat farming: farms + aquafeed + seeding (overall), sum of mid/low/high
# - biomass fishing: landed + bycatch
# - biomass farming: aquafeed + seeding
# - GHG: component = total
# Nutrients and land are omitted here (fishing intensity is absent / zero).
#
# Inputs:
#   results/4-fishing-pressures/pressure_per_tonne_R1.csv
# Outputs:
#   results/4-fishing-pressures/pressure_change_prob_lognormal_R1.csv
#   results/4-fishing-pressures/pressure_change_prob_lognormal_summary_R1.csv

library(tidyverse)

#-------------------- 0. Setup -------------------------------------------------
proj <- "/home/jacquemont/aquaculture_replacing_fisheries"
pressure_path <- file.path(proj, "results/4-fishing-pressures/pressure_per_tonne_R1.csv")
out_dir <- file.path(proj, "results/4-fishing-pressures")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

seafood_levels <- c("Tunas", "Marine fishes", "Salmonids", "Bivalves", "Crustaceans", "Shrimps")

# Only pressures with a positive fishing counterpart (comparable head-to-head).
pressure_levels <- c("habitat", "biomass", "ghg")

pressure_labels <- c(habitat = "Habitat disruption",
  biomass = "Biomass extraction",ghg = "GHG")

pressure_units <- c(habitat = "km2e per t",
  biomass = "t per t", ghg = "t CO2e per t")

# Phi^{-1}(0.75): half-width of the central 50% interval in standard-normal units.
z75 <- qnorm(0.75)

## load pressure summary table (same cleaning as fig4_R1.R)
pressure <- read_csv(pressure_path, show_col_types = FALSE) %>%
  mutate(seafood = factor(seafood, levels = seafood_levels),
    across(c(habitat, taxon, grid, component), as.character))

#-------------------- 1. Mid, High, Low for pressures ----------------
# One mid / low / high per seafood x production x pressure, after adding
# all components of a given pressure (farms, aquafeed, seeding, landed, bycatch, ...).

tot_pressure <- bind_rows(
  # Habitat fishing (reallocated forage grid only)
  pressure %>%
    filter(pressure == "habitat", production == "fishing",
           grid == "reallocated", habitat == "overall") %>%
    transmute(seafood, production, pressure = "habitat", mid, low, high),
  
  # Habitat farming: on-farm + aquafeed + seeding
  pressure %>%
    filter(
      (pressure == "habitat" & production == "farming" & habitat == "overall") |
        (pressure == "habitat_aquafeed" & habitat == "overall") |
        (pressure == "habitat_seeding" & habitat == "overall")) %>%
    group_by(seafood) %>%
    summarise(mid = sum(mid), low = sum(low), high = sum(high), .groups = "drop") %>%
    mutate(production = "farming", pressure = "habitat"),
  
  # Biomass fishing: targeted landings (1 row per seafood, no taxon split) + bycatch
  pressure %>%
    filter(pressure == "biomass", production == "fishing",
           (component == "landed" & is.na(taxon)) | component == "bycatch") %>%
    group_by(seafood) %>%
    summarise(mid = sum(mid), low = sum(low), high = sum(high), .groups = "drop") %>%
    mutate(production = "fishing", pressure = "biomass"),
  
  # Biomass farming: aquafeed forage + seeding/wild seed
  pressure %>%
    filter(pressure %in% c("biomass_aquafeed", "biomass_seeding")) %>%
    group_by(seafood) %>%
    summarise(mid = sum(mid), low = sum(low), high = sum(high), .groups = "drop") %>%
    mutate(production = "farming", pressure = "biomass"),
  
  # GHG totals already stored as component = total
  pressure %>%
    filter(pressure == "ghg", component == "total") %>%
    transmute(seafood, production, pressure = "ghg", mid, low, high)) %>%
  mutate(
    seafood = factor(as.character(seafood), levels = seafood_levels),
    production = factor(production, levels = c("fishing", "farming")),
    pressure = factor(pressure, levels = pressure_levels))

#-------------------- 2. Lognormal helpers ------------------------------------
# Fit X ~ Lognormal(mu, sigma) with:
#   E[X] = mid
#   Q1 = low, Q3 = high
#
# Returns NULL when mid/low/high are not strictly positive (lognormal support).

fit_lognormal_mean <- function(mid, low, high) {
  if (any(is.na(c(mid, low, high)))) return(NULL)
  if (mid <= 0 || low <= 0 || high <= 0) return(NULL)
  if (high < low) return(NULL)

  ## sigma from IQR on the log scale; degenerate when low == high
  sigma <- if (high == low) {
    0
  } else {
    log(high / low) / (2 * z75)
  }

  ## mean constraint: mid = exp(mu + sigma^2 / 2)
  mu <- log(mid) - sigma^2 / 2

  list(
    mu = mu,
    sigma = sigma,
    mean = mid,
    ## implied median under this parameterisation
    median = exp(mu),
    ## quartiles implied by (mu, sigma); useful to check consistency with data
    q1_implied = exp(mu - z75 * sigma),
    q3_implied = exp(mu + z75 * sigma),
    q1_data = low,
    q3_data = high)
}

## P(farming intensity < fishing intensity) for two independent lognormals
p_farm_better <- function(fit_fish, fit_farm) {
  if (is.null(fit_fish) || is.null(fit_farm)) return(NA_real_)

  mu_d <- fit_farm$mu - fit_fish$mu
  sd_d <- sqrt(fit_farm$sigma^2 + fit_fish$sigma^2)

  ## point masses: compare means directly
  if (sd_d == 0) {
    return(as.numeric(mu_d < 0) + 0.5 * (mu_d == 0))
  }

  pnorm(0, mean = mu_d, sd = sd_d)
}


#-------------------- 3. Fit + probability per seafood x pressure -------------
## pivot pressure table to wide format
wide_pressure <- tot_pressure %>%
  pivot_wider(
    names_from = production,
    values_from = c(mid, low, high)) %>%
  arrange(pressure, seafood)

prob_rows <- vector("list", nrow(wide_pressure))

for (i in seq_len(nrow(wide_pressure))) {
  r <- wide_pressure[i, ]

  fit_f <- fit_lognormal_mean(r$mid_fishing, r$low_fishing, r$high_fishing)
  fit_a <- fit_lognormal_mean(r$mid_farming, r$low_farming, r$high_farming)
  p_better <- p_farm_better(fit_f, fit_a)

  ## mid-only % change for reference (negative = farming lower)
  pct_mid <- (r$mid_farming - r$mid_fishing) / r$mid_fishing * 100

  prob_rows[[i]] <- tibble(
    seafood = r$seafood,
    pressure = r$pressure,
    pressure_lab = unname(pressure_labels[as.character(r$pressure)]),
    unit = unname(pressure_units[as.character(r$pressure)]),
    ## stored intensities
    fishing_mid = r$mid_fishing,
    fishing_low = r$low_fishing,
    fishing_high = r$high_fishing,
    farming_mid = r$mid_farming,
    farming_low = r$low_farming,
    farming_high = r$high_farming,
    ## lognormal parameters (mid = mean)
    fishing_mu = if (!is.null(fit_f)) fit_f$mu else NA_real_,
    fishing_sigma = if (!is.null(fit_f)) fit_f$sigma else NA_real_,
    fishing_median = if (!is.null(fit_f)) fit_f$median else NA_real_,
    farming_mu = if (!is.null(fit_a)) fit_a$mu else NA_real_,
    farming_sigma = if (!is.null(fit_a)) fit_a$sigma else NA_real_,
    farming_median = if (!is.null(fit_a)) fit_a$median else NA_real_,
    ## data quartile / implied quartile (1 = fully consistent lognormal)
    fishing_q1_ratio = if (!is.null(fit_f)) r$low_fishing / fit_f$q1_implied else NA_real_,
    fishing_q3_ratio = if (!is.null(fit_f)) r$high_fishing / fit_f$q3_implied else NA_real_,
    farming_q1_ratio = if (!is.null(fit_a)) r$low_farming / fit_a$q1_implied else NA_real_,
    farming_q3_ratio = if (!is.null(fit_a)) r$high_farming / fit_a$q3_implied else NA_real_,
    ## results
    pct_change_mid = pct_mid,
    P_farm_better = p_better,
    P_farm_worse = 1 - p_better)
}

prob_table <- bind_rows(prob_rows) %>%
  mutate(
    seafood = factor(seafood, levels = seafood_levels),
    pressure = factor(pressure, levels = pressure_levels)) %>%
  arrange(pressure, seafood)

#-------------------- 5. Summary across seafood groups ------------------------
# Mean P(better) and how many groups clear common probability thresholds.

prob_summary <- prob_table %>%
  group_by(pressure, pressure_lab, unit) %>%
  summarise(
    n_seafood = n(),
    mean_p_farm_better = mean(P_farm_better, na.rm = TRUE),
    median_p_farm_better = median(P_farm_better, na.rm = TRUE),
    n_p_0.5 = sum(P_farm_better > 0.5, na.rm = TRUE),
    n_p_gt_0.75 = sum(P_farm_better > 0.75, na.rm = TRUE),
    n_p_gt_0.95 = sum(P_farm_better > 0.95, na.rm = TRUE),
    mean_pct_change_mid = mean(pct_change_mid, na.rm = TRUE),
    .groups = "drop") %>%
  arrange(pressure)

#-------------------- 6. Write outputs ----------------------------------------
out_detail <- file.path(out_dir, "pressure_change_prob_lognormal_R1.csv")
out_summary <- file.path(out_dir, "pressure_change_prob_lognormal_summary_R1.csv")

write_csv(prob_table, out_detail)
write_csv(prob_summary, out_summary)

message("Wrote ", out_detail)
message("Wrote ", out_summary)



