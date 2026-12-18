# Probability that mariculture intensity is lower than capture fisheries (R1),
# treating pressure subcomponents as independent lognormals and combining
# them by Monte Carlo.
#
# Contrast with 6_pressure_change_prob_R1.R, which first sums mid / low / high
# across components (implicit positive correlation) and then fits one
# lognormal to the total. Here each component is fit on its own, independent
# draws are taken, and totals are the sums of those draws:
#   T_farm = sum_j A_j ,   T_fish = sum_k F_k
#   P(farm better) = mean( T_farm < T_fish ) over n_draw replicates
#
# Distributional assumptions (per component)
# ------------------------------------------
# - mid  = mean of the lognormal: E[X] = exp(mu + sigma^2 / 2)
# - low  = 25th percentile (Q1)
# - high = 75th percentile (Q3)
# - sigma from the quartile ratio on the log scale:
#     log(Q3 / Q1) = 2 * qnorm(0.75) * sigma
# - mu from the mean constraint:
#     mu = log(mid) - sigma^2 / 2
# - components with mid = low = high = 0 are treated as a point mass at 0
#   (common for absent aquafeed / seeding in some seafood groups)
# - components within a production system are independent of each other
# - fishing and farming draws are independent
#
# Components used:
# Habitat
#   fishing : overall (reallocated grid) — single stored total
#   farming : on-farm overall + aquafeed overall + seeding overall
# Biomass
#   fishing : landed (no taxon split) + bycatch
#   farming : aquafeed + seeding
# GHG
#   fishing : total (no farm / feed split in the fishing table)
#   farming : farms + aquafeed  (seeding GHG not estimated; left at 0)
#
# Inputs:
#   results/4-fishing-pressures/pressure_per_tonne_R1.csv
# Outputs:
#   results/4-fishing-pressures/pressure_change_prob_components_R1.csv
#   results/4-fishing-pressures/pressure_change_prob_components_summary_R1.csv
#   results/4-fishing-pressures/pressure_change_prob_components_fits_R1.csv
#   graphs/impacts/R1/summary/pressure_dens_*_components_R1.png
#     (one density figure per pressure: fishing vs farming totals)

library(tidyverse)

#-------------------- 0. Setup -------------------------------------------------
proj <- "/home/jacquemont/aquaculture_replacing_fisheries"
pressure_path <- file.path(proj, "results/4-fishing-pressures/pressure_per_tonne_R1.csv")
out_dir <- file.path(proj, "results/4-fishing-pressures")
fig_dir <- file.path(proj, "graphs/impacts/R1/summary")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

seafood_levels <- c(
  "Tunas", "Marine fishes", "Salmonids", "Bivalves", "Crustaceans", "Shrimps")
pressure_levels <- c("habitat", "biomass", "ghg")
pressure_labels <- c(
  habitat = "Habitat disruption",
  biomass = "Biomass extraction",
  ghg = "GHG")
pressure_units <- c(
  habitat = "km2e per t",
  biomass = "t per t",
  ghg = "t CO2e per t")

# Same palette as Fig 4A / substitution Fig1C.
production_colours <- c(fishing = "steelblue", farming = "#bf812d")

# Phi^{-1}(0.75): half-width of the central 50% interval in standard-normal units.
z75 <- qnorm(0.75)

## Monte Carlo settings
n_draw <- 1000L
set.seed(26) # reproducible draws across runs

## load pressure summary table
pressure <- read_csv(pressure_path, show_col_types = FALSE) %>%
  mutate(
    seafood = factor(seafood, levels = seafood_levels),
    across(c(habitat, taxon, grid, component), as.character))

#-------------------- 1. Component table --------------------------------------
# Long table: one row per seafood x pressure x production x subcomponent,
# with that subcomponent's mid / low / high (not yet summed).

components <- bind_rows(
  # Habitat fishing: one overall intensity (reallocated forage grid)
  pressure %>%
    filter(pressure == "habitat", production == "fishing",
           grid == "reallocated", habitat == "overall") %>%
    transmute(
      seafood, pressure = "habitat", production = "fishing",
      subcomponent = "total", mid, low, high),

  # Habitat farming: on-farm + aquafeed + seeding
  pressure %>%
    filter(pressure == "habitat", production == "farming",
           habitat == "overall") %>%
    transmute(
      seafood, pressure = "habitat", production = "farming",
      subcomponent = "farms", mid, low, high),
  pressure %>%
    filter(pressure == "habitat_aquafeed", habitat == "overall") %>%
    transmute(
      seafood, pressure = "habitat", production = "farming",
      subcomponent = "aquafeed", mid, low, high),
  pressure %>%
    filter(pressure == "habitat_seeding", habitat == "overall") %>%
    transmute(
      seafood, pressure = "habitat", production = "farming",
      subcomponent = "seeding", mid, low, high),

  # Biomass fishing: landed + bycatch
  pressure %>%
    filter(pressure == "biomass", production == "fishing",
           component == "landed", is.na(taxon)) %>%
    transmute(
      seafood, pressure = "biomass", production = "fishing",
      subcomponent = "landed", mid, low, high),
  pressure %>%
    filter(pressure == "biomass", production == "fishing",
           component == "bycatch") %>%
    transmute(
      seafood, pressure = "biomass", production = "fishing",
      subcomponent = "bycatch", mid, low, high),

  # Biomass farming: aquafeed + seeding
  pressure %>%
    filter(pressure == "biomass_aquafeed") %>%
    transmute(
      seafood, pressure = "biomass", production = "farming",
      subcomponent = "aquafeed", mid, low, high),
  pressure %>%
    filter(pressure == "biomass_seeding") %>%
    transmute(
      seafood, pressure = "biomass", production = "farming",
      subcomponent = "seeding", mid, low, high),

  # GHG fishing: stored as a single total
  pressure %>%
    filter(pressure == "ghg", production == "fishing",
           component == "total") %>%
    transmute(
      seafood, pressure = "ghg", production = "fishing",
      subcomponent = "total", mid, low, high),

  # GHG farming: farms + aquafeed
  pressure %>%
    filter(pressure == "ghg", production == "farming",
           component %in% c("farms", "aquafeed")) %>%
    transmute(
      seafood, pressure = "ghg", production = "farming",
      subcomponent = component, mid, low, high)) %>%
  mutate(
    seafood = factor(as.character(seafood), levels = seafood_levels),
    pressure = factor(pressure, levels = pressure_levels),
    production = factor(production, levels = c("fishing", "farming")))

#-------------------- 2. Lognormal fit + draw helpers -------------------------
# Fit X ~ Lognormal(mu, sigma) with E[X] = mid and Q1/Q3 = low/high.
# Returns a list; type = "zero" for absent components (always draw 0).

fit_lognormal_mean <- function(mid, low, high) {

  ## exact zeros: point mass at 0 (cannot put a lognormal on X = 0)
  if (mid == 0 && low == 0 && high == 0) {
    return(list(ok = TRUE, type = "zero", mu = NA_real_, sigma = 0, mean = 0))
  }
  
  ## when no ranges (for landed values for fisheries, high=low=mid=1)
  sigma <- if (high == low) 0 else log(high / low) / (2 * z75)
  mu <- log(mid) - sigma^2 / 2

  list(
    ok = TRUE,
    type = "lognormal",
    mu = mu,
    sigma = sigma,
    mean = mid,
    median = exp(mu),
    q1_implied = exp(mu - z75 * sigma),
    q3_implied = exp(mu + z75 * sigma))
}

## n independent draws from a fitted component
draw_component <- function(fit, n) {
  if (!isTRUE(fit$ok)) return(rep(NA_real_, n))
  if (fit$type == "zero") return(rep(0, n))
  if (fit$sigma == 0) return(rep(fit$mean, n)) # degenerate lognormal = point at mean
  rlnorm(n, meanlog = fit$mu, sdlog = fit$sigma)
}

#-------------------- 3. Fit every component ----------------------------------
fit_table <- components %>%
  rowwise() %>%
  mutate(fit = list(fit_lognormal_mean(mid, low, high))) %>%
  ungroup() %>%
  ## pull values from 'fit' object
  mutate(
    fit_ok = map_lgl(fit, \(f) isTRUE(f$ok)),
    fit_type = map_chr(fit, \(f) f$type),
    mu = map_dbl(fit, \(f) if (is.null(f$mu)) NA_real_ else f$mu),
    sigma = map_dbl(fit, \(f) if (is.null(f$sigma)) NA_real_ else f$sigma),
    median = map_dbl(fit, \(f) if (is.null(f$median)) NA_real_ else f$median))

#-------------------- 4. Monte Carlo draws ---------------
# For each seafood x pressure:
#   1. draw each fishing subcomponent n_draw times; sum -> T_fish
#   2. draw each farming subcomponent n_draw times; sum -> T_farm
#   3. P_farm_better = mean(T_farm < T_fish)

keys <- fit_table %>%
  distinct(seafood, pressure) %>%
  arrange(pressure, seafood)

prob_rows <- vector("list", nrow(keys))
## keep total draws for density plots (section 7)
draw_rows <- vector("list", nrow(keys))

for (i in seq_len(nrow(keys))) {
  key_seafood <- keys$seafood[i]
  key_pressure <- keys$pressure[i]

  fish_rows <- fit_table %>%
    filter(seafood == key_seafood, pressure == key_pressure,
           production == "fishing")
  farm_rows <- fit_table %>%
    filter(seafood == key_seafood, pressure == key_pressure,
           production == "farming")

  ## independent draws per subcomponent, then sum within production
  fish_draws <- map(fish_rows$fit, draw_component, n = n_draw) %>%
    reduce(`+`)
  farm_draws <- map(farm_rows$fit, draw_component, n = n_draw) %>%
    reduce(`+`)

  ## mid totals for a simple % change reference (sum of component mids)
  fish_mid <- sum(fish_rows$mid)
  farm_mid <- sum(farm_rows$mid)
  pct_mid <- (farm_mid - fish_mid) / fish_mid * 100

  p_better <- mean(farm_draws < fish_draws)
  ## ties are vanishingly rare with continuous draws; count as not-better
  p_worse <- mean(farm_draws > fish_draws)
  p_tie <- mean(farm_draws == fish_draws)

  prob_rows[[i]] <- tibble(
    seafood = key_seafood,
    pressure = key_pressure,
    pressure_lab = unname(pressure_labels[as.character(key_pressure)]),
    unit = unname(pressure_units[as.character(key_pressure)]),
    n_draw = n_draw,
    n_fish_components = nrow(fish_rows),
    n_farm_components = nrow(farm_rows),
    fishing_mid = fish_mid,
    farming_mid = farm_mid,
    ## Monte Carlo totals: summarise the drawn sum distributions
    fishing_draw_mean = mean(fish_draws),
    fishing_draw_q25 = quantile(fish_draws, 0.25, names = FALSE),
    fishing_draw_q75 = quantile(fish_draws, 0.75, names = FALSE),
    farming_draw_mean = mean(farm_draws),
    farming_draw_q25 = quantile(farm_draws, 0.25, names = FALSE),
    farming_draw_q75 = quantile(farm_draws, 0.75, names = FALSE),
    pct_change_mid = pct_mid,
    P_farm_better = p_better,
    P_farm_worse = p_worse,
    P_tie = p_tie)

  ## long draws for density curves (fishing vs farming totals)
  draw_rows[[i]] <- bind_rows(
    tibble(
      seafood = key_seafood, pressure = key_pressure,
      production = "fishing", draw = fish_draws),
    tibble(
      seafood = key_seafood, pressure = key_pressure,
      production = "farming", draw = farm_draws))
}

draw_long <- bind_rows(draw_rows) %>%
  mutate(
    seafood = factor(seafood, levels = seafood_levels),
    pressure = factor(pressure, levels = pressure_levels),
    production = factor(production, levels = c("fishing", "farming")))

prob_table <- bind_rows(prob_rows) %>%
  mutate(
    seafood = factor(seafood, levels = seafood_levels),
    pressure = factor(pressure, levels = pressure_levels)) %>%
  arrange(pressure, seafood)

#-------------------- 5. Summary across seafood groups ------------------------
prob_summary <- prob_table %>%
  group_by(pressure, pressure_lab, unit) %>%
  summarise(
    n_seafood = n(),
    n_draw = first(n_draw),
    mean_P_farm_better = mean(P_farm_better, na.rm = TRUE),
    median_P_farm_better = median(P_farm_better, na.rm = TRUE),
    n_P_gt_0.5 = sum(P_farm_better > 0.5, na.rm = TRUE),
    n_P_gt_0.75 = sum(P_farm_better > 0.75, na.rm = TRUE),
    n_P_gt_0.95 = sum(P_farm_better > 0.95, na.rm = TRUE),
    mean_pct_change_mid = mean(pct_change_mid, na.rm = TRUE),
    .groups = "drop") %>%
  arrange(pressure)

#-------------------- 6. Write outputs ----------------------------------------
## component-level fits (useful to inspect zeros / sigma)
fit_out <- fit_table %>%
  transmute(
    seafood, pressure, production, subcomponent,
    mid, low, high, fit_type, mu, sigma, median)

out_detail <- file.path(out_dir, "pressure_change_prob_components_R1.csv")
out_summary <- file.path(out_dir, "pressure_change_prob_components_summary_R1.csv")
out_fits <- file.path(out_dir, "pressure_change_prob_components_fits_R1.csv")

write_csv(prob_table, out_detail)
write_csv(prob_summary, out_summary)
write_csv(fit_out, out_fits)

#-------------------- 7. Density curves from Monte Carlo draws -----------------
# For each pressure: facet plot by seafood, overlay fishing vs farming densities of
# T = sum of independent component draws. 

## facet labels
facet_labs <- prob_table %>%
  transmute(seafood, pressure,
    strip = sprintf("%s\nP(farming lowers pressures) = %.2f",
      as.character(seafood), P_farm_better))

## per-facet x upper limit (98th percentile of combined draws)
x_lims <- draw_long %>%
  group_by(pressure, seafood) %>%
  summarise(xmax = as.numeric(quantile(draw, 0.98)), .groups = "drop") %>%
  mutate(xmax = ifelse(xmax <= 0, NA_real_, xmax * 1.05))

draw_plot <- draw_long %>%
  left_join(facet_labs, by = c("seafood", "pressure")) %>%
  left_join(x_lims, by = c("seafood", "pressure")) %>%
  ## drop rare tail draws outside the display window
  filter(is.na(xmax) | draw <= xmax) %>%
  mutate(
    pressure_lab = unname(pressure_labels[as.character(pressure)]),
    unit = unname(pressure_units[as.character(pressure)]))

for (pr in pressure_levels) {
  dat <- draw_plot %>% filter(pressure == pr)
  if (nrow(dat) == 0) next

  ## strip order follows seafood_levels for this pressure
  strip_levels <- facet_labs %>%
    filter(pressure == pr) %>%
    arrange(seafood) %>%
    pull(strip)

  dat <- dat %>%
    mutate(strip = factor(as.character(strip), levels = strip_levels))

  p_dens <- ggplot(dat, aes(x = draw, colour = production, fill = production)) +
    geom_density(alpha = 0.25, linewidth = 0.6, trim = TRUE) +
    scale_colour_manual(values = production_colours) +
    scale_fill_manual(values = production_colours) +
    facet_wrap(~ strip, scales = "free", nrow = 2) +
    theme_classic() +
    theme(
      strip.background = element_blank(),
      strip.text = element_text(size = 9, face = "bold"),
      legend.position = "bottom",
      legend.text = element_text(size = 11),
      plot.title = element_text(face = "bold", size = 12)) +
    labs(
      title = paste0(
        unname(pressure_labels[pr]),
        " — Monte Carlo totals (", n_draw, " draws)"),
      x = paste0("Intensity (", unname(pressure_units[pr]), ")"),
      y = "Density",
      colour = "",
      fill = "")
p_dens
  out_png <- file.path(fig_dir, paste0("pressure_dens_", pr, "_components_R1.png"))
  ggsave(out_png, p_dens, width = 11, height = 6.5, units = "in", dpi = 300)
}
