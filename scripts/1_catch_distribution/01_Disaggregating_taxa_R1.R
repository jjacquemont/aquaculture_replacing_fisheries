# Disaggregate Watson catch reported above species to species and cell.
#
# Revisions relative to 01_Disaggregating high taxonomic groups.qmd:
# 1. Each parent taxon is divided by its own cell richness
#    (sum of catch / n_spp), not by the richness of whichever parent is first.
# 2. AquaMaps ranges use the stated probability threshold of 0.50.
# 3. tx_high is built before any call that uses it.
# 4. The empty-overlap check uses nrow(df) > 0, not nrow(df > 0).
#
# Outputs go to new R1 folders so files written by the previous script
# are not skipped by file.exists().

proj_dir <- "/home/jacquemont/aquaculture_replacing_fisheries"
tx_catch_dir <- file.path(proj_dir, "data/generated-data/1-tidying-data/1_total_catch_by_tx_cell_R1")
spp_catch_dir <- file.path(proj_dir, "data/generated-data/1-tidying-data/2_total_catch_by_spp_cell_R1")
dir.create(tx_catch_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(spp_catch_dir, recursive = TRUE, showWarnings = FALSE)

library(oharac) ### remotes::install_github('oharac/oharac')
library(tidyverse)
library(dtplyr)
library(dplyr)
library(data.table)

source(file.path(proj_dir, "data/raw-data/disaggregation_Casey/common_fxns.R"))
source(file.path(proj_dir, "data/raw-data/disaggregation_Casey/stressor_fxns.R"))

#### 1. Taxa lists: Watson, WoRMS, AquaMaps, IUCN ####

am_spp_ids <- as_tibble(get_am_spp_info()) %>%
  filter(occur_cells >= 10) %>%
  dplyr::select(am_sid, sciname) %>%
  distinct()

iucn_spp_ids <- read_csv(file.path(proj_dir, "data/raw-data/disaggregation_Casey/iucn_spp/iucn_to_worms_match.csv")) %>%
  filter(mapped) %>%
  dplyr::select(iucn_sid, worms_name) %>%
  distinct()

worms_long <- assemble_worms(aspect = "long")

watson_worms_tx_df <- read_csv(file.path(proj_dir, "data/raw-data/disaggregation_Casey/_raw/worms_to_watson_lookup.csv")) %>%
  mutate(taxon_name = tolower(taxon_name))

# Higher groups to disaggregate. Built here so later checks can use it.
tx_high <- watson_worms_tx_df %>%
  filter(tax_level < 6) %>%
  distinct(taxonkey, .keep_all = TRUE)

watson_worms_spp_df <- watson_worms_tx_df %>%
  left_join(worms_long, by = c("worms_name" = "name")) %>%
  left_join(am_spp_ids, by = c("spp" = "sciname")) %>%
  left_join(iucn_spp_ids, by = c("spp" = "worms_name")) %>%
  mutate(spp = case_when(
    taxon_name == "ruditapes philippinarum" ~ "ruditapes philippinarum",
    TRUE ~ spp
  ))

# Species with a distribution map. AquaMaps is preferred when both sources exist.
watson_maps_spp_df <- watson_worms_spp_df %>%
  filter(!is.na(am_sid) | !is.na(iucn_sid)) %>%
  mutate(
    source = ifelse(!is.na(am_sid), "aquamaps", "iucn"),
    present = spp %in% watson_worms_tx_df$taxon_name
  )

#### 2. Catch, cells, gear ####

w_cell_df <- fread("/home/shares/aquaculture/input/Watson/v5.0/Codes_cells.csv") %>%
  janitor::clean_names()

w_taxa_raw_df <- fread("/home/shares/aquaculture/input/Watson/v5.0/Codes_taxa.csv") %>%
  janitor::clean_names()

w_gear_df <- fread("/home/shares/aquaculture/input/Watson/v5.0/Codes_gear.csv") %>%
  janitor::clean_names()
# Benthic gears: trap (f_gear_code = 4), dredge (5), trawl (6)

w_catch_df <- fread("/home/shares/aquaculture/input/Watson/v5.0/Catch2015_2019.csv") %>%
  janitor::clean_names() %>%
  mutate(benthic = f_gear_code %in% 4:6) %>%
  left_join(
    w_gear_df %>%
      dplyr::select(gear, fleet_gear_name, vb_desc) %>%
      distinct(),
    by = "gear"
  )

#------- Share of mapped industrial catch reported above species (taxonkey < 600000)------
# The file contains 2015-2017 only, so an annual average has the same proportion.
prop_by_level <- w_catch_df %>%
  mutate(taxon_level = as.integer(substr(as.character(taxonkey), 1, 1))) %>%
  group_by(taxon_level) %>%
  summarise(catch = sum(reported_ind, na.rm = TRUE)) %>%
  mutate(prop = catch / sum(catch))
prop_by_level

summary_catch_by_tx <- w_catch_df %>%
  filter(i_year == 2017) %>%
  group_by(taxonkey) %>%
  summarize(
    tot_ind = sum(reported_ind + iuuind),
    tot_nind = sum(reported_nind + iuunind),
    tot_catch = tot_ind + tot_nind,
    .groups = "drop"
  ) %>%
  mutate(level = floor(taxonkey / 1e5))

ggplot(summary_catch_by_tx, aes(x = level, y = tot_catch)) +
  geom_col()

#### 3. Match species to Watson size and habitat class ####

spp_traits <- read_csv(file.path(proj_dir, "data/raw-data/disaggregation_Casey/grouping_traits_post_imputation.csv")) %>%
  mutate(len = exp(log_l)) %>%
  dplyr::select(species, len, wcol)

watson_maps_spp_df <- watson_maps_spp_df %>%
  left_join(spp_traits, by = c("spp" = "species"))

big_spp <- spp_traits %>%
  filter(len > 30) %>%
  pull(species)

huge_spp <- spp_traits %>%
  filter(len >= 90) %>%
  pull(species)

small_taxa <- w_taxa_raw_df %>%
  filter(taxonkey < 500000, str_detect(descript, "<30 cm")) %>%
  pull(taxonkey)

mid_taxa <- w_taxa_raw_df %>%
  filter(taxonkey < 500000, str_detect(descript, "<90 cm")) %>%
  pull(taxonkey)

large_taxa <- w_taxa_raw_df %>%
  filter(taxonkey < 500000, str_detect(descript, ">=90 cm")) %>%
  pull(taxonkey)

watson_maps_spp_df <- watson_maps_spp_df %>%
  filter(!(taxonkey %in% small_taxa & spp %in% big_spp)) %>%
  filter(!(taxonkey %in% mid_taxa & spp %in% huge_spp)) %>%
  filter(!(taxonkey %in% large_taxa & !spp %in% huge_spp)) %>%
  filter(!(str_detect(descript, "demersal") & wcol == "pel" & taxonkey < 400000)) %>%
  filter(!(str_detect(descript, "pelagic") & wcol == "ben" & taxonkey < 400000)) %>%
  mutate(wcol = case_when(
    is.na(wcol) & descript %in% c("pelagic <30 cm", "shrimp", "cephalopods", "pelagic 30 - 90 cm") ~ "pel",
    is.na(wcol) & descript %in% c("demersal <30 cm", "lobsters crab", "demersal mollusc", "demersal 30 - 90 cm", "demersal >=90 cm") ~ "ben",
    is.na(wcol) & descript %in% c("reef-associated <30 cm", "reef-associated 30 - 90 cm") ~ "rf",
    is.na(wcol) & descript %in% c("benthopelagic 30 - 90 cm", "benthopelagic >=90 cm") ~ "bp",
    TRUE ~ wcol
  ))

#### 4. Higher-taxon maps ####

# Species richness of a taxon in each cell, split by water-column position.
map_tx_spp_rich <- function(spp_in_taxon, am_spp_cells, iucn_spp_cells) {
  am_sids_ben <- spp_in_taxon %>%
    filter(source == "aquamaps" & wcol != "pel") %>%
    pull(am_sid)
  am_sids_ben_restricted <- spp_in_taxon %>%
    filter(source == "aquamaps" & wcol != "pel" & present == TRUE) %>%
    pull(am_sid)
  am_sids_pel <- spp_in_taxon %>%
    filter(source == "aquamaps" & wcol != "ben") %>%
    pull(am_sid)
  am_sids_pel_restricted <- spp_in_taxon %>%
    filter(source == "aquamaps" & wcol != "ben" & present == TRUE) %>%
    pull(am_sid)

  iucn_sids_ben <- spp_in_taxon %>%
    filter(source == "iucn" & wcol != "pel") %>%
    pull(iucn_sid)
  iucn_sids_ben_restricted <- spp_in_taxon %>%
    filter(source == "iucn" & wcol != "pel" & present == TRUE) %>%
    pull(iucn_sid)
  iucn_sids_pel <- spp_in_taxon %>%
    filter(source == "iucn" & wcol != "ben") %>%
    pull(iucn_sid)
  iucn_sids_pel_restricted <- spp_in_taxon %>%
    filter(source == "iucn" & wcol != "ben" & present == TRUE) %>%
    pull(iucn_sid)

  am_tx_cells_ben <- am_spp_cells %>%
    filter(am_sid %in% am_sids_ben) %>%
    rename(id = am_sid) %>%
    mutate(wcol = "ben", restricted = "FALSE")
  am_tx_cells_pel <- am_spp_cells %>%
    filter(am_sid %in% am_sids_pel) %>%
    rename(id = am_sid) %>%
    mutate(wcol = "pel", restricted = "FALSE")
  am_tx_cells_ben_restricted <- am_spp_cells %>%
    filter(am_sid %in% am_sids_ben_restricted) %>%
    rename(id = am_sid) %>%
    mutate(wcol = "ben", restricted = "TRUE")
  am_tx_cells_pel_restricted <- am_spp_cells %>%
    filter(am_sid %in% am_sids_pel_restricted) %>%
    rename(id = am_sid) %>%
    mutate(wcol = "pel", restricted = "TRUE")

  iucn_tx_cells_ben <- iucn_spp_cells %>%
    filter(iucn_sid %in% iucn_sids_ben) %>%
    mutate(id = as.character(iucn_sid), wcol = "ben", restricted = "FALSE")
  iucn_tx_cells_ben_restricted <- iucn_spp_cells %>%
    filter(iucn_sid %in% iucn_sids_ben_restricted) %>%
    mutate(id = as.character(iucn_sid), wcol = "ben", restricted = "TRUE")
  iucn_tx_cells_pel <- iucn_spp_cells %>%
    filter(iucn_sid %in% iucn_sids_pel) %>%
    mutate(id = as.character(iucn_sid), wcol = "pel", restricted = "FALSE")
  iucn_tx_cells_pel_restricted <- iucn_spp_cells %>%
    filter(iucn_sid %in% iucn_sids_pel_restricted) %>%
    mutate(id = as.character(iucn_sid), wcol = "pel", restricted = "TRUE")

  tx_cell_sum <- am_tx_cells_ben %>%
    bind_rows(iucn_tx_cells_ben, iucn_tx_cells_pel, am_tx_cells_pel) %>%
    group_by(loiczid, wcol) %>%
    summarize(n_spp = n_distinct(id), .groups = "drop")

  tx_cell_sum_restricted <- am_tx_cells_ben_restricted %>%
    bind_rows(
      iucn_tx_cells_ben_restricted,
      iucn_tx_cells_pel_restricted,
      am_tx_cells_pel_restricted
    ) %>%
    group_by(loiczid, wcol) %>%
    summarize(n_spp_restricted = n_distinct(id), .groups = "drop")

  tx_cell_sum <- tx_cell_sum %>%
    left_join(tx_cell_sum_restricted, by = c("loiczid", "wcol"))

  if (nrow(tx_cell_sum) == 0) {
    message("  ... no species range found for ", paste(spp_in_taxon$am_sid, spp_in_taxon$iucn_sid, sep = ";", collapse = ";"), "!")
  }
  tx_cell_sum
}

map_tx_catch <- function(tx_id, catch_df) {
  tx_catch_sum <- catch_df %>%
    filter(taxonkey %in% tx_id) %>%
    group_by(cell, benthic, c_number, f_gear_code) %>%
    summarize(
      reported_ind = sum(reported_ind),
      iuuind = sum(iuuind),
      iuunind = sum(iuunind),
      reported_nind = sum(reported_nind),
      discards_ind = sum(discards_ind),
      discards_nind = sum(discards_nind),
      .groups = "drop"
    )

  if (nrow(tx_catch_sum) == 0) {
    message("  ... no observed catch for taxon ", tx_id, "!")
  }
  tx_catch_sum
}

process_higher_taxa <- function(i, tx_high) {
  tx_id <- tx_high$taxonkey[i]
  tx_nm <- tx_high$worms_name[i]
  tx_map_f <- file.path(tx_catch_dir, sprintf("tx_catch_%s_%s.csv", tx_id, tx_nm))

  if (!file.exists(tx_map_f)) {
    message("Processing ", basename(tx_map_f), "...")

    spp_in_taxon <- watson_maps_spp_df %>%
      filter(taxonkey == tx_id) %>%
      dplyr::select(am_sid, iucn_sid, source, spp, present, wcol) %>%
      distinct()

    tx_spp_rich <- map_tx_spp_rich(
      spp_in_taxon,
      am_spp_cells = am_spp_cells,
      iucn_spp_cells = iucn_spp_cells
    )
    tx_catch <- map_tx_catch(tx_id = tx_id, catch_df = w_catch_df)
    tx_catch_total <- sum(tx_catch$reported_ind)

    # Keep the matching water-column pair when one exists, so a cell that has
    # both a pelagic and a benthic richness row does not count the catch twice.
    tx_map_out <- inner_join(tx_spp_rich, tx_catch, by = c("loiczid" = "cell")) %>%
      group_by(loiczid) %>%
      mutate(has_valid = any((wcol == "pel" & benthic == FALSE) | (wcol == "ben" & benthic == TRUE))) %>%
      filter(if (any(has_valid)) {
        (wcol == "pel" & benthic == FALSE) | (wcol == "ben" & benthic == TRUE)
      } else {
        TRUE
      }) %>%
      ungroup()

    tx_map_total <- sum(tx_map_out$reported_ind)

    if (nrow(tx_map_out) == 0) {
      if (nrow(tx_spp_rich) > 0 & nrow(tx_catch) > 0) {
        message(
          "  ... no observed overlap of catch and species range for ", tx_id, ": ", tx_nm,
          "\n      this drops ", round(tx_catch_total, 2), " tonnes of catch..."
        )
      }
      tx_map_out <- data.frame(
        loiczid = -1, wcol = NA, n_spp = NA, n_spp_restricted = NA,
        benthic = NA, c_number = NA, f_gear_code = NA,
        reported_ind = 0, iuuind = 0, iuunind = 0, reported_nind = 0,
        discards_ind = 0, discards_nind = 0
      )
    }

    if (tx_map_total < tx_catch_total) {
      missing_cells <- left_join(tx_catch, tx_map_out, by = c("cell" = "loiczid")) %>%
        filter(is.na(n_spp))
      message(
        "  ... no observed overlap of catch and species range for ",
        length(unique(missing_cells$cell)), " cells",
        "\n      this drops ",
        round(sum(tx_catch$reported_ind) - sum(tx_map_out$reported_ind), 2),
        " tonnes of catch..."
      )
    }

    write_csv(tx_map_out, tx_map_f)
    rm(tx_map_out)
    gc()
  }
}

# AquaMaps probability of occurrence 0.50, as stated in the method.
# occurcells >= 10 is applied again inside get_am_spp_cells.
am_spp_cells <- get_am_spp_cells(occurcells_cut = 10, prob_cut = 0.50)
iucn_spp_cells <- data.table::fread("/home/jacquemont/transversal-data/files4species-maps/iucn_spp_hcaf.csv")

# Examples, now that tx_high exists. Each call passes that taxon's own table.
tuna <- tx_high %>% filter(worms_name == "thunnus")
process_higher_taxa(1, tuna)

salmon <- tx_high %>% filter(worms_name == "oncorhynchus")
process_higher_taxa(1, salmon)

asteroida <- tx_high %>% filter(taxonkey == 290010)
process_higher_taxa(1, asteroida)

actino <- tx_high %>% filter(taxonkey == 100039)
process_higher_taxa(1, actino)

parallel::mclapply(
  seq_len(nrow(tx_high)),
  mc.cores = 12,
  FUN = process_higher_taxa,
  tx_high = tx_high
)

# Reported industrial catch in the raw higher groups, and catch retained on the maps.
sum(w_catch_df$reported_ind[w_catch_df$taxonkey %in% tx_high$taxonkey])

catch_tx_maps <- list.files(tx_catch_dir, pattern = "^tx_catch_", full.names = TRUE)
catches_tx_combined <- catch_tx_maps %>%
  set_names(basename(.)) %>%
  map(read_csv, show_col_types = FALSE) %>%
  bind_rows(.id = "tx_file")
sum(catches_tx_combined$reported_ind, na.rm = TRUE)

#### 5. Species maps ####

# Parent taxon keys and names must stay paired. distinct() on both columns can
# leave two names for one key, and unique() on the key alone would then point
# the catch file of one parent at another parent's name.
build_spp_catch_map <- function(s_df, tx_ids, tx_nms, sp_position, sp_present, source = "aquamaps") {
  spp_ids <- tx_ids[tx_ids >= 600000]

  if (length(spp_ids) == 0) {
    message("  No species-level taxonkey found... proceeding to higher taxa")
    spp_catch <- data.frame(
      loiczid = -1, c_number = NA, f_gear_code = NA,
      reported_ind = 0, iuuind = 0, iuunind = 0, reported_nind = 0,
      discards_ind = 0, discards_nind = 0
    )
  } else {
    spp_catch <- map_tx_catch(tx_id = spp_ids, catch_df = w_catch_df) %>%
      rename(loiczid = cell) %>%
      dplyr::select(loiczid, benthic, c_number, f_gear_code, reported_ind, iuuind, iuunind, reported_nind, discards_ind, discards_nind)
    message("  Found ", sum(spp_catch$reported_ind), " tonnes from species-level catch")
  }

  hi_taxa <- tibble(taxonkey = tx_ids, worms_name = tx_nms) %>%
    filter(taxonkey < 600000)

  if (nrow(hi_taxa) > 0) {
    fs <- file.path(tx_catch_dir, sprintf("tx_catch_%s_%s.csv", hi_taxa$taxonkey, hi_taxa$worms_name))

    taxa_catch <- lapply(fs, read_csv, show_col_types = FALSE) %>%
      setNames(hi_taxa$taxonkey) %>%
      bind_rows(.id = "taxonkey") %>%
      mutate(
        restricted_cell = if_else(is.na(n_spp_restricted), "all_species", "Watson_species"),
        n_spp_restricted = if_else(is.na(n_spp_restricted), n_spp, n_spp_restricted)
      ) %>%
      # Divide each parent by its own richness before summing parents in the cell.
      group_by(loiczid, wcol, benthic, c_number, f_gear_code, restricted_cell) %>%
      summarize(
        reported_ind = sum(reported_ind / n_spp_restricted),
        iuuind = sum(iuuind / n_spp_restricted),
        iuunind = sum(iuunind / n_spp_restricted),
        reported_nind = sum(reported_nind / n_spp_restricted),
        discards_ind = sum(discards_ind / n_spp_restricted),
        discards_nind = sum(discards_nind / n_spp_restricted),
        .groups = "drop"
      )

    spp_ids_map <- s_df %>%
      dplyr::select(am_sid, iucn_sid, wcol, present) %>%
      mutate(source = source) %>%
      distinct()

    spp_map <- map_tx_spp_rich(
      spp_ids_map,
      am_spp_cells = am_spp_cells,
      iucn_spp_cells = iucn_spp_cells
    ) %>%
      dplyr::select(loiczid) %>%
      distinct()

    taxa_catch <- taxa_catch %>%
      inner_join(spp_map, by = "loiczid")

    if (sp_position == "ben") {
      taxa_catch <- taxa_catch %>% filter(benthic == TRUE)
    }
    if (sp_position == "pel") {
      taxa_catch <- taxa_catch %>% filter(benthic == FALSE)
    }
    if (sp_present == FALSE) {
      taxa_catch <- taxa_catch %>% filter(restricted_cell == "all_species")
    }
    message("  Found ", sum(taxa_catch$reported_ind), " tonnes from taxa-level catch after filtering all criteria")
  } else {
    taxa_catch <- data.frame(
      loiczid = -1, benthic = NA, c_number = NA, f_gear_code = NA,
      reported_ind = 0, iuuind = 0, iuunind = 0, reported_nind = 0,
      discards_ind = 0, discards_nind = 0
    )
  }

  taxa_catch %>%
    dplyr::select(loiczid, benthic, c_number, f_gear_code, reported_ind, iuuind, iuunind, reported_nind, discards_ind, discards_nind) %>%
    bind_rows(spp_catch) %>%
    group_by(loiczid, c_number, f_gear_code) %>%
    summarize(
      reported_ind = sum(reported_ind),
      iuuind = sum(iuuind),
      iuunind = sum(iuunind),
      reported_nind = sum(reported_nind),
      discards_ind = sum(discards_ind),
      discards_nind = sum(discards_nind),
      .groups = "drop"
    ) %>%
    filter(loiczid != -1)
}

process_species_catch <- function(s, spp_vec, spp_map_fstem, source = "aquamaps") {
  spp_map_f <- sprintf(spp_map_fstem, str_replace_all(s, " +", "_"))

  if (!file.exists(spp_map_f)) {
    i <- which(s == spp_vec)
    message("Processing species-total catch map for ", s, " (", i, " of ", length(spp_vec), ")")

    s_df <- watson_maps_spp_df %>%
      filter(spp == s)
    sp_position <- s_df$wcol[1]
    sp_present <- s_df$present[1]

    tx_keys_df <- s_df %>%
      dplyr::select(taxonkey, worms_name) %>%
      distinct(taxonkey, .keep_all = TRUE)

    catch_map <- build_spp_catch_map(
      s_df = s_df,
      tx_ids = tx_keys_df$taxonkey,
      tx_nms = tx_keys_df$worms_name,
      sp_position = sp_position,
      sp_present = sp_present,
      source = source
    )

    message(
      "  Found ", nrow(catch_map), " catch/presence cells for ", s,
      " totalling ", round(sum(catch_map$reported_ind, na.rm = TRUE), 2), " tonnes..."
    )

    if (nrow(catch_map) == 0) {
      catch_map <- data.frame(
        loiczid = -1, c_number = NA, f_gear_code = NA,
        reported_ind = 0, iuuind = 0, iuunind = 0, reported_nind = 0,
        discards_ind = 0, discards_nind = 0
      )
    }

    write_csv(catch_map, spp_map_f)
    rm(catch_map)
    gc()
  }
}

am_spp_vec <- read_csv(file.path(proj_dir, "data/raw-data/disaggregation_Casey/watson_maps_lookup.csv")) %>%
  filter(source == "aquamaps") %>%
  pull(spp) %>%
  unique() %>%
  sort()

am_spp_map_fstem <- file.path(spp_catch_dir, "am_spp_catch_%s.csv")

# Species checks. Existing files are left in place.
process_species_catch("zozymodes xanthoides", spp_vec = am_spp_vec, spp_map_fstem = am_spp_map_fstem, source = "aquamaps")
process_species_catch("oncorhynchus kisutch", spp_vec = am_spp_vec, spp_map_fstem = am_spp_map_fstem, source = "aquamaps")
process_species_catch("acanthistius brasilianus", spp_vec = am_spp_vec, spp_map_fstem = am_spp_map_fstem, source = "aquamaps")
process_species_catch("ruditapes philippinarum", spp_vec = am_spp_vec, spp_map_fstem = am_spp_map_fstem, source = "aquamaps")
process_species_catch("ruditapes decussatus", spp_vec = am_spp_vec, spp_map_fstem = am_spp_map_fstem, source = "aquamaps")

done_am <- list.files(spp_catch_dir, pattern = "^am_spp_catch_", full.names = FALSE)
done_am_spp <- done_am %>%
  str_remove("^am_spp_catch_") %>%
  str_remove("\\.csv$") %>%
  str_replace_all("_", " ")
am_spp_remaining <- am_spp_vec[!am_spp_vec %in% done_am_spp]

if (length(am_spp_remaining) > 0) {
  parallel::mclapply(
    am_spp_remaining,
    mc.cores = 12,
    FUN = process_species_catch,
    spp_vec = am_spp_vec,
    spp_map_fstem = am_spp_map_fstem,
    source = "aquamaps"
  )
}

iucn_spp_vec <- read_csv(file.path(proj_dir, "data/raw-data/disaggregation_Casey/watson_maps_lookup.csv")) %>%
  filter(!is.na(iucn_sid)) %>%
  pull(spp) %>%
  unique() %>%
  sort()

iucn_spp_map_fstem <- file.path(spp_catch_dir, "iucn_spp_catch_%s.csv")

done_iucn <- list.files(spp_catch_dir, pattern = "^iucn_spp_catch_", full.names = FALSE)
done_iucn_spp <- done_iucn %>%
  str_remove("^iucn_spp_catch_") %>%
  str_remove("\\.csv$") %>%
  str_replace_all("_", " ")
iucn_spp_remaining <- iucn_spp_vec[!iucn_spp_vec %in% done_iucn_spp]

if (length(iucn_spp_remaining) > 0) {
  parallel::mclapply(
    iucn_spp_remaining,
    mc.cores = 12,
    FUN = process_species_catch,
    spp_vec = iucn_spp_vec,
    spp_map_fstem = iucn_spp_map_fstem,
    source = "iucn"
  )
}

#### 6. Combine AquaMaps species maps ####
catch_maps <- list.files(spp_catch_dir, pattern = "^am_spp_catch_", full.names = TRUE)

species_names <- basename(catch_maps) %>%
  str_remove("^am_spp_catch_") %>%
  str_remove("\\.csv$")

catches_combined <- catch_maps %>%
  set_names(species_names) %>%
  map(read_csv, show_col_types = FALSE) %>%
  discard(~ nrow(.x) == 0) %>%
  bind_rows(.id = "species_name")

# Three-year total. Later scripts divide by 3 for the annual average.
sum(catches_combined$reported_ind, na.rm = TRUE)
sum(w_catch_df$reported_ind)

sum(catches_combined$reported_ind, na.rm = TRUE)/sum(w_catch_df$reported_ind) #91% of initial catches

#write_csv(catches_combined,
 # file.path(proj_dir, "data/generated-data/1-tidying-data/catches_disaggregated_R1.csv"))
