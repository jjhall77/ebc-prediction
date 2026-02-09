#==============================================================================
# 00_ebc_load.R
# EBC Holdout Concentration Analysis
# Purpose: Load 2020-2024 crime data, join CHI harm key, allocate to blocks,
#          rank blocks by felony outdoor CHI, select top 100/200/400.
#          Load 2025 holdout across broad crime categories.
#==============================================================================
#
# USAGE:
#   source("scripts/00_ebc_load.R")
#
# CHI TARGETING ALGORITHM:
#   Felony outdoor violent (KY 101, 105, 106) weighted by chi_harm_key
#   + Shootings (from shooting incident data)
#   + Shots fired (from ShotSpotter data)
#   Misd assault (344) is NOT in the targeting algorithm.
#
# HOLDOUT REPORTING CATEGORIES:
#   A. Targeting categories (outdoor felony + gun violence)
#   B. Broader check: misd assault (outdoor), all violent (indoor+outdoor),
#      all complaints
#
# OUTPUTS:
#   Training (2020-2024):
#     - block_matrix          : All blocks with crime counts + CHI
#     - eligible_blocks       : Blocks passing exclusions
#     - ranked_blocks         : Eligible blocks ranked by CHI outdoor
#     - top_100/top_200/top_400 : Top block sets
#   Holdout (2025):
#     - holdout_block_counts  : 2025 crime counts per block (all categories)
#     - holdout_totals        : 2025 citywide totals by category
#   Spatial:
#     - physical_blocks_sf    : Block geometries
#     - block_centroids_sf    : Block centroids
#   Infrastructure:
#     - allocate_crimes_to_blocks() : Weighted allocation function
#     - chi_harm_key          : CHI weight lookup
#
#==============================================================================

library(here)
library(tidyverse)
library(janitor)
library(sf)
library(lubridate)

cat("\n")
cat(strrep("=", 70), "\n")
cat("EBC HOLDOUT CONCENTRATION ANALYSIS - DATA LOAD\n")
cat(strrep("=", 70), "\n\n")

#==============================================================================
# PARAMETERS
#==============================================================================

# Training period: calendar years 2020-2024
TRAIN_START <- as.Date("2020-01-01")
TRAIN_END   <- as.Date("2024-12-31")
TRAIN_YEARS <- as.numeric(TRAIN_END - TRAIN_START) / 365.25

# Holdout period: calendar year 2025
HOLDOUT_START <- as.Date("2025-01-01")
HOLDOUT_END   <- as.Date("2025-12-31")

# Intersection proximity threshold (feet)
INTERSECTION_THRESHOLD <- 50

# Shooting / Shots Fired CHI weights - pulled from chi_harm_key in Section 2

# Target sample sizes
TARGET_NS <- c(100, 200, 400)

# --- Crime KY Codes ---
# CHI targeting: felony violent only
FELONY_VIOLENT_KY <- c(101, 105, 106)

# Broader reporting: all violent (felony + misd)
ALL_VIOLENT_KY <- c(101, 105, 106, 344)

# Outdoor location keywords
OUTSIDE_LOC_KEYWORDS <- c(
  "FRONT OF", "OPPOSITE OF", "OUTSIDE", "REAR OF",
  "STREET", "IN STREET", "SIDEWALK"
)

OUTSIDE_PREM_KEYWORDS <- c(
  "PARK", "STREET", "PUBLIC PLACE", "HIGHWAY",
  "BRIDGE", "SIDEWALK", "VACANT LOT",
  "PUBLIC HOUSING AREA", "OUTSIDE"
)

OUTSIDE_LOC_PATTERN  <- str_c(OUTSIDE_LOC_KEYWORDS, collapse = "|")
OUTSIDE_PREM_PATTERN <- str_c(OUTSIDE_PREM_KEYWORDS, collapse = "|")

# Crime labels for both targeting and reporting
CRIME_LABELS <- c(
  `101` = "Murder",
  `105` = "Robbery",
  `106` = "Felony Assault",
  `344` = "Misd Assault"
)

cat("PARAMETERS:\n")
cat("  Training period:  ", as.character(TRAIN_START), " to ",
    as.character(TRAIN_END), " (", round(TRAIN_YEARS, 1), " years)\n", sep = "")
cat("  Holdout period:   ", as.character(HOLDOUT_START), " to ",
    as.character(HOLDOUT_END), "\n", sep = "")
cat("  Target Ns:        ", paste(TARGET_NS, collapse = ", "), "\n", sep = "")
cat("  CHI targeting:    Felony outdoor (KY ", paste(FELONY_VIOLENT_KY, collapse = ", "),
    ") + shootings + shots fired\n", sep = "")
cat("  Broader check:    + Misd assault (344), indoor violent, all complaints\n")
cat("\n")

#==============================================================================
# SECTION 1: LOAD SPATIAL INFRASTRUCTURE
#==============================================================================

cat("LOADING SPATIAL INFRASTRUCTURE...\n")
cat(strrep("-", 40), "\n")

physical_blocks <- st_read(
  here("data", "physical_blocks.gpkg"), quiet = TRUE
) %>% st_transform(2263)
cat("  physical_blocks:", format(nrow(physical_blocks), big.mark = ","), "blocks\n")

physical_blocks_centroids <- physical_blocks %>% st_centroid()

intersection_nodes <- st_read(
  here("data", "intersection_nodes.gpkg"), quiet = TRUE
) %>% st_transform(2263)
cat("  intersection_nodes:", format(nrow(intersection_nodes), big.mark = ","), "nodes\n")

intersection_to_blocks <- readRDS(here("data", "intersection_to_blocks.rds"))
cat("  intersection_to_blocks:", format(nrow(intersection_to_blocks), big.mark = ","), "mappings\n")

nypp <- st_read(here("data", "nypp_25d"), quiet = TRUE) %>%
  st_transform(2263) %>%
  clean_names()
cat("  nypp:", nrow(nypp), "precincts\n")

nycha <- read_sf(here("data", "NYCHA_developments_public")) %>%
  clean_names() %>%
  st_set_crs(3857) %>%
  st_transform(2263) %>%
  filter(dwell_bldg > 3)
cat("  nycha (>3 buildings):", nrow(nycha), "developments\n")

#==============================================================================
# SECTION 2: LOAD CHI HARM KEY
#==============================================================================

cat("\nLOADING CHI HARM KEY...\n")
cat(strrep("-", 40), "\n")

chi_harm_key <- read_rds(here("data", "chi_harm_key.rds"))
cat("  chi_harm_key:", nrow(chi_harm_key), "entries\n")
cat("  Sources:", paste(unique(chi_harm_key$source), collapse = ", "), "\n")

# --- Extract shooting weight (source = "shooting") ---
SHOOTING_WEIGHT <- chi_harm_key %>%
  filter(source == "shooting") %>%
  pull(chi_weight) %>%
  unique()

stopifnot(length(SHOOTING_WEIGHT) == 1)
cat("  Shooting weight (from harm key):", format(SHOOTING_WEIGHT, big.mark = ","), "days\n")

# --- Extract shots fired weight (source = "shots_fired") ---
SHOTS_FIRED_WEIGHT <- chi_harm_key %>%
  filter(source == "shots_fired") %>%
  pull(chi_weight) %>%
  unique()

stopifnot(length(SHOTS_FIRED_WEIGHT) == 1)
cat("  Shots fired weight (from harm key):", format(SHOTS_FIRED_WEIGHT, big.mark = ","), "days\n")

# --- Build complaint-level lookup (arrest source only) ---
chi_weights_lookup <- chi_harm_key %>%
  filter(source == "arrest") %>%
  group_by(subcategory) %>%
  summarise(chi_weight = max(chi_weight), .groups = "drop")

cat("  Complaint subcategories (arrest source):", nrow(chi_weights_lookup), "\n")

#==============================================================================
# SECTION 3: LOAD COMPLAINT DATA
#==============================================================================

cat("\nLOADING COMPLAINT DATA...\n")
cat(strrep("-", 40), "\n")

complaints_current <- read_csv(
  here("data", "NYPD_Complaint_Data_Current_(Year_To_Date)_20251214.csv"),
  show_col_types = FALSE
) %>%
  clean_names() %>%
  mutate(housing_psa = as.character(housing_psa))

complaints_historic <- read_csv(
  here("data", "NYPD_Complaint_Data_Historic_20251214.csv"),
  show_col_types = FALSE
) %>%
  clean_names() %>%
  mutate(housing_psa = as.character(housing_psa))

complaints_all <- bind_rows(complaints_historic, complaints_current) %>%
  filter(!pd_cd %in% c(111, 113, 186)) %>%
  filter(!ofns_desc == "RAPE") %>%
  filter(jurisdiction_code != 1) %>%
  filter(!is.na(x_coord_cd), !is.na(y_coord_cd)) %>%
  filter(x_coord_cd != 0, y_coord_cd != 0) %>%
  mutate(
    date = mdy(rpt_dt),
    loc_of_occur_desc = str_to_upper(coalesce(loc_of_occur_desc, "")),
    prem_typ_desc     = str_to_upper(coalesce(prem_typ_desc, "")),
    is_outdoor = str_detect(loc_of_occur_desc, OUTSIDE_LOC_PATTERN) |
      str_detect(prem_typ_desc, OUTSIDE_PREM_PATTERN),
    is_violent = ky_cd %in% ALL_VIOLENT_KY,
    is_felony_violent = ky_cd %in% FELONY_VIOLENT_KY
  )

cat("  Total complaints loaded:", format(nrow(complaints_all), big.mark = ","), "\n")
rm(complaints_current, complaints_historic)

# -------------------------------------------------------------------------
# 3A: FELONY OUTDOOR VIOLENT (for CHI targeting)
# -------------------------------------------------------------------------

felony_outdoor_all <- complaints_all %>%
  filter(is_felony_violent, is_outdoor)

cat("  Felony outdoor violent (all years):", format(nrow(felony_outdoor_all), big.mark = ","), "\n")

# --- Join CHI weights ---
felony_outdoor_all <- felony_outdoor_all %>%
  left_join(chi_weights_lookup, by = c("pd_desc" = "subcategory"))

# Diagnostic: match rate
n_matched   <- sum(!is.na(felony_outdoor_all$chi_weight))
n_unmatched <- sum(is.na(felony_outdoor_all$chi_weight))
match_pct   <- round(100 * n_matched / nrow(felony_outdoor_all), 1)

cat("\n  CHI weight match diagnostic (felony outdoor):\n")
cat("    Matched:  ", format(n_matched, big.mark = ","),
    " (", match_pct, "%)\n", sep = "")
cat("    Unmatched:", format(n_unmatched, big.mark = ","),
    " (", round(100 - match_pct, 1), "%)\n", sep = "")

if (n_unmatched > 0) {
  cat("\n  Top unmatched pd_desc values:\n")
  felony_outdoor_all %>%
    filter(is.na(chi_weight)) %>%
    count(ky_cd, ofns_desc, pd_desc, sort = TRUE) %>%
    head(15) %>%
    print()
  
  # --- Fallback: n-weighted mean by category from harm key ---
  category_fallbacks <- chi_harm_key %>%
    filter(source == "arrest") %>%
    group_by(category) %>%
    summarise(
      fallback_weight = round(weighted.mean(chi_weight, w = n)),
      n_subcats = n(),
      total_n = sum(n),
      .groups = "drop"
    )
  
  ky_to_category_pattern <- c(
    `101` = "MURDER",
    `105` = "ROBBERY",
    `106` = "FELONY ASSAULT"
  )
  
  cat("\n  Applying category-level fallback weights for unmatched pd_desc:\n")
  for (ky in FELONY_VIOLENT_KY) {
    pattern <- ky_to_category_pattern[as.character(ky)]
    fb <- category_fallbacks %>% filter(str_starts(category, pattern))
    if (nrow(fb) > 1) {
      cat("    WARNING: pattern '", pattern, "' matched ", nrow(fb),
          " categories, using first\n", sep = "")
      fb <- fb %>% slice(1)
    }
    if (nrow(fb) == 1) {
      n_fix <- sum(is.na(felony_outdoor_all$chi_weight) & felony_outdoor_all$ky_cd == ky)
      if (n_fix > 0) {
        cat("    ky_cd ", ky, " (", fb$category, "): ",
            format(n_fix, big.mark = ","), " records -> fallback weight = ",
            format(fb$fallback_weight, big.mark = ","),
            " days (n-weighted mean of ", fb$n_subcats, " subcategories)\n", sep = "")
        felony_outdoor_all <- felony_outdoor_all %>%
          mutate(chi_weight = if_else(
            is.na(chi_weight) & ky_cd == ky,
            as.integer(fb$fallback_weight),
            chi_weight
          ))
      }
    }
  }
  
  n_still_unmatched <- sum(is.na(felony_outdoor_all$chi_weight))
  if (n_still_unmatched > 0) {
    cat("    Remaining unmatched:", n_still_unmatched, "-> assigned weight = 0\n")
  }
}

felony_outdoor_all <- felony_outdoor_all %>%
  mutate(chi_weight = replace_na(chi_weight, 0))

cat("\n  Final CHI weight coverage: ",
    sum(felony_outdoor_all$chi_weight > 0), " of ",
    nrow(felony_outdoor_all), " records have nonzero weight (",
    round(100 * mean(felony_outdoor_all$chi_weight > 0), 1), "%)\n", sep = "")

# Split training / holdout
felony_outdoor_train <- felony_outdoor_all %>%
  filter(date >= TRAIN_START & date <= TRAIN_END) %>%
  st_as_sf(coords = c("x_coord_cd", "y_coord_cd"), crs = 2263, remove = FALSE)

felony_outdoor_holdout <- felony_outdoor_all %>%
  filter(date >= HOLDOUT_START & date <= HOLDOUT_END) %>%
  st_as_sf(coords = c("x_coord_cd", "y_coord_cd"), crs = 2263, remove = FALSE)

cat("\n  Felony outdoor training (2020-2024):", format(nrow(felony_outdoor_train), big.mark = ","), "\n")
cat("  Felony outdoor holdout (2025):      ", format(nrow(felony_outdoor_holdout), big.mark = ","), "\n")

rm(felony_outdoor_all)

# -------------------------------------------------------------------------
# 3B: BROADER CRIME CATEGORIES (for holdout assumption checking)
# -------------------------------------------------------------------------

cat("\n  Building broader crime subsets for holdout checking...\n")

# Misd assault outdoor
misd_assault_outdoor_all <- complaints_all %>%
  filter(ky_cd == 344, is_outdoor)

# All violent outdoor (felony + misd)
all_violent_outdoor_all <- complaints_all %>%
  filter(is_violent, is_outdoor)

# All violent total (indoor + outdoor)
all_violent_total_all <- complaints_all %>%
  filter(is_violent)

# Split each to holdout
misd_outdoor_holdout <- misd_assault_outdoor_all %>%
  filter(date >= HOLDOUT_START & date <= HOLDOUT_END) %>%
  st_as_sf(coords = c("x_coord_cd", "y_coord_cd"), crs = 2263, remove = FALSE)

all_violent_outdoor_holdout <- all_violent_outdoor_all %>%
  filter(date >= HOLDOUT_START & date <= HOLDOUT_END) %>%
  st_as_sf(coords = c("x_coord_cd", "y_coord_cd"), crs = 2263, remove = FALSE)

all_violent_total_holdout <- all_violent_total_all %>%
  filter(date >= HOLDOUT_START & date <= HOLDOUT_END) %>%
  st_as_sf(coords = c("x_coord_cd", "y_coord_cd"), crs = 2263, remove = FALSE)

all_complaints_holdout <- complaints_all %>%
  filter(date >= HOLDOUT_START & date <= HOLDOUT_END) %>%
  st_as_sf(coords = c("x_coord_cd", "y_coord_cd"), crs = 2263, remove = FALSE)

cat("    Misd assault outdoor holdout: ", format(nrow(misd_outdoor_holdout), big.mark = ","), "\n")
cat("    All violent outdoor holdout:  ", format(nrow(all_violent_outdoor_holdout), big.mark = ","), "\n")
cat("    All violent total holdout:    ", format(nrow(all_violent_total_holdout), big.mark = ","), "\n")
cat("    All complaints holdout:       ", format(nrow(all_complaints_holdout), big.mark = ","), "\n")

rm(misd_assault_outdoor_all, all_violent_outdoor_all, all_violent_total_all)

#==============================================================================
# SECTION 4: LOAD SHOOTING DATA
#==============================================================================

cat("\nLOADING SHOOTING DATA...\n")
cat(strrep("-", 40), "\n")

shootings_historic <- read_csv(
  here("data", "NYPD_Shooting_Incident_Data_(Historic)_20251215.csv"),
  show_col_types = FALSE
) %>%
  clean_names() %>%
  mutate(statistical_murder_flag = as.character(statistical_murder_flag))

shootings_current <- read_csv(
  here("data", "NYPD_Shooting_Incident_Data_(Year_To_Date)_20251215.csv"),
  show_col_types = FALSE
) %>%
  clean_names()

shootings_all <- bind_rows(shootings_historic, shootings_current) %>%
  filter(!is.na(x_coord_cd), !is.na(y_coord_cd)) %>%
  mutate(date = mdy(occur_date))

shootings_train <- shootings_all %>%
  filter(date >= TRAIN_START & date <= TRAIN_END) %>%
  st_as_sf(coords = c("x_coord_cd", "y_coord_cd"), crs = 2263, remove = FALSE)

shootings_holdout <- shootings_all %>%
  filter(date >= HOLDOUT_START & date <= HOLDOUT_END) %>%
  st_as_sf(coords = c("x_coord_cd", "y_coord_cd"), crs = 2263, remove = FALSE)

cat("  Shootings training (2020-2024):", format(nrow(shootings_train), big.mark = ","), "\n")
cat("  Shootings holdout (2025):      ", format(nrow(shootings_holdout), big.mark = ","), "\n")
rm(shootings_historic, shootings_current, shootings_all)

#==============================================================================
# SECTION 5: LOAD SHOTS FIRED DATA
#==============================================================================

cat("\nLOADING SHOTS FIRED DATA...\n")
cat(strrep("-", 40), "\n")

shots_fired_since_2017 <- read_csv(
  here("data", "sf_since_2017.csv"), show_col_types = FALSE
) %>% clean_names()

shots_fired_new <- read_csv(
  here("data", "shots_fired_new.csv"), show_col_types = FALSE
) %>%
  clean_names() %>%
  mutate(date = mdy(rec_create_dt))

cutoff_date <- min(shots_fired_new$date, na.rm = TRUE)

sf_2017_std <- shots_fired_since_2017 %>%
  mutate(date = mdy(rpt_dt)) %>%
  filter(date < cutoff_date) %>%
  transmute(
    source = "shots_fired_since_2017",
    cmplnt_key = cmplnt_key,
    date   = as.Date(date),
    pct    = as.integer(pct),
    x = as.numeric(x_coord_cd),
    y = as.numeric(y_coord_cd)
  ) %>%
  distinct(cmplnt_key, .keep_all = TRUE)

sf_new_std <- shots_fired_new %>%
  filter(date >= cutoff_date) %>%
  transmute(
    source = "shots_fired_new",
    cmplnt_key = cmplnt_key,
    date   = as.Date(date),
    pct    = as.integer(cmplnt_pct_cd),
    x = as.numeric(x_coordinate_code),
    y = as.numeric(y_coordinate_code)
  ) %>%
  distinct(cmplnt_key, .keep_all = TRUE)

shots_fired_combined <- bind_rows(sf_2017_std, sf_new_std) %>%
  distinct(cmplnt_key, .keep_all = TRUE) %>%
  filter(!is.na(x), !is.na(y))

shots_fired_train <- shots_fired_combined %>%
  filter(date >= TRAIN_START & date <= TRAIN_END) %>%
  st_as_sf(coords = c("x", "y"), crs = 2263, remove = FALSE)

shots_fired_holdout <- shots_fired_combined %>%
  filter(date >= HOLDOUT_START & date <= HOLDOUT_END) %>%
  st_as_sf(coords = c("x", "y"), crs = 2263, remove = FALSE)

cat("  Shots fired training (2020-2024):", format(nrow(shots_fired_train), big.mark = ","), "\n")
cat("  Shots fired holdout (2025):      ", format(nrow(shots_fired_holdout), big.mark = ","), "\n")
rm(shots_fired_since_2017, shots_fired_new, sf_2017_std, sf_new_std,
   cutoff_date, shots_fired_combined)

#==============================================================================
# SECTION 6: LOAD FACILITY DATA & IDENTIFY EXCLUSIONS
#==============================================================================

cat("\nIDENTIFYING BLOCKS TO EXCLUDE...\n")
cat(strrep("-", 40), "\n")

nypd_precinct_locations_sf <- read_csv(
  here("data", "nypd_precinct_locations.csv"), show_col_types = FALSE
) %>%
  clean_names() %>%
  filter(!is.na(longitude), !is.na(latitude)) %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE) %>%
  st_transform(2263)

hospitals_sf <- read_csv(
  here("data", "Health_Facility_General_Information_20260115.csv"),
  show_col_types = FALSE
) %>%
  clean_names() %>%
  filter(facility_county %in% c("Bronx", "Queens", "New York", "Richmond", "Kings")) %>%
  filter(description == "Hospital") %>%
  filter(!is.na(facility_latitude), !is.na(facility_longitude)) %>%
  st_as_sf(
    coords = c("facility_longitude", "facility_latitude"),
    crs = 4326, remove = FALSE
  ) %>%
  st_transform(2263)

precinct_block_ids <- physical_blocks$physical_id[
  st_nearest_feature(nypd_precinct_locations_sf, physical_blocks)
]

hospital_block_ids <- physical_blocks$physical_id[
  st_nearest_feature(hospitals_sf, physical_blocks)
]

nycha_buffer <- st_buffer(nycha, dist = 10)
nycha_adjacent_blocks <- physical_blocks %>%
  st_filter(nycha_buffer, .predicate = st_intersects) %>%
  pull(physical_id)

exclude_block_ids <- unique(c(
  precinct_block_ids, hospital_block_ids, nycha_adjacent_blocks
))

exclusion_summary <- tibble(
  reason = c("Precinct station house", "Hospital", "NYCHA adjacent", "Total unique"),
  n_blocks = c(
    length(unique(precinct_block_ids)),
    length(unique(hospital_block_ids)),
    length(unique(nycha_adjacent_blocks)),
    length(exclude_block_ids)
  )
)

cat("\nEXCLUSION SUMMARY:\n")
print(as.data.frame(exclusion_summary), row.names = FALSE)

rm(nypd_precinct_locations_sf, hospitals_sf, nycha_buffer)

#==============================================================================
# SECTION 7: CRIME ALLOCATION FUNCTION
#==============================================================================

cat("\nSETTING UP CRIME ALLOCATION...\n")
cat(strrep("-", 40), "\n")

allocate_crimes_to_blocks <- function(crime_sf,
                                      physical_blocks,
                                      intersection_nodes,
                                      intersection_to_blocks,
                                      threshold = INTERSECTION_THRESHOLD,
                                      value_col = NULL,
                                      verbose = FALSE) {
  n_crimes <- nrow(crime_sf)
  if (n_crimes == 0) {
    return(tibble(block_id = integer(), value = numeric()))
  }
  
  if (verbose) cat("    Allocating", format(n_crimes, big.mark = ","), "records...\n")
  
  if (!is.null(value_col)) {
    values <- crime_sf[[value_col]]
  } else {
    values <- rep(1, n_crimes)
  }
  
  nearest_node_idx <- st_nearest_feature(crime_sf, intersection_nodes)
  nearest_node_id  <- intersection_nodes$nodeid[nearest_node_idx]
  
  dist_to_intersection <- as.numeric(
    st_distance(crime_sf, intersection_nodes[nearest_node_idx, ], by_element = TRUE)
  )
  
  nearest_block_idx <- st_nearest_feature(crime_sf, physical_blocks)
  nearest_block_id  <- physical_blocks$physical_id[nearest_block_idx]
  
  crime_allocation <- tibble(
    crime_idx            = 1:n_crimes,
    value                = values,
    nearest_node_id      = nearest_node_id,
    dist_to_intersection = dist_to_intersection,
    nearest_block_id     = nearest_block_id,
    is_at_intersection   = dist_to_intersection <= threshold
  )
  
  intersection_crimes <- crime_allocation %>% filter(is_at_intersection)
  
  if (nrow(intersection_crimes) > 0) {
    intersection_split <- intersection_crimes %>%
      left_join(
        intersection_to_blocks %>% select(node_id, adjacent_blocks),
        by = c("nearest_node_id" = "node_id")
      ) %>%
      unnest(adjacent_blocks) %>%
      rename(block_id = adjacent_blocks) %>%
      group_by(crime_idx) %>%
      mutate(split_value = value / n()) %>%
      ungroup() %>%
      group_by(block_id) %>%
      summarise(value = sum(split_value), .groups = "drop")
  } else {
    intersection_split <- tibble(block_id = integer(), value = numeric())
  }
  
  non_intersection_crimes <- crime_allocation %>%
    filter(!is_at_intersection) %>%
    group_by(nearest_block_id) %>%
    summarise(value = sum(value), .groups = "drop") %>%
    rename(block_id = nearest_block_id)
  
  bind_rows(intersection_split, non_intersection_crimes) %>%
    group_by(block_id) %>%
    summarise(value = sum(value), .groups = "drop")
}

cat("  Allocation function defined (supports weighted allocation).\n")

#==============================================================================
# SECTION 8: ALLOCATE TRAINING CRIMES TO BLOCKS (CHI targeting)
#==============================================================================

cat("\nALLOCATING TRAINING CRIMES (2020-2024) TO BLOCKS...\n")
cat(strrep("-", 40), "\n")

# --- Felony outdoor crime counts (by KY code) ---
cat("  Felony outdoor crime counts...\n")

train_felony_counts_list <- map(FELONY_VIOLENT_KY, function(ky) {
  label <- CRIME_LABELS[as.character(ky)]
  cat("    ", label, "...\n")
  subset_sf <- felony_outdoor_train %>% filter(ky_cd == ky)
  allocate_crimes_to_blocks(
    subset_sf, physical_blocks, intersection_nodes, intersection_to_blocks
  ) %>%
    rename(!!tolower(gsub(" ", "_", label)) := value)
})

# --- Felony outdoor CHI harm (weighted) ---
cat("  Felony outdoor CHI harm (weighted by chi_harm_key)...\n")
train_felony_chi <- allocate_crimes_to_blocks(
  felony_outdoor_train, physical_blocks, intersection_nodes,
  intersection_to_blocks, value_col = "chi_weight"
) %>%
  rename(chi_complaints = value)

# --- Total felony outdoor count ---
cat("  Felony outdoor total count...\n")
train_felony_total <- allocate_crimes_to_blocks(
  felony_outdoor_train, physical_blocks, intersection_nodes,
  intersection_to_blocks
) %>%
  rename(felony_outdoor = value)

# --- Shootings ---
cat("  Shootings...\n")
train_shooting_counts <- allocate_crimes_to_blocks(
  shootings_train, physical_blocks, intersection_nodes, intersection_to_blocks
) %>%
  rename(shootings = value)

# --- Shots fired ---
cat("  Shots fired...\n")
train_sf_counts <- allocate_crimes_to_blocks(
  shots_fired_train, physical_blocks, intersection_nodes, intersection_to_blocks
) %>%
  rename(shots_fired = value)

#==============================================================================
# SECTION 9: BUILD BLOCK MATRIX & COMPUTE CHI
#==============================================================================

cat("\nBUILDING BLOCK MATRIX...\n")
cat(strrep("-", 40), "\n")

borough_from_precinct <- function(precinct) {
  case_when(
    precinct >= 1   & precinct <= 34  ~ "Manhattan",
    precinct >= 40  & precinct <= 52  ~ "Bronx",
    precinct >= 60  & precinct <= 94  ~ "Brooklyn",
    precinct >= 100 & precinct <= 116 ~ "Queens",
    precinct >= 120 & precinct <= 123 ~ "Staten Island",
    TRUE ~ NA_character_
  )
}

block_matrix <- physical_blocks %>%
  st_drop_geometry() %>%
  select(physical_id, total_length_ft, streets, boro) %>%
  rename(block_id = physical_id)

block_centroids_for_pct <- physical_blocks %>%
  st_centroid() %>%
  st_transform(st_crs(nypp))

precinct_idx <- st_nearest_feature(block_centroids_for_pct, nypp)
block_matrix$precinct <- nypp$precinct[precinct_idx]
block_matrix <- block_matrix %>%
  mutate(borough = borough_from_precinct(precinct))

block_matrix <- block_matrix %>%
  mutate(excluded = block_id %in% exclude_block_ids)

# Join felony outdoor counts
block_matrix <- block_matrix %>%
  left_join(train_felony_total, by = "block_id")

for (df in train_felony_counts_list) {
  block_matrix <- block_matrix %>% left_join(df, by = "block_id")
}

block_matrix <- block_matrix %>%
  left_join(train_shooting_counts, by = "block_id") %>%
  left_join(train_sf_counts, by = "block_id") %>%
  left_join(train_felony_chi, by = "block_id")

count_cols <- c("felony_outdoor", "murder", "robbery", "felony_assault",
                "shootings", "shots_fired", "chi_complaints")
block_matrix <- block_matrix %>%
  mutate(across(all_of(count_cols), ~replace_na(., 0)))

# Derived metrics
block_matrix <- block_matrix %>%
  mutate(
    gun_violence = shootings + shots_fired,
    
    # Total CHI outdoor = complaint CHI + shooting/shots fired CHI
    chi_outdoor = chi_complaints +
      (shootings * SHOOTING_WEIGHT) +
      (shots_fired * SHOTS_FIRED_WEIGHT),
    
    # Annual rates
    shootings_annual      = shootings / TRAIN_YEARS,
    gun_violence_annual   = gun_violence / TRAIN_YEARS,
    felony_outdoor_annual = felony_outdoor / TRAIN_YEARS,
    chi_outdoor_annual    = chi_outdoor / TRAIN_YEARS
  )

cat("  Block matrix built:", format(nrow(block_matrix), big.mark = ","), "blocks\n")

#==============================================================================
# SECTION 10: RANK BLOCKS
#==============================================================================

cat("\nRANKING BLOCKS BY CHI_OUTDOOR (felony outdoor + gun violence)...\n")
cat(strrep("-", 40), "\n")

eligible_blocks <- block_matrix %>% filter(!excluded)

ranked_blocks <- eligible_blocks %>%
  arrange(desc(chi_outdoor), desc(shootings), desc(gun_violence)) %>%
  mutate(rank = row_number())

cat("  Eligible blocks:", format(nrow(ranked_blocks), big.mark = ","), "\n")

top_100 <- ranked_blocks %>% filter(rank <= 100)
top_200 <- ranked_blocks %>% filter(rank <= 200)
top_400 <- ranked_blocks %>% filter(rank <= 400)

for (n in TARGET_NS) {
  top_n <- ranked_blocks %>% filter(rank <= n)
  cat("  Top ", n, " CHI outdoor total: ",
      format(round(sum(top_n$chi_outdoor)), big.mark = ","), " days\n", sep = "")
}

cat("\n  Top 10 blocks by CHI_Outdoor:\n")
ranked_blocks %>%
  head(10) %>%
  select(rank, block_id, precinct, borough, chi_outdoor, shootings, gun_violence,
         felony_outdoor) %>%
  print()

# Spatial versions
physical_blocks_sf <- physical_blocks %>%
  rename(block_id = physical_id) %>%
  left_join(
    block_matrix %>% select(-total_length_ft, -streets, -boro),
    by = "block_id"
  )

block_centroids_sf <- physical_blocks_sf %>% st_centroid()

#==============================================================================
# SECTION 11: ALLOCATE HOLDOUT (2025) CRIMES TO BLOCKS - ALL CATEGORIES
#==============================================================================

cat("\nALLOCATING HOLDOUT CRIMES (2025) TO BLOCKS...\n")
cat(strrep("-", 40), "\n")

# --- A. Targeting categories ---

cat("  Felony outdoor violent...\n")
holdout_felony_ov <- allocate_crimes_to_blocks(
  felony_outdoor_holdout, physical_blocks, intersection_nodes, intersection_to_blocks
) %>% rename(felony_outdoor = value)

holdout_felony_by_type <- map(FELONY_VIOLENT_KY, function(ky) {
  label <- CRIME_LABELS[as.character(ky)]
  cat("    ", label, "...\n")
  subset_sf <- felony_outdoor_holdout %>% filter(ky_cd == ky)
  allocate_crimes_to_blocks(
    subset_sf, physical_blocks, intersection_nodes, intersection_to_blocks
  ) %>%
    rename(!!tolower(gsub(" ", "_", label)) := value)
})

cat("  Shootings...\n")
holdout_shootings <- allocate_crimes_to_blocks(
  shootings_holdout, physical_blocks, intersection_nodes, intersection_to_blocks
) %>% rename(shootings = value)

cat("  Shots fired...\n")
holdout_sf <- allocate_crimes_to_blocks(
  shots_fired_holdout, physical_blocks, intersection_nodes, intersection_to_blocks
) %>% rename(shots_fired = value)

# --- B. Broader categories (assumption checking) ---

cat("  Misd assault (outdoor)...\n")
holdout_misd_outdoor <- allocate_crimes_to_blocks(
  misd_outdoor_holdout, physical_blocks, intersection_nodes, intersection_to_blocks
) %>% rename(misd_assault_outdoor = value)

cat("  All violent (outdoor, incl misd)...\n")
holdout_all_viol_outdoor <- allocate_crimes_to_blocks(
  all_violent_outdoor_holdout, physical_blocks, intersection_nodes, intersection_to_blocks
) %>% rename(all_violent_outdoor = value)

cat("  All violent (indoor + outdoor)...\n")
holdout_all_viol_total <- allocate_crimes_to_blocks(
  all_violent_total_holdout, physical_blocks, intersection_nodes, intersection_to_blocks
) %>% rename(all_violent_total = value)

cat("  All complaints...\n")
holdout_all_complaints <- allocate_crimes_to_blocks(
  all_complaints_holdout, physical_blocks, intersection_nodes, intersection_to_blocks
) %>% rename(all_complaints = value)

# --- Assemble holdout block counts ---
holdout_block_counts <- tibble(block_id = block_matrix$block_id) %>%
  left_join(holdout_felony_ov, by = "block_id")

for (df in holdout_felony_by_type) {
  holdout_block_counts <- holdout_block_counts %>% left_join(df, by = "block_id")
}

holdout_block_counts <- holdout_block_counts %>%
  left_join(holdout_shootings, by = "block_id") %>%
  left_join(holdout_sf, by = "block_id") %>%
  left_join(holdout_misd_outdoor, by = "block_id") %>%
  left_join(holdout_all_viol_outdoor, by = "block_id") %>%
  left_join(holdout_all_viol_total, by = "block_id") %>%
  left_join(holdout_all_complaints, by = "block_id")

holdout_count_cols <- c("felony_outdoor", "murder", "robbery", "felony_assault",
                        "shootings", "shots_fired",
                        "misd_assault_outdoor", "all_violent_outdoor",
                        "all_violent_total", "all_complaints")

holdout_block_counts <- holdout_block_counts %>%
  mutate(across(all_of(holdout_count_cols), ~replace_na(., 0))) %>%
  mutate(gun_violence = shootings + shots_fired)

# Add block metadata
holdout_block_counts <- holdout_block_counts %>%
  left_join(
    block_matrix %>% select(block_id, precinct, borough, excluded, chi_outdoor),
    by = "block_id"
  ) %>%
  left_join(
    ranked_blocks %>% select(block_id, rank),
    by = "block_id"
  )

# Citywide totals
holdout_totals <- holdout_block_counts %>%
  summarise(across(all_of(c(holdout_count_cols, "gun_violence")), sum))

cat("\n  2025 citywide totals:\n")
holdout_totals %>%
  pivot_longer(everything(), names_to = "category", values_to = "count") %>%
  mutate(count = round(count)) %>%
  print(n = Inf)

#==============================================================================
# SECTION 12: SUMMARY & CLEANUP
#==============================================================================

cat("\n")
cat(strrep("=", 70), "\n")
cat("LOAD COMPLETE\n")
cat(strrep("=", 70), "\n\n")

cat("KEY OBJECTS:\n")
cat("  Training:\n")
cat("    block_matrix            :", format(nrow(block_matrix), big.mark = ","), "blocks\n")
cat("    ranked_blocks           :", format(nrow(ranked_blocks), big.mark = ","), "eligible, ranked\n")
cat("    top_100/top_200/top_400 : Top block selections\n")
cat("  Holdout:\n")
cat("    holdout_block_counts    :", format(nrow(holdout_block_counts), big.mark = ","), "blocks\n")
cat("    holdout_totals          : Citywide 2025 totals (all categories)\n")
cat("  Spatial:\n")
cat("    physical_blocks_sf      : Block geometries with metrics\n")
cat("    block_centroids_sf      : Block centroids\n")
cat("\n")

cat("CHI TARGETING ALGORITHM:\n")
cat("  Felony outdoor (101, 105, 106) weighted by chi_harm_key\n")
cat("  + Shootings x ", format(SHOOTING_WEIGHT, big.mark = ","), " days\n", sep = "")
cat("  + Shots fired x ", format(SHOTS_FIRED_WEIGHT, big.mark = ","), " days\n", sep = "")
cat("  Misd assault (344) NOT in targeting - included in holdout checks\n\n")

cat("HOLDOUT CATEGORIES:\n")
cat("  Targeting: felony_outdoor, murder, robbery, felony_assault,\n")
cat("             shootings, shots_fired, gun_violence\n")
cat("  Broader:   misd_assault_outdoor, all_violent_outdoor,\n")
cat("             all_violent_total, all_complaints\n\n")

# Save ranked blocks
if (!dir.exists("output")) dir.create("output", recursive = TRUE)
write_csv(
  ranked_blocks %>% select(rank, block_id, precinct, borough,
                           chi_outdoor, felony_outdoor, shootings,
                           shots_fired, gun_violence),
  here("output", "ranked_blocks_chi_outdoor.csv")
)
cat("  Saved: output/ranked_blocks_chi_outdoor.csv\n")

# Clean up large sf objects no longer needed
rm(felony_outdoor_train, felony_outdoor_holdout,
   misd_outdoor_holdout, all_violent_outdoor_holdout,
   all_violent_total_holdout, all_complaints_holdout,
   shootings_train, shootings_holdout,
   shots_fired_train, shots_fired_holdout,
   complaints_all)

cat("\nReady for holdout analysis (01_holdout_concentration.R)\n\n")
