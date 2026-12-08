###############################################################################
###############################################################################
# 🗺 Landscape Context Analysis
# Reported Deer Harvest — Statewide Analysis
# Michigan Department of Natural Resources
# Wildlife Division, Planning and Adaptation Section
# Author: Steven M. Gurney
# Last updated: 4 DECEMBER 2026
###############################################################################
###############################################################################
# PURPOSE
# Evaluate reported deer harvest within Wildlife Division management areas,
# their contribution to surrounding landscapes, and harvest density relative
# to other management areas and their surroundings.
#
# WORKFLOW
# 2022 spatial harvest counts + 2025 NLCD terrestrial acreage and coverage QA
#       ↓
# Standardized area/scale joins and input QA
#       ↓
# Harvest density, statewide ranks, contribution, relative density
#       ↓
# Statewide analytical tables and copy-ready evidence
#       ↓
# Tool-ready evidence and conditional coverage notes (no maps)
#
# IMPORTANT INTERPRETATION NOTES
# Counts describe reported harvest with spatial information, not total harvest.
# Harvest density is reported deer per mapped terrestrial square mile, not deer
# population density, hunting success, or effort-adjusted harvest. Boundaries
# are the standardized MiFI-derived extents used by the NLCD analysis. Counts
# are for 2022; the denominator uses 2025 mapped terrestrial acreage.
# Incomplete NLCD coverage may bias density comparisons. Retain flagged results
# for staff judgment. No extrapolation to unreported harvest is attempted.
# Complete landscapes include the management area; surrounding landscapes do not.
# Overlapping buffers must not be summed to estimate a statewide harvest total.
###############################################################################
# PHASE 1 — SETUP AND INPUTS ----
###############################################################################
## 📦 1. Load packages ----
library(dplyr)
library(tidyr)
library(readr)

## 📁 2. File paths and parameters ----
# Relative paths are referenced to the R Project root.
harvest_year <- 2022
nlcd_year <- 2025
example_management_area <- "Maple River SGA"
expected_scales <- c("Management Area", "5 Miles", "10 Miles", "15 Miles")
acres_per_square_mile <- 640
area_tolerance_acres <- 0.01
# Descriptive communication threshold, not a statistical test.
ratio_lower <- 0.95
ratio_upper <- 1.05

# Place the colleague-provided CSV here, or edit this path to its actual location.
harvest_file <- file.path("Data", "supplemental_reusable_data",
                          "harvest2022_mgmt_area_counts_wide.csv")
nlcd_file <- file.path("Outputs", "Tables", "NLCD",
                      paste0("WLD_Annual_NLCD_Broad_Land_Cover_", nlcd_year, ".csv"))
coverage_file <- file.path("Outputs", "Tool_Ready", "NLCD", "Coverage.csv")
tables_dir <- file.path("Outputs", "Tables", "Harvest")
qa_dir <- file.path("Outputs", "QA_QC", "Harvest")
tool_dir <- file.path("Outputs", "Tool_Ready", "Harvest")
for (folder in c(tables_dir, qa_dir, tool_dir)) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
}

## 🔍 3. Confirm and read inputs ----
for (path in c(harvest_file, nlcd_file, coverage_file)) {
  if (!file.exists(path)) stop("Required input not found: ", path)
}
harvest_wide <- read_csv(harvest_file, show_col_types = FALSE)
nlcd <- read_csv(nlcd_file, show_col_types = FALSE)
nlcd_coverage <- read_csv(coverage_file, show_col_types = FALSE)
for (x in list(harvest_wide, nlcd, nlcd_coverage)) {
  if (nrow(problems(x)) > 0) stop("CSV parsing problems detected.")
}
require_fields <- function(x, fields, source) {
  missing <- setdiff(fields, names(x))
  if (length(missing)) stop(source, " missing fields: ", paste(missing, collapse = ", "))
}
require_fields(harvest_wide, c("management_area", expected_scales), "Harvest")
require_fields(nlcd, c("management_area", "scale", "year", "terrestrial_acres"), "NLCD")
require_fields(nlcd_coverage, c("management_area", "scale_title", "mapped_percent", "coverage_note"), "Coverage")

###############################################################################
# PHASE 2 — STANDARDIZE AND VALIDATE INPUTS ----
###############################################################################
## 🔹 4. Reshape harvest counts to standardized scales ----
# A zero is a recorded absence of spatial harvest reports, not missing data.
if (anyNA(harvest_wide$management_area) || any(!nzchar(trimws(harvest_wide$management_area))) ||
    anyDuplicated(harvest_wide$management_area)) stop("Invalid harvest area identifiers.")
if (!all(vapply(harvest_wide[expected_scales], is.numeric, logical(1)))) {
  stop("Harvest count columns must be numeric.")
}
harvest <- harvest_wide %>%
  select(management_area, all_of(expected_scales)) %>%
  pivot_longer(all_of(expected_scales), names_to = "scale", values_to = "reported_harvest") %>%
  mutate(scale_order = match(scale, expected_scales) * 5 - 5,
         year = harvest_year)
stopifnot(all(is.finite(harvest$reported_harvest)),
          all(harvest$reported_harvest >= 0),
          all(harvest$reported_harvest == floor(harvest$reported_harvest)))
n_management_areas <- nrow(harvest_wide)
if (n_management_areas != 104) warning("Expected 104 management areas; found ", n_management_areas)

## 🔹 5. Retrieve terrestrial acreage from NLCD ----
# ⭐ Why this matters: NLCD repeats the terrestrial denominator for each cover
# group. Retain one denominator per area/scale; never sum repeated denominators.
stopifnot(all(!is.na(nlcd$year)), all(nlcd$year == nlcd_year))
area_reference <- nlcd %>% distinct(management_area, scale, terrestrial_acres)
if (anyDuplicated(area_reference[c("management_area", "scale")])) {
  stop("Conflicting NLCD terrestrial acreage denominators.")
}
stopifnot(all(is.finite(area_reference$terrestrial_acres)),
          all(area_reference$terrestrial_acres >= 0))

## 🔹 6. Retain existing NLCD coverage flags ----
coverage_reference <- nlcd_coverage %>%
  transmute(management_area, scale = scale_title, mapped_percent,
            coverage_flag = nzchar(coalesce(coverage_note, "")))
stopifnot(!anyDuplicated(coverage_reference[c("management_area", "scale")]),
          all(is.finite(coverage_reference$mapped_percent)),
          all(coverage_reference$mapped_percent >= 0))

## 🔍 7. Verify matching inventories and nested counts ----
keys <- c("management_area", "scale")
for (reference in list(area_reference, coverage_reference)) {
  if (nrow(anti_join(harvest, reference, by = keys)) ||
      nrow(anti_join(reference, harvest, by = keys))) {
    stop("Harvest and NLCD area/scale identifiers do not match exactly.")
  }
}
harvest <- harvest %>%
  left_join(area_reference, by = keys) %>%
  left_join(coverage_reference, by = keys) %>%
  arrange(management_area, scale_order)
stopifnot(nrow(harvest) == n_management_areas * 4,
          !anyDuplicated(harvest[keys]), !anyNA(harvest$coverage_flag))
nesting_qa <- harvest %>% group_by(management_area) %>%
  summarise(harvest_nested = all(diff(reported_harvest) >= 0),
            terrestrial_nested = all(diff(terrestrial_acres) >= -area_tolerance_acres),
            .groups = "drop")
write_csv(nesting_qa, file.path(qa_dir, "Harvest_Nesting_QA.csv"))
stopifnot(all(nesting_qa$harvest_nested), all(nesting_qa$terrestrial_nested))
message("Input QA passed: ", n_management_areas, " areas, ", nrow(harvest), " extents.")

###############################################################################
# PHASE 3 — HARVEST METRICS AND STATEWIDE RANKING ----
###############################################################################
## 📊 8. Calculate harvest density ----
# Density uses mapped terrestrial acreage, not geographic polygon acreage.
# Zero terrestrial acreage means density cannot be estimated.
harvest <- harvest %>% mutate(
  terrestrial_square_miles = terrestrial_acres / acres_per_square_mile,
  harvest_density = if_else(terrestrial_square_miles > 0,
                            reported_harvest / terrestrial_square_miles, NA_real_),
  nlcd_year = nlcd_year)

## 📊 9. Rank management areas statewide ----
# ⭐ Why this matters: total harvest and density answer different questions.
# Rank unrounded values; ties share the lowest occupied rank (1, 2, 2, 4).
# Density ranks exclude undefined densities but retain flagged mapped estimates.
ma_reference <- harvest %>% filter(scale == "Management Area") %>%
  mutate(harvest_rank = min_rank(desc(reported_harvest)),
         density_rank = min_rank(desc(harvest_density)),
         harvest_rank_n = n(),
         density_rank_n = sum(!is.na(harvest_density))) %>%
  transmute(management_area, ma_harvest = reported_harvest,
            ma_terrestrial_acres = terrestrial_acres,
            ma_density = harvest_density, ma_coverage_flag = coverage_flag,
            harvest_rank, density_rank, harvest_rank_n, density_rank_n)

## 📊 10. Calculate landscape contribution ----
# Share of all reported harvest in the COMPLETE landscape that occurred in MA.
metrics <- harvest %>% left_join(ma_reference, by = "management_area") %>%
  mutate(landscape_contribution = case_when(
    scale_order > 0 & reported_harvest > 0 ~ 100 * ma_harvest / reported_harvest,
    TRUE ~ NA_real_))

## 📊 11. Calculate surrounding harvest and density ----
# Remove MA from both numerator and denominator before comparing density.
metrics <- metrics %>% mutate(
  surrounding_harvest = if_else(scale_order > 0, reported_harvest - ma_harvest, NA_real_),
  surrounding_terrestrial_acres = if_else(scale_order > 0,
    pmax(terrestrial_acres - ma_terrestrial_acres, 0), NA_real_),
  surrounding_density = if_else(surrounding_terrestrial_acres > 0,
    surrounding_harvest / (surrounding_terrestrial_acres / acres_per_square_mile), NA_real_))

## 📊 12. Calculate relative harvest density ----
# >1 higher inside; <1 higher outside; Inf positive inside and zero outside.
# Both zero or undefined denominator: NA (not an interpretable ratio).
metrics <- metrics %>% mutate(relative_harvest_density = case_when(
  scale_order == 0 | is.na(ma_density) | is.na(surrounding_density) ~ NA_real_,
  surrounding_density > 0 ~ ma_density / surrounding_density,
  ma_density > 0 & surrounding_density == 0 ~ Inf,
  TRUE ~ NA_real_))

## 🔍 13. Numerical QA/QC ----
stopifnot(all(metrics$landscape_contribution[!is.na(metrics$landscape_contribution)] >= 0),
          all(metrics$landscape_contribution[!is.na(metrics$landscape_contribution)] <= 100),
          all(metrics$surrounding_harvest[!is.na(metrics$surrounding_harvest)] >= 0),
          all(metrics$relative_harvest_density[!is.na(metrics$relative_harvest_density)] >= 0))
comparison_qa <- metrics %>% filter(scale_order > 0) %>% mutate(
  count_reconciles = reported_harvest == ma_harvest + surrounding_harvest,
  acreage_reconciles = abs(terrestrial_acres - ma_terrestrial_acres - surrounding_terrestrial_acres) <= area_tolerance_acres)
stopifnot(all(comparison_qa$count_reconciles), all(comparison_qa$acreage_reconciles))
write_csv(comparison_qa %>% select(all_of(keys), count_reconciles, acreage_reconciles),
          file.path(qa_dir, "Harvest_Comparison_QA.csv"))
# MA coverage limitations also affect comparative density at every wider scale.
metrics <- metrics %>% mutate(density_coverage_flag = coverage_flag | ma_coverage_flag)

###############################################################################
# PHASE 4 — STATEWIDE EVIDENCE STATEMENTS ----
###############################################################################
## 📝 14. Formatting helpers ----
format_count <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
format_density <- function(x) {
  if (is.na(x)) return("unavailable")
  if (x > 0 && x < 0.1) return("less than 0.1")
  sprintf("%.1f", x)
}
format_rank <- function(x) {
  if (is.na(x)) return(NA_character_)
  suffix <- if ((x %% 100) %in% 11:13) "th" else switch(as.character(x %% 10), `1` = "st", `2` = "nd", `3` = "rd", "th")
  paste0(x, suffix)
}
format_contribution <- function(x) {
  if (x > 0 && x < 0.1) return("less than 0.1%")
  paste0("approximately ", sprintf("%.1f", x), "%")
}

## 📝 15. Generate management-area and comparative evidence ----
# One copy-ready record per area/scale. All supporting metrics remain in tables.
# Counts and density are explicitly reported, not estimates of true harvest.
build_evidence <- function(area, miles, count, ma_count, density, ma_density,
                           outside_density, contribution, ratio, harvest_rank,
                           density_rank, harvest_rank_n, density_rank_n) {
  
  # Management-area evidence -----------------------------------------------
  
  if (miles == 0) {
    
    # Zero reported harvest: omit redundant density and rankings.
    
    if (count == 0) {
      return(
        paste0(
          "In ", harvest_year,
          ", no deer harvest was reported within ", area,
          " in the available spatial harvest data."
        )
      )
    }
    
    count_text <- paste0(
      "In ", harvest_year, ", ", format_count(count),
      " deer were reported harvested within ", area,
      ", ranking ", format_rank(harvest_rank),
      " among Wildlife Division-administered public lands evaluated."
    )
    
    density_text <- if (is.na(density)) {
      
      "Reported harvest density could not be calculated because mapped terrestrial acreage was unavailable."
      
    } else {
      
      paste0(
        "Reported harvest density was ", format_density(density),
        " deer per terrestrial square mile, ranking ",
        format_rank(density_rank), "."
      )
    }
    
    return(paste(count_text, density_text))
  }
  
  
  # Landscape-scale evidence -----------------------------------------------
  
  landscape <- paste0(
    "the management area and its surrounding ",
    miles, "-mile landscape"
  )
  
  
  # Zero reported harvest throughout the complete landscape.
  
  if (count == 0) {
    return(
      paste0(
        "In ", harvest_year,
        ", no deer harvest was reported within ", area,
        " or its surrounding ", miles,
        "-mile landscape in the available spatial harvest data."
      )
    )
  }
  
  
  # Zero reported harvest within the management area.
  
  if (ma_count == 0) {
    return(
      paste0(
        "In ", harvest_year, ", ", format_count(count),
        " deer were reported harvested across ", area,
        " and its surrounding ", miles,
        "-mile landscape, none of which were reported harvested",
        " within the management area."
      )
    )
  }
  
  
  # Zero reported harvest in the surrounding landscape.
  
  if (ma_count == count) {
    return(
      paste0(
        "In ", harvest_year, ", all ", format_count(count),
        " deer reported harvested across ", area,
        " and its surrounding ", miles,
        "-mile landscape were reported harvested",
        " within the management area."
      )
    )
  }
  
  
  # Landscape contribution.
  
  contribution_text <- paste0(
    "In ", harvest_year, ", ", area,
    " accounted for ", format_contribution(contribution),
    " of reported deer harvest across ", landscape,
    " (", format_count(ma_count), " of ",
    format_count(count), " deer)."
  )
  
  
  # Relative harvest density.
  
  inside <- format_density(ma_density)
  outside <- format_density(outside_density)
  
  unit <- " deer per terrestrial square mile"
  
  density_text <- if (is.na(ma_density) || is.na(outside_density)) {
    
    "Relative reported harvest density could not be calculated because mapped terrestrial acreage was unavailable for one or both extents."
    
    
    # Higher reported harvest density within the management area.
    
  } else if (ratio > ratio_upper) {
    
    paste0(
      "Reported harvest density was ", sprintf("%.1f", ratio),
      " times as high within the management area (", inside, unit,
      ") as in the surrounding landscape (", outside, ")."
    )
    
    
    # Higher reported harvest density in the surrounding landscape.
    
  } else if (ratio < ratio_lower) {
    
    paste0(
      "Reported harvest density was ", sprintf("%.1f", 1 / ratio),
      " times as high in the surrounding landscape (", outside, unit,
      ") as within the management area (", inside, ")."
    )
    
    
    # Approximately equal reported harvest densities.
    
  } else {
    
    paste0(
      "Reported harvest density was approximately equal",
      " within the management area (", inside, unit,
      ") and the surrounding landscape (", outside, ")."
    )
  }
  
  paste(contribution_text, density_text)
}

harvest_evidence <- metrics %>% rowwise() %>% mutate(
  summary_text = build_evidence(management_area, scale_order, reported_harvest,
    ma_harvest, harvest_density, ma_density, surrounding_density,
    landscape_contribution, relative_harvest_density, harvest_rank,
    density_rank, harvest_rank_n, density_rank_n)) %>% ungroup() %>%
  mutate(scale_title = scale, feature = "Reported Deer Harvest")

###############################################################################
# PHASE 5 — INSPECTION AND STATEWIDE OUTPUTS ----
###############################################################################
## 🔎 16. Inspect selected management area ----
stopifnot(example_management_area %in% metrics$management_area)
selected_metrics <- metrics %>% filter(management_area == example_management_area)
print(as_tibble(selected_metrics), n = Inf, width = Inf)
for (i in which(harvest_evidence$management_area == example_management_area)) {
  cat("\n----- ", harvest_evidence$scale[i], " -----\n", harvest_evidence$summary_text[i], "\n", sep = "")
}

## 💾 17. Export statewide analytical tables ----
write_csv(metrics, file.path(tables_dir, paste0("WLD_Deer_Harvest_Landscape_Metrics_", harvest_year, ".csv")))
write_csv(ma_reference %>% arrange(harvest_rank, management_area),
          file.path(tables_dir, paste0("WLD_Deer_Harvest_Rankings_", harvest_year, ".csv")))
write_csv(harvest_evidence, file.path(tables_dir, paste0("WLD_Deer_Harvest_Card_Evidence_", harvest_year, ".csv")))
write_csv(metrics %>% select(all_of(keys), mapped_percent, coverage_flag, ma_coverage_flag, density_coverage_flag),
          file.path(qa_dir, "Harvest_Coverage_QA.csv"))

###############################################################################
# PHASE 6 — TOOL-READY OUTPUTS AND QA/QC ----
###############################################################################
## 💾 18. Export lightweight evidence and coverage notes ----
# Same identifiers as the Blueprint/NLCD viewer; no map index needed.
harvest_tool_evidence <- harvest_evidence %>%
  select(management_area, scale_order, scale_title, feature, summary_text)
harvest_tool_coverage <- metrics %>% transmute(management_area, scale_title = scale,
  mapped_percent, coverage_note = if_else(density_coverage_flag,
    "Coverage limitation: The management area or selected landscape extends beyond available NLCD coverage. Harvest-density estimates and relative-density comparisons may be affected by incomplete terrestrial acreage information.", ""))
# Static note for the top of the Quarto tab. Keep separate from per-scale cards.
data_considerations <- paste0("Results describe reported deer harvest locations from ", harvest_year,
  " and may underestimate actual harvest because not all harvests were reported or associated with spatial information. ",
  "Harvest density was calculated using mapped terrestrial acreage from the ", nlcd_year,
  " Annual NLCD. Differences in reported harvest density may reflect hunting effort, accessibility, deer abundance, and reporting participation. ",
  "Results represent a single year and may not reflect long-term harvest patterns. Incomplete NLCD coverage may affect harvest-density estimates and rankings. ",
  "Staff can determine whether flagged results are appropriate for their planning needs.")

## 🔍 19. Validate and save tool-ready outputs ----
stopifnot(nrow(harvest_tool_evidence) == n_management_areas * 4,
          !anyDuplicated(harvest_tool_evidence[c("management_area", "scale_order")]),
          !anyNA(harvest_tool_evidence$summary_text),
          all(nzchar(harvest_tool_evidence$summary_text)),
          nrow(harvest_tool_coverage) == n_management_areas * 4,
          !anyDuplicated(harvest_tool_coverage[c("management_area", "scale_title")]))
write_csv(harvest_tool_evidence, file.path(tool_dir, "Evidence.csv"))
write_csv(harvest_tool_coverage, file.path(tool_dir, "Coverage.csv"))
writeLines(data_considerations, file.path(tool_dir, "Data_Considerations.txt"), useBytes = TRUE)
message("Tool-ready evidence statements: ", nrow(harvest_tool_evidence))
message("Management areas ranked: ", nrow(ma_reference))
message("Density coverage notes: ", sum(metrics$density_coverage_flag))
message("Harvest tool-ready outputs are complete for the current inventory.")

###############################################################################
# PHASE 7 — OPTIONAL COVER ILLUSTRATION ----
###############################################################################

## 🗺 20. Map reported deer harvest density by landscape zone ----

# PURPOSE:
# Generate a single management-area illustration for the technical report
# cover. This is not part of the statewide mapping workflow or Quarto tool.
#
# Map dimensions, layout, and boundary styles match the Blueprint and
# Annual NLCD map outputs to facilitate stacking in PowerPoint.
#
# Colors represent reported deer harvest density within nonoverlapping
# landscape zones, not individual harvest locations or deer abundance.

library(sf)
library(ggplot2)
library(cowplot)


# ------------------------------------------------------------
# User settings
# ------------------------------------------------------------

make_cover_map <- TRUE

cover_map_area <- "Maple River SGA"

cover_map_width <- 9
cover_map_height <- 5.75
cover_map_dpi <- 300

cover_map_padding <- 0.03

cover_map_low_color  <- "#F0F0F0"
cover_map_high_color <- "#737373"


if (make_cover_map) {
  
  # ----------------------------------------------------------
  # Retrieve standardized spatial boundaries
  # ----------------------------------------------------------
  
  cover_extents <- st_read(
    dsn = file.path(
      "Data",
      "Processed",
      "WLD_Management_Area_Landscape_Extents.gpkg"
    ),
    layer = "WLD_Landscape_Extents",
    quiet = TRUE
  ) %>%
    filter(management_area == cover_map_area) %>%
    mutate(
      scale_order = match(scale, expected_scales) * 5 - 5
    ) %>%
    arrange(scale_order) %>%
    st_transform(6344) %>%
    st_make_valid()
  
  stopifnot(
    nrow(cover_extents) == 4,
    all(cover_extents$scale_order == c(0, 5, 10, 15)),
    all(st_is_valid(cover_extents)),
    !any(st_is_empty(cover_extents))
  )
  
  
  # ----------------------------------------------------------
  # Calculate harvest density within nonoverlapping zones
  # ----------------------------------------------------------
  
  # ⭐ Why this matters:
  # The primary harvest analysis uses cumulative landscape extents.
  # Subtract successive extents to calculate harvest density within
  # individual, nonoverlapping landscape zones.
  
  cover_metrics <- metrics %>%
    filter(management_area == cover_map_area) %>%
    arrange(scale_order)
  
  stopifnot(
    nrow(cover_metrics) == 4,
    all(cover_metrics$scale_order == c(0, 5, 10, 15))
  )
  
  cover_metrics <- cover_metrics %>%
    mutate(
      
      zone = c(
        "Management Area",
        "0–5 Miles",
        "5–10 Miles",
        "10–15 Miles"
      ),
      
      zone_harvest =
        reported_harvest -
        lag(reported_harvest, default = 0),
      
      zone_terrestrial_acres =
        terrestrial_acres -
        lag(terrestrial_acres, default = 0),
      
      zone_terrestrial_square_miles =
        zone_terrestrial_acres /
        acres_per_square_mile,
      
      zone_density = if_else(
        zone_terrestrial_square_miles > 0,
        zone_harvest / zone_terrestrial_square_miles,
        NA_real_
      )
    )
  
  stopifnot(
    all(cover_metrics$zone_harvest >= 0),
    all(cover_metrics$zone_terrestrial_acres > 0),
    all(is.finite(cover_metrics$zone_density)),
    sum(cover_metrics$zone_harvest) ==
      cover_metrics$reported_harvest[4],
    abs(
      sum(cover_metrics$zone_terrestrial_acres) -
        cover_metrics$terrestrial_acres[4]
    ) <= area_tolerance_acres
  )
  
  
  # ----------------------------------------------------------
  # Inspect harvest-density results
  # ----------------------------------------------------------
  
  print(
    cover_metrics %>%
      select(
        zone,
        zone_harvest,
        zone_terrestrial_acres,
        zone_density
      ),
    n = Inf,
    width = Inf
  )
  
  
  # ----------------------------------------------------------
  # Create nonoverlapping spatial zones
  # ----------------------------------------------------------
  
  extent_geometry <- st_geometry(cover_extents)
  
  zone_geometry <- st_sfc(
    
    # Management area
    extent_geometry[[1]],
    
    # 0–5-mile landscape ring
    st_difference(
      extent_geometry[[2]],
      extent_geometry[[1]]
    ),
    
    # 5–10-mile landscape ring
    st_difference(
      extent_geometry[[3]],
      extent_geometry[[2]]
    ),
    
    # 10–15-mile landscape ring
    st_difference(
      extent_geometry[[4]],
      extent_geometry[[3]]
    ),
    
    crs = st_crs(cover_extents)
  )
  
  cover_zones <- st_sf(
    cover_metrics %>%
      select(
        zone,
        zone_harvest,
        zone_terrestrial_acres,
        zone_density
      ),
    geometry = zone_geometry
  ) %>%
    st_make_valid()
  
  stopifnot(
    all(st_is_valid(cover_zones)),
    !any(st_is_empty(cover_zones))
  )
  
  
  # ----------------------------------------------------------
  # Separate management-area and landscape boundaries
  # ----------------------------------------------------------
  
  cover_management_area <- cover_extents %>%
    filter(scale_order == 0)
  
  cover_landscape_buffers <- cover_extents %>%
    filter(scale_order > 0)
  
  cover_buffer_15 <- cover_extents %>%
    filter(scale_order == 15)
  
  
  # ----------------------------------------------------------
  # Define main-map extent
  # ----------------------------------------------------------
  
  # Match the 3% padding used in Blueprint and NLCD maps.
  
  cover_bbox <- st_bbox(cover_buffer_15)
  
  cover_extent_width <-
    cover_bbox[["xmax"]] -
    cover_bbox[["xmin"]]
  
  cover_extent_height <-
    cover_bbox[["ymax"]] -
    cover_bbox[["ymin"]]
  
  cover_xlim <- c(
    
    cover_bbox[["xmin"]] -
      cover_extent_width * cover_map_padding,
    
    cover_bbox[["xmax"]] +
      cover_extent_width * cover_map_padding
  )
  
  cover_ylim <- c(
    
    cover_bbox[["ymin"]] -
      cover_extent_height * cover_map_padding,
    
    cover_bbox[["ymax"]] +
      cover_extent_height * cover_map_padding
  )
  
  
  # ----------------------------------------------------------
  # Define standard boundary styles
  # ----------------------------------------------------------
  
  # Match Blueprint and NLCD map specifications.
  
  cover_buffer_line_color <- "#000000"
  cover_buffer_line_width <- 0.70
  cover_buffer_line_type  <- "longdash"
  
  cover_ma_line_color <- "#000000"
  cover_ma_line_width <- 0.70
  cover_ma_line_type  <- "solid"
  
  cover_ma_halo_color <- "#FFFFFF"
  cover_ma_halo_width <- 1.0
  
  
  # ==========================================================
  # MAIN MAP ----
  # ==========================================================
  
  harvest_cover_map <- ggplot() +
    
    
    # --------------------------------------------------------
  # Graduated harvest-density zones
  # --------------------------------------------------------
  
  geom_sf(
    data = cover_zones,
    aes(fill = zone_density),
    color = NA
  ) +
    
    
    # --------------------------------------------------------
  # Landscape boundaries at 5-mile intervals
  # --------------------------------------------------------
  
  geom_sf(
    data = cover_landscape_buffers,
    fill = NA,
    color = cover_buffer_line_color,
    linewidth = cover_buffer_line_width,
    linetype = cover_buffer_line_type,
    show.legend = FALSE
  ) +
    
    
    # --------------------------------------------------------
  # Management-area boundary: white halo
  # --------------------------------------------------------
  
  geom_sf(
    data = cover_management_area,
    fill = NA,
    color = cover_ma_halo_color,
    linewidth = cover_ma_halo_width,
    linetype = "solid",
    show.legend = FALSE
  ) +
    
    
    # --------------------------------------------------------
  # Management-area boundary: black outline
  # --------------------------------------------------------
  
  geom_sf(
    data = cover_management_area,
    fill = NA,
    color = cover_ma_line_color,
    linewidth = cover_ma_line_width,
    linetype = cover_ma_line_type,
    show.legend = FALSE
  ) +
    
    
    # --------------------------------------------------------
  # Reported harvest-density colors
  # --------------------------------------------------------
  
  scale_fill_gradient(
    low = cover_map_low_color,
    high = cover_map_high_color,
    na.value = "#D9D9D9"
  ) +
    
    
    # --------------------------------------------------------
  # Map extent
  # --------------------------------------------------------
  
  coord_sf(
    xlim = cover_xlim,
    ylim = cover_ylim,
    datum = NA,
    expand = FALSE
  ) +
    
    
    # --------------------------------------------------------
  # Clean styling
  # --------------------------------------------------------
  
  theme_void() +
    
    theme(
      
      legend.position = "none",
      
      plot.margin = margin(
        4,
        4,
        4,
        4
      ),
      
      panel.background = element_rect(
        fill = "transparent",
        color = NA
      ),
      
      plot.background = element_rect(
        fill = "transparent",
        color = NA
      )
    )
  
  
  # ==========================================================
  # EMPTY INFORMATION PANEL ----
  # ==========================================================
  
  # ⭐ Why this matters:
  # Preserve the same map-to-information-panel proportions used
  # by Blueprint and NLCD so the images can be cropped consistently.
  
  harvest_cover_information_panel <- ggplot() +
    
    theme_void() +
    
    theme(
      panel.background = element_rect(
        fill = "transparent",
        color = NA
      ),
      plot.background = element_rect(
        fill = "transparent",
        color = NA
      )
    )
  
  
  # ----------------------------------------------------------
  # Combine map and empty information panel
  # ----------------------------------------------------------
  
  harvest_cover_figure <- cowplot::plot_grid(
    
    harvest_cover_map,
    
    harvest_cover_information_panel,
    
    ncol = 2,
    
    rel_widths = c(
      0.74,
      0.26
    ),
    
    align = "h"
  )
  
  
  # ----------------------------------------------------------
  # Preview complete figure
  # ----------------------------------------------------------
  
  print(harvest_cover_figure)
  
  
  # ----------------------------------------------------------
  # Define output location
  # ----------------------------------------------------------
  
  cover_output_dir <- file.path(
    "Outputs",
    "Maps",
    "Harvest"
  )
  
  dir.create(
    cover_output_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  cover_output_file <- file.path(
    
    cover_output_dir,
    
    paste0(
      gsub("[^A-Za-z0-9]+", "_", cover_map_area),
      "_Harvest_Cover_Illustration.png"
    )
  )
  
  
  # ----------------------------------------------------------
  # Save publication-quality transparent PNG
  # ----------------------------------------------------------
  
  ggsave(
    
    filename = cover_output_file,
    
    plot = harvest_cover_figure,
    
    width = cover_map_width,
    
    height = cover_map_height,
    
    units = "in",
    
    dpi = cover_map_dpi,
    
    bg = "transparent"
  )
  
  message(
    "Harvest cover illustration saved: ",
    cover_output_file
  )
  
}

