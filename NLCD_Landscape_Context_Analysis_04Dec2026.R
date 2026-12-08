###############################################################################
###############################################################################

# 🗺 Landscape Context Analysis
# Annual NLCD — Statewide Land-Cover Analysis
#
# Supporting Analytical Workflow for:
# Michigan Department of Natural Resources
# Wildlife Division, Planning and Adaptation Section
# Author: Steven M. Gurney
# Last updated: 4 DECEMBER 2026

###############################################################################
###############################################################################

# PURPOSE
# -------
# This script describes mapped land-cover composition and the contribution of
# Wildlife Division management areas to their surrounding landscapes using
# Annual National Land Cover Database (NLCD) data.
#
# Specifically, the analysis addresses:
#
#   1) What land cover occurs within each management area?
#   2) How does its composition differ from the surrounding landscape?
#   3) How much of the mapped cover in the broader landscape occurs within
#      the management area (landscape contribution)?
#
# Forest, Wetland, Herbaceous Open Cover, and Cropland are emphasized in
# staff-facing evidence statements. All seven broad cover groups are retained
# in the analytical tables and maps.


# WORKFLOW
# --------
# Annual NLCD raster and standardized landscape extents
#       ↓
# Original-class fractional-cell acreage extraction and spatial coverage QA
#       ↓
# Broad land-cover classification and composition
#       ↓
# Landscape contribution and relative concentration
#       ↓
# Statewide evidence statements and analytical output tables
#       ↓
# Selected or statewide management-area maps
#       ↓
# Lightweight tool-ready evidence and index of publication PNG maps


# INPUTS
# ------
#   • Annual_NLCD_LndCov_2025_CU_C1V2.tif
#       - Annual NLCD Collection 1.2, 2025 land-cover snapshot.
#   • WLD_Management_Area_Landscape_Extents.gpkg
#       - Standardized management-area and nested 5-, 10-, and 15-mile extents.
#   • MI_Counties.gpkg
#       - Michigan location inset only; not used to calculate cover acreage.


# OUTPUTS
# -------
#   • Outputs/Tables/NLCD/
#       - Original-class acreage, broad composition, landscape metrics,
#         evidence statements, and classification crosswalk.
#   • Outputs/QA_QC/NLCD/
#       - Polygon nesting, geographic coverage, composition, and acreage QA.
#   • Outputs/Intermediate/NLCD/
#       - Original-class extraction cache for reproducible reclassification.
#   • Outputs/Maps/NLCD/
#       - Publication-quality land-cover context maps.
#   • Outputs/Tool_Ready/NLCD/
#       - Lightweight evidence, coverage notes, and PNG map index for Quarto.


# IMPORTANT INTERPRETATION NOTES
# ------------------------------
# The full 5-, 10-, and 15-mile landscapes INCLUDE the management area.
# Surrounding-landscape composition EXCLUDES the management area.
#
# Water is retained in maps and total mapped acreage, but excluded from
# terrestrial composition, consistent with WLD Report 3753. NoData and areas
# outside raster coverage are excluded from both mapped acreage denominators.
#
# Results describe mapped cover, not ecological condition, natural communities,
# habitat quality, management intent, or conservation outcomes. The broad
# classification is not a validated crosswalk between NLCD and MiFI.
#
# Annual NLCD coverage does not include Canadian terrestrial areas. Incomplete
# geographic coverage may also reflect unmapped Great Lakes water. Missing
# open water and missing terrestrial cover have different implications for
# terrestrial metrics; the coverage QA does not distinguish between them.
# Landscape contribution may be overestimated when cover is missing outside
# the management area. Relative concentration may be biased in either direction.
# Open water remains relevant to aquatic and waterfowl landscape context.
#
# Very large concentration ratios can arise when surrounding cover is scarce;
# ratios are interpreted alongside the underlying composition percentages.


###############################################################################
# PHASE 1 — SETUP AND SPATIAL PREPARATION ----
###############################################################################

###############################################################################
## 🔹 1. Load libraries ----
###############################################################################

library(terra)
library(sf)
library(dplyr)
library(tidyr)
library(purrr)
library(exactextractr)
library(readr)

# Map packages are loaded only when map generation is enabled.


###############################################################################
## 📁 2. File Paths and Analysis Parameters ----
###############################################################################

# Relative paths are referenced to the R Project root.

original_dir  <- "Data/Original_downloads/Annual_NLCD_Collection_1_2"
processed_dir <- "Data/Processed"

landscape_file <- file.path(
  processed_dir,
  "WLD_Management_Area_Landscape_Extents.gpkg"
)

landscape_layer <- "WLD_Landscape_Extents"

# Analysis year and selected area for inspection and mapping.
nlcd_year <- 2025
example_management_area <- "Dansville SGA"
make_map <- TRUE
map_all_areas <- TRUE
reuse_maps <- TRUE

# Publication PNG dimensions retained from the December 3 script.
# The same publication-quality PNG serves both Quarto and master plans.
map_width_inches <- 9
map_height_inches <- 5.75
map_dpi <- 300
# Reuse original-class acreage when the source and method fingerprints match.
reuse_extraction <- TRUE

output_dir <- "Outputs"

tables_dir     <- file.path(output_dir, "Tables", "NLCD")
qa_dir         <- file.path(output_dir, "QA_QC", "NLCD")
map_output_dir <- file.path(output_dir, "Maps", "NLCD")
cache_dir      <- file.path(output_dir, "Intermediate", "NLCD")
tool_dir       <- file.path(output_dir, "Tool_Ready", "NLCD")
map_cache_dir  <- file.path(cache_dir, "Map_Fingerprints")
for (folder in c(tables_dir, qa_dir, map_output_dir, cache_dir,
                 tool_dir, map_cache_dir)) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
}
coverage_review_threshold <- 99  # Screening threshold, not a validity standard.
area_tolerance_acres <- 0.01

nlcd_file <- file.path(
  original_dir,
  as.character(nlcd_year),
  paste0("Annual_NLCD_LndCov_", nlcd_year, "_CU_C1V2.tif")
)


###############################################################################
## 🔹 3. Confirm required inputs exist ----
###############################################################################

if (!file.exists(nlcd_file)) {
  stop(
    "Annual NLCD raster was not found at: ",
    nlcd_file
  )
}

if (!file.exists(landscape_file)) {
  stop(
    "Landscape extent GeoPackage was not found at: ",
    landscape_file
  )
}


###############################################################################
## 🔹 4. Read spatial data ----
###############################################################################

nlcd <- rast(nlcd_file)

landscape_extents <- st_read(
  landscape_file,
  layer = landscape_layer,
  quiet = TRUE
)

message("NLCD raster:")
print(nlcd)

message("Landscape extents:")
print(landscape_extents)


###############################################################################
## 🔍 5. Basic Landscape-Extent QA ----
###############################################################################
# ⭐ Why this matters:
# The current spatial inventory contains 104 management areas, each with four
# nested analysis extents. A change in inventory size is flagged for review;
# missing or duplicate extent identifiers prevent valid comparisons.

required_fields <- c(
  "management_area",
  "scale"
)

missing_fields <- setdiff(
  required_fields,
  names(landscape_extents)
)

if (length(missing_fields) > 0) {
  stop(
    "Landscape extent file is missing required fields: ",
    paste(missing_fields, collapse = ", ")
  )
}

expected_scales <- c(
  "Management Area",
  "5 Miles",
  "10 Miles",
  "15 Miles"
)

if (anyNA(landscape_extents$management_area) || anyNA(landscape_extents$scale)) {
  stop("Missing management area or scale identifiers.")
}

n_management_areas <- landscape_extents %>%
  st_drop_geometry() %>%
  distinct(management_area) %>%
  nrow()

message("Management areas found: ", n_management_areas)

if (n_management_areas != 104) {
  warning(
    "Expected 104 management areas, but found ",
    n_management_areas,
    "."
  )
}

observed_scales <- sort(
  unique(landscape_extents$scale)
)

if (!setequal(observed_scales, expected_scales)) {
  stop(
    "Unexpected landscape scales were found: ",
    paste(observed_scales, collapse = ", ")
  )
}

expected_rows <- n_management_areas * length(expected_scales)

if (nrow(landscape_extents) != expected_rows) {
  stop(
    "Expected ",
    expected_rows,
    " management-area/scale polygons, but found ",
    nrow(landscape_extents),
    "."
  )
}

duplicate_extent_check <- landscape_extents %>%
  st_drop_geometry() %>%
  count(
    management_area,
    scale
  ) %>%
  filter(n != 1)

if (nrow(duplicate_extent_check) > 0) {
  print(duplicate_extent_check)
  stop(
    "Each management area must have exactly one polygon for each analysis scale."
  )
}

message(
  "QA passed: ",
  n_management_areas,
  " management areas × 4 scales = ",
  nrow(landscape_extents),
  " landscape polygons."
)


###############################################################################
## 🌐 6. Match Landscape CRS to NLCD ----
###############################################################################
# ⭐ Why this matters:
# Transforming polygons rather than the categorical raster preserves the
# original NLCD grid and avoids resampling land-cover classes.

landscape_nlcd_crs <- landscape_extents %>%
  st_transform(
    crs(nlcd)
  ) %>%
  st_make_valid()

if (any(st_is_empty(landscape_nlcd_crs)) ||
    any(is.na(st_is_valid(landscape_nlcd_crs))) ||
    any(!st_is_valid(landscape_nlcd_crs))) {
  stop(
    "Invalid landscape polygons remain after CRS transformation."
  )
}


###############################################################################
## ✂️ 7. Crop NLCD to Statewide Analysis Footprint ----
###############################################################################
# ⭐ Why this matters:
# Cropping to the bounding rectangle reduces the raster extent without
# changing cell alignment. Individual polygons define the extracted acreage.

# The full standardized landscape extents are used so cross-state portions of
# 15-mi buffers are retained wherever Annual NLCD data are available.

analysis_footprint <- st_as_sfc(st_bbox(landscape_nlcd_crs))

nlcd_crop <- crop(
  nlcd,
  vect(st_as_sf(analysis_footprint)),
  snap = "out"
)

message(
  "NLCD cropped to the statewide Wildlife Division analysis footprint."
)



###############################################################################
# PHASE 2 — CLASSIFICATION AND ORIGINAL-CLASS EXTRACTION ----
###############################################################################

###############################################################################
## 🔹 8. Define broad NLCD land-cover classes ----
###############################################################################

# PURPOSE
# -------
# Establish broad analytical land-cover groups that are relevant
# to Wildlife Division stewardship and provide a foundation for
# future integration of NLCD, MiFI, and management activity data.
#
# These groups describe mapped land cover rather than land use,
# management intent, natural community type, or ecological condition.
#
# Broad cover groups:
#
#   1 = Water
#   2 = Developed
#   3 = Forest
#   4 = Cropland
#   5 = Other
#   6 = Herbaceous Open Cover
#   7 = Wetland
#
# Herbaceous Open Cover combines:
#
#   71 = Grassland/Herbaceous
#   81 = Pasture/Hay
#
# This grouping emphasizes broadly similar vegetation structure
# regardless of land use or management intent.
#
# Other combines relatively minor cover classes for this broad-scale
# assessment. This does not imply limited ecological importance.
#
# Water is retained for mapping and acreage summaries but excluded
# from terrestrial percent-composition calculations.
#
# Original NLCD classifications are retained for validation and
# future refinement of the analytical crosswalk.

nlcd_crosswalk <- tibble::tribble(
  ~nlcd_class, ~nlcd_name,                     ~cover_group,             ~cover_code,
  11,          "Open Water",                   "Water",                    1,
  12,          "Perennial Ice/Snow",           "Other",                    5,

  21,          "Developed, Open Space",        "Developed",                2,
  22,          "Developed, Low Intensity",     "Developed",                2,
  23,          "Developed, Medium Intensity",  "Developed",                2,
  24,          "Developed, High Intensity",    "Developed",                2,

  31,          "Barren Land",                  "Other",                    5,

  41,          "Deciduous Forest",             "Forest",                   3,
  42,          "Evergreen Forest",             "Forest",                   3,
  43,          "Mixed Forest",                 "Forest",                   3,

  52,          "Shrub/Scrub",                  "Other",                    5,

  71,          "Grassland/Herbaceous",         "Herbaceous Open Cover",    6,
  81,          "Pasture/Hay",                  "Herbaceous Open Cover",    6,

  82,          "Cultivated Crops",             "Cropland",                 4,

  90,          "Woody Wetlands",               "Wetland",                  7,
  95,          "Emergent Herbaceous Wetlands", "Wetland",                  7
)

# Standard display order

cover_group_order <- c(
  "Forest",
  "Wetland",
  "Herbaceous Open Cover",
  "Cropland",
  "Developed",
  "Other",
  "Water"
)

# Focal cover groups for staff-facing evidence
#
# These groups reflect the habitat-management emphasis of prior Wildlife
# Division Metrics and MiFI analyses. Developed and Other provide landscape
# context but are not focal evidence groups. Cropland is retained separately
# from herbaceous cover because cultivated crops represent a distinct cover
# class. Invasive species management is not a discrete NLCD cover class.

focal_cover_groups <- c(
  "Forest",
  "Wetland",
  "Herbaceous Open Cover",
  "Cropland"
)

# Groups included in terrestrial calculations

terrestrial_cover_groups <- setdiff(
  cover_group_order,
  "Water"
)


###############################################################################
## 📏 9. Verify raster area units and landscape nesting ----
###############################################################################
# ⭐ Why this matters:
# Subtraction of management-area acreage is only valid for nested extents.
# The projected equal-area NLCD grid permits fractional-cell area calculations.

raster_crs <- st_crs(crs(nlcd_crop))
if (is.lonlat(nlcd_crop) || !raster_crs$units_gdal %in% c("metre", "meter", "m") ||
    !grepl("Albers|equal.area", raster_crs$wkt, ignore.case = TRUE)) {
  stop("Expected a projected, metre-based equal-area NLCD grid.")
}
cell_area_acres <- prod(res(nlcd_crop)) / 4046.8564224
names(nlcd_crop) <- "value"
# Remove category labels so extraction returns original numeric class codes.
if (is.factor(nlcd_crop)) levels(nlcd_crop) <- NULL

landscape_nlcd_crs <- landscape_nlcd_crs %>%
  mutate(landscape_id = row_number())
landscape_reference <- landscape_nlcd_crs %>%
  st_drop_geometry() %>%
  select(landscape_id, management_area, scale)

nesting_check <- map_dfr(unique(landscape_reference$management_area), function(area) {
  ext <- landscape_nlcd_crs[landscape_nlcd_crs$management_area == area, ]
  ext <- ext[match(expected_scales, ext$scale), ]
  map_dfr(2:length(expected_scales), function(i) {
    outside <- st_difference(st_geometry(ext[i - 1, ]), st_geometry(ext[i, ]))
    tibble::tibble(management_area = area, inner_scale = expected_scales[i - 1],
                   outer_scale = expected_scales[i],
                   outside_acres = sum(as.numeric(st_area(outside))) / 4046.8564224)
  })
})
write_csv(nesting_check, file.path(qa_dir, paste0("NLCD_Nesting_QA_", nlcd_year, ".csv")))
if (any(nesting_check$outside_acres > area_tolerance_acres)) {
  stop("Landscape extents are not nested. Review the nesting QA table.")
}

###############################################################################
## 🔍 10. Extract original NLCD class acreage statewide ----
###############################################################################
# ⭐ Why this matters:
# Retain the original classes once, allowing later crosswalk revisions without
# another spatial extraction. Fractional cell coverage is used at boundaries.
# Cache identity depends on source file contents and extraction method version,
# not the broad crosswalk. Delete the cache or set reuse_extraction <- FALSE
# to force extraction. The source files are assumed to be static snapshots.

cache_file <- file.path(cache_dir, paste0("NLCD_Original_Extraction_", nlcd_year, ".rds"))
cache_key <- list(method = "original_fraction_v1", year = nlcd_year,
                  layer = landscape_layer,
                  fingerprints = unname(tools::md5sum(c(nlcd_file, landscape_file))),
                  reference = landscape_reference,
                  cell_area_acres = cell_area_acres,
                  packages = sapply(c("terra", "sf", "exactextractr"),
                                    function(x) as.character(packageVersion(x))))
cache <- if (reuse_extraction && file.exists(cache_file)) readRDS(cache_file) else NULL

extract_one_polygon <- function(i) {
  polygon <- landscape_nlcd_crs[i, ]
  extracted <- exact_extract(nlcd_crop, polygon, progress = FALSE)[[1]]
  if (nrow(extracted) == 0) {
    return(tibble::tibble(nlcd_class = numeric(), acres = numeric(),
                          landscape_id = integer()))
  }
  extracted %>%
    filter(!is.na(value)) %>%
    group_by(nlcd_class = value) %>%
    summarise(acres = sum(coverage_fraction * cell_area_acres), .groups = "drop") %>%
    mutate(landscape_id = rep(polygon$landscape_id, dplyr::n()))
}

if (!is.null(cache) && identical(cache$key, cache_key)) {
  original_extracted <- cache$data
  message("Reusing original-class extraction cache.")
} else {
  message("Extracting original NLCD classes for ", nrow(landscape_nlcd_crs), " extents.")
  original_extracted <- map_dfr(seq_len(nrow(landscape_nlcd_crs)), extract_one_polygon)
  saveRDS(list(key = cache_key, data = original_extracted), cache_file)
}

unmatched_classes <- setdiff(unique(original_extracted$nlcd_class), nlcd_crosswalk$nlcd_class)
if (length(unmatched_classes) > 0) {
  stop("Unmatched NLCD classes: ", paste(unmatched_classes, collapse = ", "))
}
stopifnot(all(is.finite(original_extracted$acres)), all(original_extracted$acres >= 0))

###############################################################################
## 📋 11. Complete original classes and calculate spatial coverage ----
###############################################################################
# A zero indicates no mapped cells of that class; inspect coverage separately.
# Unmapped acreage combines NoData and areas outside the raster footprint.
# It is not a measure of classification accuracy.
# The 99% threshold identifies extents for review rather than exclusion.
# Missing Canadian land and missing open water cannot be distinguished here.

nlcd_original <- landscape_reference %>%
  crossing(nlcd_crosswalk) %>%
  left_join(original_extracted, by = c("landscape_id", "nlcd_class")) %>%
  mutate(acres = replace_na(acres, 0), year = nlcd_year) %>%
  group_by(landscape_id) %>%
  mutate(nlcd_acres = sum(acres),
         terrestrial_acres = sum(acres[cover_group != "Water"]),
         percent_total = if_else(nlcd_acres > 0, 100 * acres / nlcd_acres, NA_real_),
         percent = case_when(cover_group != "Water" & terrestrial_acres > 0 ~
                               100 * acres / terrestrial_acres, TRUE ~ NA_real_)) %>%
  ungroup()

coverage_check <- landscape_reference %>%
  mutate(polygon_acres = as.numeric(st_area(landscape_nlcd_crs)) / 4046.8564224) %>%
  left_join(nlcd_original %>% distinct(landscape_id, nlcd_acres, terrestrial_acres),
            by = "landscape_id") %>%
  mutate(year = nlcd_year,
         unmapped_acres = polygon_acres - nlcd_acres,
         mapped_percent = 100 * nlcd_acres / polygon_acres,
         coverage_status = case_when(
           nlcd_acres <= 0 ~ "No mapped coverage",
           mapped_percent < coverage_review_threshold ~ "Review partial coverage",
           TRUE ~ "Above screening threshold"))
stopifnot(all(is.finite(coverage_check$polygon_acres)), all(coverage_check$polygon_acres > 0))
write_csv(coverage_check, file.path(qa_dir, paste0("NLCD_Spatial_Coverage_QA_", nlcd_year, ".csv")))
if (any(coverage_check$unmapped_acres < -area_tolerance_acres)) {
  stop("Mapped acreage exceeds polygon acreage. Review spatial coverage QA.")
}
coverage_check %>%
  count(scale, coverage_status) %>%
  as_tibble() %>%
  print(n = Inf)
if (any(coverage_check$mapped_percent < coverage_review_threshold)) {
  warning("Partial NLCD coverage detected. Inspect the spatial coverage QA table.")
}

# Surrounding coverage is assessed independently of the management area.
ma_coverage <- coverage_check %>% filter(scale == "Management Area") %>%
  select(management_area, ma_polygon_acres = polygon_acres, ma_mapped_acres = nlcd_acres)
surrounding_coverage <- coverage_check %>% filter(scale != "Management Area") %>%
  left_join(ma_coverage, by = "management_area") %>%
  mutate(surrounding_polygon_acres = polygon_acres - ma_polygon_acres,
         surrounding_mapped_acres = nlcd_acres - ma_mapped_acres,
         surrounding_mapped_percent = if_else(surrounding_polygon_acres > 0,
           100 * surrounding_mapped_acres / surrounding_polygon_acres, NA_real_))
write_csv(surrounding_coverage, file.path(qa_dir, paste0("NLCD_Surrounding_Coverage_QA_", nlcd_year, ".csv")))

###############################################################################
## 🌳 12. Aggregate Original Classes to Broad Analytical Cover Groups ----
###############################################################################
# ⭐ Why this matters:
# Aggregation after extraction preserves original-class acreage for future
# classification revisions without repeating spatial extraction.
cover_lookup <- nlcd_crosswalk %>% distinct(cover_code, cover_group)
nlcd_summary <- nlcd_original %>%
  group_by(landscape_id, management_area, scale, cover_code, cover_group) %>%
  summarise(acres = sum(acres), .groups = "drop")
stopifnot(nrow(nlcd_original) == nrow(landscape_reference) * nrow(nlcd_crosswalk))


###############################################################################
# PHASE 3 — LANDSCAPE METRICS AND NUMERICAL QA/QC ----
###############################################################################

###############################################################################
## 🔹 13. Calculate terrestrial percent composition ----
###############################################################################

# Total NLCD acreage includes all valid mapped land-cover classes,
# including Water.
#
# Terrestrial acreage excludes Water, consistent with the approach
# used in the MiFI Vegetative Cover Case Study (WLD Report 3753).
#
# Terrestrial composition is used for comparisons of vegetative
# cover across management areas and surrounding landscapes.
#
# Water acreage is retained but terrestrial percent composition
# is not calculated for Water.

nlcd_summary <- nlcd_summary %>%
  group_by(
    management_area,
    scale
  ) %>%
  mutate(

    # Total valid mapped NLCD acreage

    nlcd_acres = sum(
      acres,
      na.rm = TRUE
    ),

    # Terrestrial acreage excludes Water

    terrestrial_acres = sum(
      acres[cover_group != "Water"],
      na.rm = TRUE
    ),

    # Percent of total mapped area, including Water

    percent_total = case_when(
      nlcd_acres > 0 ~
        100 * acres / nlcd_acres,

      TRUE ~ NA_real_
    ),

    # Percent of terrestrial area, excluding Water

    percent = case_when(
      cover_group == "Water" ~
        NA_real_,

      terrestrial_acres > 0 ~
        100 * acres / terrestrial_acres,

      TRUE ~
        NA_real_
    )

  ) %>%
  ungroup() %>%
  mutate(
    year = nlcd_year
  )


###############################################################################
## 🔹 14. Composition QA ----
###############################################################################

# A. Check total and terrestrial percent composition.

percent_check <- nlcd_summary %>%
  group_by(
    management_area,
    scale
  ) %>%
  summarise(

    nlcd_acres = first(nlcd_acres),

    terrestrial_acres = first(terrestrial_acres),

    total_percent_sum = sum(
      percent_total,
      na.rm = TRUE
    ),

    terrestrial_percent_sum = sum(
      percent,
      na.rm = TRUE
    ),

    .groups = "drop"
  )

bad_percent_sums <- percent_check %>%
  filter(
    (
      nlcd_acres > 0 &
        abs(total_percent_sum - 100) > 0.01
    ) |
      (
        terrestrial_acres > 0 &
          abs(terrestrial_percent_sum - 100) > 0.01
      )
  )

if (nrow(bad_percent_sums) > 0) {

  print(bad_percent_sums)

  stop(
    "Total or terrestrial percentages do not sum to approximately 100%."
  )

} else {

  message(
    "QA passed: total and terrestrial percentages sum to approximately 100%."
  )
}

# Identify polygons without valid terrestrial coverage.

no_terrestrial_check <- percent_check %>%
  filter(
    terrestrial_acres <= 0
  )

if (nrow(no_terrestrial_check) > 0) {

  print(no_terrestrial_check)

  warning(
    "One or more landscape polygons contain no valid mapped terrestrial area."
  )
}


# B. Check that every polygon contains all broad cover groups.

expected_cover_groups <- nrow(
  cover_lookup
)

row_count_check <- nlcd_summary %>%
  count(
    management_area,
    scale
  ) %>%
  filter(
    n != expected_cover_groups
  )

if (
  nrow(row_count_check) > 0 |
  nrow(nlcd_summary) !=
  nrow(landscape_nlcd_crs) * expected_cover_groups
) {

  print(row_count_check)

  stop(
    "One or more polygons do not contain all broad cover groups."
  )
}

message(
  "QA passed: every management-area/scale combination contains all ",
  expected_cover_groups,
  " broad cover groups."
)


# C. Check terrestrial and total acreage across spatial scales.

scale_order <- c(
  "Management Area",
  "5 Miles",
  "10 Miles",
  "15 Miles"
)

area_growth_check <- nlcd_summary %>%
  distinct(
    management_area,
    scale,
    nlcd_acres,
    terrestrial_acres
  ) %>%
  mutate(
    scale = factor(
      scale,
      levels = scale_order
    )
  ) %>%
  arrange(
    management_area,
    scale
  ) %>%
  group_by(
    management_area
  ) %>%
  summarise(

    total_monotonic = all(
      diff(nlcd_acres) >= -0.01
    ),

    terrestrial_monotonic = all(
      diff(terrestrial_acres) >= -0.01
    ),

    .groups = "drop"

  ) %>%
  filter(
    !total_monotonic |
      !terrestrial_monotonic
  )

if (nrow(area_growth_check) > 0) {

  print(area_growth_check)

  stop(
    "Analyzed acreage did not increase monotonically across scales for ",
    nrow(area_growth_check),
    " management areas."
  )

} else {

  message(
    "QA passed: total and terrestrial acreage increase across spatial scales."
  )
}


# D. Check original-class acreage across nested extents.
original_growth_check <- nlcd_original %>%
  arrange(management_area, nlcd_class, match(scale, expected_scales)) %>%
  group_by(management_area, nlcd_class) %>%
  summarise(monotonic = all(diff(acres) >= -area_tolerance_acres), .groups = "drop")
if (any(!original_growth_check$monotonic)) {
  stop("Original-class acreage decreases across nested extents.")
}

# E. Check that Water has no terrestrial percent value.

water_check <- nlcd_summary %>%
  filter(
    cover_group == "Water",
    !is.na(percent)
  )

if (nrow(water_check) > 0) {

  stop(
    "Water was incorrectly included in terrestrial percent composition."
  )
}


###############################################################################
## 🔹 15. Save statewide composition table ----
###############################################################################

nlcd_composition_output <- nlcd_summary %>%
  select(
    management_area,
    scale,
    year,
    cover_group,
    acres,
    percent,
    percent_total,
    terrestrial_acres,
    nlcd_acres
  ) %>%
  arrange(
    management_area,
    factor(scale, levels = scale_order),
    match(cover_group, cover_group_order)
  )

composition_output_file <- file.path(
  tables_dir,
  paste0(
    "WLD_Annual_NLCD_Broad_Land_Cover_",
    nlcd_year,
    ".csv"
  )
)

write_csv(
  nlcd_composition_output,
  composition_output_file
)

message(
  "Statewide NLCD composition table saved: ",
  composition_output_file
)


###############################################################################
## 📋 16. Create Management-Area Reference Table ----
###############################################################################
# ⭐ Why this matters:
# The management-area values provide a common reference for all three broader
# scales, allowing comparisons against the same land base.

ma_reference <- nlcd_summary %>%
  filter(
    scale == "Management Area"
  ) %>%
  select(
    management_area,
    cover_group,
    ma_acres = acres,
    ma_percent = percent,
    ma_percent_total = percent_total,
    ma_nlcd_acres = nlcd_acres,
    ma_terrestrial_acres = terrestrial_acres
  )


###############################################################################
## 📊 17. Calculate Landscape Contribution ----
###############################################################################
# ⭐ Why this matters:
# Landscape contribution describes the share of mapped cover in the full
# landscape that occurs within the management area. It is a cover-specific
# percentage, not the percentage of the landscape occupied by the property.

# Landscape contribution =
#
#   cover acreage inside management area
#   -------------------------------------
#   cover acreage in full landscape
#
# Multiply the ratio by 100 to express contribution as a percentage.
#
# Full 5-, 10-, and 15-mi landscapes INCLUDE the management area.

nlcd_metrics <- nlcd_summary %>%
  filter(
    scale != "Management Area"
  ) %>%
  left_join(
    ma_reference,
    by = c(
      "management_area",
      "cover_group"
    )
  ) %>%
  mutate(
    landscape_contribution = case_when(
      cover_group == "Water" | ma_nlcd_acres <= 0 ~ NA_real_,
      acres > 0 ~ 100 * ma_acres / acres,
      TRUE ~ NA_real_
    )
  )


###############################################################################
## 📊 18. Calculate Surrounding-Landscape Composition ----
###############################################################################
# ⭐ Why this matters:
# Removing the management area from each full extent avoids comparing its
# composition with a landscape that already contains the same acreage.

# Subtract the management area from the full landscape. Retain both total
# mapped acreage and terrestrial acreage (excluding Water).
# Check negative differences BEFORE correcting minor numerical error.

nlcd_metrics <- nlcd_metrics %>%
  mutate(
    surrounding_cover_acres = acres - ma_acres,
    surrounding_total_acres = nlcd_acres - ma_nlcd_acres,
    surrounding_terrestrial_acres = terrestrial_acres - ma_terrestrial_acres
  )

negative_area_check <- nlcd_metrics %>%
  filter(
    surrounding_cover_acres < -0.01 |
      surrounding_total_acres < -0.01 |
      surrounding_terrestrial_acres < -0.01
  )

if (nrow(negative_area_check) > 0) {
  print(negative_area_check)
  stop("Unexpected negative surrounding-landscape acreage was found.")
}

# A comparison cannot be made if either extent has no mapped coverage.

nlcd_metrics <- nlcd_metrics %>%
  mutate(
    surrounding_cover_acres = if_else(
      nlcd_acres > 0 & ma_nlcd_acres > 0,
      pmax(surrounding_cover_acres, 0),
      NA_real_
    ),
    surrounding_total_acres = if_else(
      nlcd_acres > 0 & ma_nlcd_acres > 0,
      pmax(surrounding_total_acres, 0),
      NA_real_
    ),
    surrounding_terrestrial_acres = if_else(
      nlcd_acres > 0 & ma_nlcd_acres > 0,
      pmax(surrounding_terrestrial_acres, 0),
      NA_real_
    ),

    # Supplemental composition including Water.
    surrounding_percent_total = case_when(
      surrounding_total_acres > 0 ~
        100 * surrounding_cover_acres / surrounding_total_acres,
      TRUE ~ NA_real_
    ),

    # Primary terrestrial composition excluding Water.
    surrounding_percent = case_when(
      cover_group == "Water" ~ NA_real_,
      surrounding_terrestrial_acres > 0 ~
        100 * surrounding_cover_acres / surrounding_terrestrial_acres,
      TRUE ~ NA_real_
    )
  )


###############################################################################
## 📊 19. Calculate Relative Concentration ----
###############################################################################
# ⭐ Why this matters:
# Relative concentration describes proportional abundance, not spatial
# clustering or habitat quality. A ratio of 2 indicates twice the proportion
# of mapped terrestrial cover inside the area as outside.

# Relative concentration =
#
#   percent cover inside management area
#   ------------------------------------
#   percent cover in surrounding landscape outside management area
#
# Interpretation:
#
#   > 1  = proportionally more common inside the management area
#   = 1  = equally common inside and outside
#   < 1  = proportionally less common inside the management area

nlcd_metrics <- nlcd_metrics %>%
  mutate(
    relative_concentration = case_when(
      cover_group == "Water" ~ NA_real_,
      is.na(ma_percent) | is.na(surrounding_percent) ~ NA_real_,

      surrounding_percent > 0 ~
        ma_percent / surrounding_percent,

      ma_percent == 0 &
        surrounding_percent == 0 ~
        NA_real_,

      ma_percent > 0 &
        surrounding_percent == 0 ~
        Inf,

      TRUE ~
        NA_real_
    )
  )


###############################################################################
## 🔍 20. Comparative-Metric QA ----
###############################################################################
# ⭐ Why this matters:
# These checks evaluate internal numerical consistency, not classification
# accuracy or the ecological completeness of the source data.

# A. Landscape contribution should be between 0 and 100%.

bad_contribution <- nlcd_metrics %>%
  filter(
    !is.na(landscape_contribution),
    landscape_contribution < -0.0001 |
      landscape_contribution > 100.0001
  )

if (nrow(bad_contribution) > 0) {

  print(bad_contribution)

  stop(
    "Landscape contribution values outside the expected 0–100% range were found."
  )

} else {

  message(
    "QA passed: landscape contribution values are within 0–100%."
  )
}


# B. Surrounding-landscape area should not be negative.

bad_surrounding <- nlcd_metrics %>%
  filter(
    surrounding_cover_acres < -0.01 |
      surrounding_total_acres < -0.01
  )

if (nrow(bad_surrounding) > 0) {

  print(bad_surrounding)

  stop(
    "Negative surrounding-landscape acreage values were found."
  )

} else {

  message(
    "QA passed: surrounding-landscape acreage values are nonnegative."
  )
}


# C. Verify surrounding composition using both denominators.

surrounding_percent_check <- nlcd_metrics %>%
  group_by(management_area, scale) %>%
  summarise(
    surrounding_total_acres = first(surrounding_total_acres),
    surrounding_terrestrial_acres = first(surrounding_terrestrial_acres),
    total_percent_sum = sum(surrounding_percent_total, na.rm = TRUE),
    terrestrial_percent_sum = sum(surrounding_percent, na.rm = TRUE),
    .groups = "drop"
  )

bad_surrounding_percent <- surrounding_percent_check %>%
  filter(
    (surrounding_total_acres > 0 & abs(total_percent_sum - 100) > 0.01) |
      (surrounding_terrestrial_acres > 0 & abs(terrestrial_percent_sum - 100) > 0.01)
  )

if (nrow(bad_surrounding_percent) > 0) {
  print(bad_surrounding_percent)
  stop("Surrounding composition does not sum to approximately 100%.")
}

message("QA passed: surrounding composition sums to approximately 100%.")


###############################################################################
## 🔹 21. Add Management Area rows to final metrics ----
###############################################################################

# Management Area represents the 0-mi scale.
#
# Composition is available at this scale.
# Landscape contribution and relative concentration are not applicable because
# there is no broader landscape denominator.

ma_metrics <- nlcd_summary %>%
  filter(
    scale == "Management Area"
  ) %>%
  transmute(
    management_area,
    scale,
    year,
    cover_group,

    ma_acres = acres,
    ma_percent = percent,
    ma_percent_total = percent_total,
    ma_nlcd_acres = nlcd_acres,
    ma_terrestrial_acres = terrestrial_acres,

    landscape_acres = acres,
    landscape_percent = percent,
    landscape_percent_total = percent_total,
    landscape_nlcd_acres = nlcd_acres,
    landscape_terrestrial_acres = terrestrial_acres,

    surrounding_cover_acres = NA_real_,
    surrounding_total_acres = NA_real_,
    surrounding_terrestrial_acres = NA_real_,
    surrounding_percent_total = NA_real_,
    surrounding_percent = NA_real_,

    landscape_contribution = NA_real_,
    relative_concentration = NA_real_
  )


###############################################################################
## 🔹 22. Combine all four scales ----
###############################################################################

nlcd_metrics_final <- bind_rows(

  ma_metrics,

  nlcd_metrics %>%
    transmute(
      management_area,
      scale,
      year,
      cover_group,

      ma_acres,
      ma_percent,
      ma_percent_total,
      ma_nlcd_acres,
      ma_terrestrial_acres,

      landscape_acres = acres,
      landscape_percent = percent,
      landscape_percent_total = percent_total,
      landscape_nlcd_acres = nlcd_acres,
      landscape_terrestrial_acres = terrestrial_acres,

      surrounding_cover_acres,
      surrounding_total_acres,
      surrounding_terrestrial_acres,
      surrounding_percent_total,
      surrounding_percent,

      landscape_contribution,
      relative_concentration
    )

) %>%
  mutate(
    scale = factor(
      scale,
      levels = scale_order
    )
  ) %>%
  arrange(
    management_area,
    scale,
    match(cover_group, cover_group_order)
  )


###############################################################################
## 🔹 23. Save statewide metrics table ----
###############################################################################

metrics_output_file <- file.path(
  tables_dir,
  paste0(
    "WLD_Annual_NLCD_Landscape_Metrics_",
    nlcd_year,
    ".csv"
  )
)

write_csv(
  nlcd_metrics_final,
  metrics_output_file
)

message(
  "Statewide NLCD landscape metrics saved: ",
  metrics_output_file
)

###############################################################################
# PHASE 4 — STATEWIDE EVIDENCE STATEMENTS ----
###############################################################################

###############################################################################
## 🔹 24. Helper functions for staff-facing wording ----
###############################################################################

# Staff-facing evidence is organized by the same four spatial scales used
# throughout the Landscape Context Tool.
#
# Each scale should function as an independent, copy-ready evidence card.
# Staff can therefore review the same dataset at 0, 5, 10, or 15 miles and
# select the scale most relevant to the planning question.
#
# Terrestrial percentages are emphasized. Acreage remains available in the analytical
# tables but is not emphasized in the staff-facing NLCD summaries.


format_pct <- function(x) {
  case_when(
    is.na(x) ~ NA_character_,
    x > 0 & x < 0.1 ~ "less than 0.1%",
    TRUE ~ paste0(sprintf("%.1f", x), "%")
  )
}

cover_text <- function(x) {
  case_when(
    x == "Forest" ~ "forest cover",
    x == "Wetland" ~ "wetland cover",
    x == "Herbaceous Open Cover" ~ "herbaceous open cover",
    x == "Cropland" ~ "cropland",
    x == "Developed" ~ "developed cover",
    x == "Other" ~ "other cover",
    x == "Water" ~ "open water",
    TRUE ~ tolower(x)
  )
}

capitalize_first <- function(x) {
  paste0(toupper(substr(x, 1, 1)), substring(x, 2))
}


###############################################################################
## 📝 25. Build Statewide Evidence Statements ----
###############################################################################
# ⭐ Why this matters:
# This translates quantitative landscape-context metrics into consistent,
# copy-ready evidence statements that staff can incorporate into management
# area master plans.
#
# Landscape contribution is emphasized as the primary finding, supported by
# comparisons of land-cover composition and relative concentration.
#
# ❓ Question this helps answer:
# How does the management area contribute to the broader landscape, and how
# does its land-cover composition differ from its surroundings?


# EVIDENCE STRUCTURE
# ------------------
# Management Area (0 miles):
#
#   1) Management-area composition.
#
# 5-, 10-, and 15-mile landscapes:
#
#   1) Landscape contribution.
#   2) Relative concentration, supported by management-area and surrounding-
#      landscape composition.
#
# Landscape contribution uses the combined area of the management area and
# its surrounding landscape.
#
# Surrounding-landscape composition and relative concentration exclude the
# management area so conditions inside and outside are compared independently.
#
# All composition percentages are based on mapped terrestrial acreage.


nlcd_evidence <- nlcd_metrics_final %>%

  # Retain only the focal cover groups identified for staff-facing summaries.
  filter(
    cover_group %in% focal_cover_groups
  ) %>%

  mutate(

    # -------------------------------------------------------------------------
    # Define spatial scale and display order
    # -------------------------------------------------------------------------

    scale_order = case_when(
      scale == "Management Area" ~ 0,
      scale == "5 Miles"         ~ 5,
      scale == "10 Miles"        ~ 10,
      scale == "15 Miles"        ~ 15
    ),

    scale_title = as.character(scale),


    # -------------------------------------------------------------------------
    # Prepare display text
    # -------------------------------------------------------------------------

    cover_text_display = cover_text(
      cover_group
    ),

    cover_title = capitalize_first(
      cover_text_display
    ),

    ma_percent_display = format_pct(
      ma_percent
    ),

    surrounding_percent_display = format_pct(
      surrounding_percent
    ),

    contribution_display = format_pct(
      landscape_contribution
    ),


    # -------------------------------------------------------------------------
    # Prepare relative-concentration ratios
    # -------------------------------------------------------------------------

    # Ratios greater than one indicate that cover is proportionally more
    # abundant within the management area.
    #
    # Ratios between zero and one are inverted to describe how much more
    # concentrated the cover is in the surrounding landscape.
    #
    # Use "times" rather than the multiplication symbol for readability
    # in copy-ready master plan text.

    comparison_ratio_display = case_when(

      is.na(relative_concentration) ~
        NA_character_,

      is.infinite(relative_concentration) ~
        NA_character_,

      relative_concentration >= 1 ~
        sprintf("%.1f", relative_concentration),

      relative_concentration > 0 ~
        sprintf("%.1f", 1 / relative_concentration),

      TRUE ~
        NA_character_
    ),


    # -------------------------------------------------------------------------
    # Sentence 1: Landscape contribution
    # -------------------------------------------------------------------------

    # Lead with the management area's contribution to the broader landscape.
    #
    # Explicitly describe the geographic extent as the management area and
    # its surrounding landscape rather than relying on the reader to understand
    # the distinction between the full landscape and surrounding landscape.

    contribution_clause = case_when(

      # Landscape contribution is not applicable at the Management Area scale.
      scale == "Management Area" ~
        "",

      # Landscape contribution cannot be calculated.
      is.na(landscape_contribution) ~
        "",

      # Cover occurs in the broader landscape but not in the management area.
      landscape_contribution == 0 ~
        paste0(
          management_area,
          " does not contribute any mapped ",
          cover_text_display,
          " across the management area and its surrounding ",
          scale_order,
          "-mile landscape (landscape contribution)."
        ),

      # Standard landscape-contribution statement.
      TRUE ~
        paste0(
          management_area,
          if_else(landscape_contribution > 0 & landscape_contribution < 0.1,
                  " contributes ", " contributes approximately "),
          contribution_display,
          " of all mapped ",
          cover_text_display,
          " across the management area and its surrounding ",
          scale_order,
          "-mile landscape (landscape contribution)."
        )
    ),


    # -------------------------------------------------------------------------
    # Sentence 2: Relative concentration and supporting composition
    # -------------------------------------------------------------------------

    # Relative concentration provides context for landscape contribution by
    # describing whether cover is proportionally more or less abundant within
    # the management area than in its surroundings.
    #
    # Include the underlying composition percentages so the reader can
    # interpret the relative-concentration ratio alongside absolute proportions.

    concentration_clause = case_when(

      # Relative concentration is not applicable at the Management Area scale.
      scale == "Management Area" ~
        "",

      # Composition is unavailable for one or both geographic extents.
      is.na(ma_percent) | is.na(surrounding_percent) ~
        paste0(
          "Relative concentration could not be calculated at the ",
          scale_order,
          "-mile scale."
        ),

      # Cover was not detected inside or outside the management area.
      ma_percent == 0 & surrounding_percent == 0 ~
        paste0(
          cover_title,
          " was not detected within ",
          management_area,
          " or its surrounding ",
          scale_order,
          "-mile landscape."
        ),

      # Cover occurs outside the management area but not within it.
      ma_percent == 0 ~
        paste0(
          cover_title,
          " was not detected within the management area but represents ",
          surrounding_percent_display,
          " of mapped terrestrial acreage in the surrounding landscape."
        ),

      # Cover occurs within the management area but not outside it.
      surrounding_percent == 0 ~
        paste0(
          cover_title,
          " represents ",
          ma_percent_display,
          " of mapped terrestrial acreage within the management area ",
          "but was not detected in the surrounding landscape."
        ),

      # Cover is proportionally more concentrated within the management area.
      !is.na(relative_concentration) & relative_concentration > 1.05 ~
        paste0(
          cover_title,
          " is ",
          comparison_ratio_display,
          " times as concentrated within the management area (",
          ma_percent_display,
          " of mapped terrestrial acreage) as in the surrounding landscape (",
          surrounding_percent_display,
          ")."
        ),

      # Cover is proportionally more concentrated in the surrounding landscape.
      !is.na(relative_concentration) & relative_concentration < 0.95 ~
        paste0(
          cover_title,
          " is ",
          comparison_ratio_display,
          " times as concentrated in the surrounding landscape (",
          surrounding_percent_display,
          " of mapped terrestrial acreage) as within the management area (",
          ma_percent_display,
          ")."
        ),

      is.na(relative_concentration) ~ "Relative concentration could not be calculated.",

      # Cover occurs in approximately equal proportions inside and outside
      # the management area (ratio 0.95–1.05). This is a descriptive
      # communication threshold, not a statistical test.
      TRUE ~
        paste0(
          cover_title,
          " represents approximately the same proportion of mapped ",
          "terrestrial acreage within the management area (",
          ma_percent_display,
          ") as in the surrounding landscape (",
          surrounding_percent_display,
          ")."
        )
    ),


    # -------------------------------------------------------------------------
    # Assemble copy-ready evidence statements
    # -------------------------------------------------------------------------

    summary_text = case_when(

      # Management-area composition is unavailable.
      is.na(ma_percent) ~
        paste0(
          "Mapped terrestrial composition was unavailable for ",
          management_area,
          "."
        ),

      # Management Area scale: cover was not detected.
      scale == "Management Area" & ma_percent == 0 ~
        paste0(
          cover_title,
          " was not detected within ",
          management_area,
          "."
        ),

      # Management Area scale: report composition only.
      scale == "Management Area" ~
        paste0(
          if_else(ma_percent > 0 & ma_percent < 0.1, "Less than 0.1%",
                  paste0("Approximately ", ma_percent_display)),
          " of mapped terrestrial acreage within ",
          management_area,
          " is classified as ",
          cover_text_display,
          "."
        ),

      # Surrounding-landscape composition is unavailable.
      is.na(surrounding_percent) ~
        trimws(
          paste(
            contribution_clause,
            concentration_clause
          )
        ),

      # Cover was not detected anywhere in the full landscape.
      ma_percent == 0 & surrounding_percent == 0 ~
        concentration_clause,

      # Standard two-sentence evidence statement:
      #
      #   1) Landscape contribution.
      #   2) Relative concentration and supporting composition.
      TRUE ~
        trimws(
          paste(
            contribution_clause,
            concentration_clause
          )
        )
    )
  ) %>%


  # ---------------------------------------------------------------------------
  # Retain fields needed for staff-facing evidence
  # ---------------------------------------------------------------------------

  select(
    management_area,
    year,
    scale,
    scale_order,
    scale_title,
    cover_group,

    # Supporting numerical values.
    ma_percent,
    surrounding_percent,
    relative_concentration,
    landscape_contribution,

    # Copy-ready evidence statement.
    summary_text
  ) %>%

  # Maintain consistent spatial-scale and cover-group order.
  arrange(
    management_area,
    scale_order,
    match(
      cover_group,
      focal_cover_groups
    )
  )


# Review the complete evidence table.
print(nlcd_evidence %>% count(scale, cover_group), n = Inf)


# Confirm that all four focal cover groups are represented at all four scales.
# Expected result: 4 focal cover groups × 4 spatial scales per management area.

stopifnot(
  nrow(nlcd_evidence) == n_management_areas * length(expected_scales) * length(focal_cover_groups),
  !anyNA(nlcd_evidence$summary_text),
  all(nzchar(nlcd_evidence$summary_text))
)


###############################################################################
# PHASE 5 — INSPECTION AND STATEWIDE OUTPUTS ----
###############################################################################

###############################################################################
## 🔎 26. Inspect a selected management area ----
###############################################################################
# The selected area is an inspection example, not a separate analytical workflow.
stopifnot(example_management_area %in% landscape_reference$management_area)
selected_metrics <- nlcd_metrics_final %>% filter(management_area == example_management_area)
selected_original <- nlcd_original %>% filter(management_area == example_management_area)
selected_evidence <- nlcd_evidence %>% filter(management_area == example_management_area)
print(selected_metrics, n = Inf, width = Inf)
print(selected_original %>% filter(scale == "Management Area", acres > 0), n = Inf)
for (extent in expected_scales) {
  message("----- ", extent, " -----")
  statements <- selected_evidence %>% filter(scale == extent)
  cat(paste(statements$summary_text, collapse = "\n\n"), "\n")
}
coverage_check %>%
  filter(management_area == example_management_area) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)
###############################################################################
## 💾 27. Export statewide evidence, original classes, and QA/QC ----
###############################################################################
write_csv(nlcd_original, file.path(tables_dir, paste0("WLD_Annual_NLCD_Original_Classes_", nlcd_year, ".csv")))
write_csv(nlcd_crosswalk, file.path(tables_dir, "NLCD_Classification_Crosswalk.csv"))
write_csv(nlcd_evidence, file.path(tables_dir, paste0("WLD_Annual_NLCD_Card_Evidence_", nlcd_year, ".csv")))
write_csv(percent_check, file.path(qa_dir, paste0("NLCD_Composition_QA_", nlcd_year, ".csv")))
write_csv(surrounding_percent_check, file.path(qa_dir, paste0("NLCD_Surrounding_Composition_QA_", nlcd_year, ".csv")))
write_csv(original_growth_check, file.path(qa_dir, paste0("NLCD_Original_Class_Growth_QA_", nlcd_year, ".csv")))
message("Statewide analysis complete: ", nrow(nlcd_evidence), " evidence statements.")


###############################################################################
# PHASE 6 — SELECTED OR STATEWIDE MANAGEMENT-AREA MAPS ----
###############################################################################

###############################################################################
## 🗂 28. Define map inventory and cache identity ----
###############################################################################
# ⭐ Why this matters:
# Map filenames and cache identity are shared by selected-area and statewide
# runs. Existing files are not assumed current merely because they exist.

map_areas <- sort(unique(landscape_reference$management_area))
map_paths <- function(area_name) {
  stem <- paste0(gsub("[^A-Za-z0-9]+", "_", area_name),
                 "_Annual_NLCD_", nlcd_year, "_5_10_15_Mile_Context")
  list(png = file.path(map_output_dir, paste0(stem, ".png")),
       stamp = file.path(map_cache_dir, paste0(stem, ".rds")))
}
stopifnot(!anyDuplicated(vapply(map_areas, function(a) map_paths(a)$png, character(1))))
county_path <- file.path(processed_dir, "MI_Counties.gpkg")
map_packages <- c("terra", "sf", "ggplot2", "tidyterra", "ggspatial", "cowplot")

# Include the actual map-building code in the fingerprint, so future styling
# edits invalidate existing maps automatically.

build_nlcd_map <- function(area_name, preview = FALSE) {
  # ------------------------------------------------------------
  # Select management-area landscape extents
  # ------------------------------------------------------------
  
  selected_management_area <- landscape_nlcd_crs %>%
    filter(
      management_area == area_name,
      scale == "Management Area"
    )
  
  
  selected_landscape_buffers <- landscape_nlcd_crs %>%
    filter(
      management_area == area_name,
      scale %in% c(
        "5 Miles",
        "10 Miles",
        "15 Miles"
      )
    ) %>%
    
    mutate(
      buffer_label = case_when(
        scale == "5 Miles"  ~ "5 miles",
        scale == "10 Miles" ~ "10 miles",
        scale == "15 Miles" ~ "15 miles"
      ),
      
      buffer_label = factor(
        buffer_label,
        levels = c(
          "5 miles",
          "10 miles",
          "15 miles"
        )
      )
    )
  
  
  selected_buffer_15 <- selected_landscape_buffers %>%
    filter(
      buffer_label == "15 miles"
    )
  
  
  # ------------------------------------------------------------
  # Crop and mask NLCD to the 15-mile landscape
  # ------------------------------------------------------------
  
  selected_buffer_15_vect <- terra::vect(
    selected_buffer_15
  )
  
  
  selected_nlcd_crop <- terra::crop(
    nlcd_crop,
    selected_buffer_15_vect,
    snap = "out"
  )
  
  
  selected_nlcd_landscape <- terra::mask(
    terra::classify(selected_nlcd_crop, rcl, others = NA),
    selected_buffer_15_vect
  )
  
  
  # ------------------------------------------------------------
  # Attach staff-facing category labels
  # ------------------------------------------------------------
  
  nlcd_map_category_order <- cover_group_order
  
  nlcd_map_levels <- nlcd_crosswalk %>%
    select(value = cover_code, category = cover_group) %>%
    distinct() %>%
    arrange(value) %>%
    as.data.frame()
  
  levels(selected_nlcd_landscape) <- nlcd_map_levels
  
  
  # ------------------------------------------------------------
  ### Define standard NLCD colors ----
  # ------------------------------------------------------------
  
  nlcd_map_colors <- c(
    "Forest" = "#244C32",
    "Wetland" = "#509EAA",
    "Herbaceous Open Cover" = "#A8C66C",
    "Cropland" = "#EDE3C5",
    "Developed" = "#D6604D",
    "Other" = "#D9D9D9",
    "Water" = "#28639A"
  )
  
  stopifnot(setequal(names(nlcd_map_colors), cover_group_order))
  
  
  # ------------------------------------------------------------
  ### Define standard boundary styles ----
  # ------------------------------------------------------------
  
  # Landscape boundaries are secondary spatial references at 5-mile intervals.
  # A shared line style supports a single legend entry without a buffer halo.
  buffer_line_color <- "#000000"
  buffer_line_width <- 0.70
  buffer_line_type  <- "longdash"
  
  # Management-area boundary
  
  ma_line_color <- "#000000"
  ma_line_width <- 0.70
  ma_line_type  <- "solid"
  
  ma_halo_color <- "#FFFFFF"
  ma_halo_width <- 1.0
  
  
  
  # ------------------------------------------------------------
  # Create statewide location point
  # ------------------------------------------------------------
  
  selected_inset_point <- selected_management_area %>%
    
    sf::st_union() %>%
    
    sf::st_as_sf() %>%
    
    sf::st_point_on_surface()
  
  
  # ------------------------------------------------------------
  # Prepare management-area name
  # ------------------------------------------------------------
  
  map_management_area_name <- unique(
    selected_management_area$management_area
  )
  
  
  map_management_area_name_wrapped <- paste(
    strwrap(
      map_management_area_name,
      width = 20
    ),
    collapse = "\n"
  )
  
  
  # ------------------------------------------------------------
  # Define main-map extent
  # ------------------------------------------------------------
  
  # Match the Blueprint map by adding a small margin around the 15-mile extent.
  
  map_bbox <- sf::st_bbox(
    selected_buffer_15
  )
  
  
  map_width <-
    map_bbox[["xmax"]] -
    map_bbox[["xmin"]]
  
  
  map_height <-
    map_bbox[["ymax"]] -
    map_bbox[["ymin"]]
  
  
  map_padding_fraction <- 0.03
  
  
  main_map_xlim <- c(
    
    map_bbox[["xmin"]] -
      map_width *
      map_padding_fraction,
    
    map_bbox[["xmax"]] +
      map_width *
      map_padding_fraction
  )
  
  
  main_map_ylim <- c(
    
    map_bbox[["ymin"]] -
      map_height *
      map_padding_fraction,
    
    map_bbox[["ymax"]] +
      map_height *
      map_padding_fraction
  )
  
  
  ###############################################################################
  ## 🔹 29. Build management-area NLCD map components ----
  ###############################################################################
  
  
  # ============================================================
  ### MAIN MAP ----
  # ============================================================
  
  selected_nlcd_map <-
    ggplot2::ggplot() +
    
    
    # ----------------------------------------------------------
  # Broad NLCD classes
  # ----------------------------------------------------------
  
  tidyterra::geom_spatraster(
    data = selected_nlcd_landscape
  ) +
    
    
    # ----------------------------------------------------------
  # Landscape boundaries at 5-mile intervals (no halo)
  # ----------------------------------------------------------
  
  ggplot2::geom_sf(
    data = selected_landscape_buffers,
    fill = NA,
    color = buffer_line_color,
    linewidth = buffer_line_width,
    linetype = buffer_line_type,
    show.legend = FALSE
  ) +
    
    
    # ----------------------------------------------------------
  # Management-area boundary: black outline over solid white
  # ----------------------------------------------------------
  
  # Solid white underlying boundary
  
  ggplot2::geom_sf(
    data = selected_management_area,
    fill = NA,
    color = ma_halo_color,
    linewidth = ma_halo_width,
    linetype = "solid",
    show.legend = FALSE
  ) +
    
    # Black overlying boundary
    
    ggplot2::geom_sf(
      data = selected_management_area,
      fill = NA,
      color = ma_line_color,
      linewidth = ma_line_width,
      linetype = ma_line_type,
      show.legend = FALSE
    ) +
    
    
    # ----------------------------------------------------------
  # North arrow
  # ----------------------------------------------------------
  
  ggspatial::annotation_north_arrow(
    
    location = "tr",
    
    which_north = "true",
    
    height = grid::unit(
      0.50,
      "in"
    ),
    
    width = grid::unit(
      0.50,
      "in"
    ),
    
    pad_x = grid::unit(
      0.20,
      "in"
    ),
    
    pad_y = grid::unit(
      0.20,
      "in"
    ),
    
    style = ggspatial::north_arrow_fancy_orienteering
  ) +
    
    
    # ----------------------------------------------------------
  # NLCD colors
  # ----------------------------------------------------------
  
  ggplot2::scale_fill_manual(
    
    values = nlcd_map_colors,
    
    breaks = nlcd_map_category_order,
    
    drop = FALSE,
    
    na.translate = FALSE
  ) +
    
    
    # ----------------------------------------------------------
  # Map extent
  # ----------------------------------------------------------
  
  ggplot2::coord_sf(
    
    xlim = main_map_xlim,
    
    ylim = main_map_ylim,
    
    datum = NA,
    
    expand = FALSE
  ) +
    
    
    # ----------------------------------------------------------
  # Clean styling
  # ----------------------------------------------------------
  
  ggplot2::theme_void() +
    
    ggplot2::theme(
      
      legend.position = "none",
      
      plot.margin = ggplot2::margin(
        4,
        4,
        4,
        4
      )
    )
  
  
  # ============================================================
  ### MICHIGAN LOCATION INSET ----
  # ============================================================
  
  michigan_inset_map <-
    ggplot2::ggplot() +
    
    ggplot2::geom_sf(
      
      data = michigan_boundary_nlcd,
      
      fill = "grey97",
      
      color = "grey45",
      
      linewidth = 0.4
    ) +
    
    ggplot2::geom_sf(
      
      data = selected_inset_point,
      
      shape = 21,
      
      size = 3,
      
      fill = "black",
      
      color = "white",
      
      stroke = 0.4
    ) +
    
    ggplot2::coord_sf(
      datum = NA
    ) +
    
    ggplot2::theme_void() +
    
    ggplot2::theme(
      
      panel.border = ggplot2::element_rect(
        
        color = "grey45",
        
        fill = NA,
        
        linewidth = 0.4
      ),
      
      plot.margin = ggplot2::margin(
        3,
        3,
        3,
        3
      )
    )
  
  
  # ============================================================
  ### CUSTOM FIXED LEGEND ----
  # ============================================================
  
  legend_heading_size <- 4.5
  
  legend_item_size <- 3.8
  
  
  # ------------------------------------------------------------
  # NLCD legend data
  # ------------------------------------------------------------
  
  nlcd_legend_data <- tibble::tibble(
    
    category = factor(
      nlcd_map_category_order,
      levels = nlcd_map_category_order
    ),
    
    y = seq(
      from = 0.84,
      to = 0.30,
      length.out = length(nlcd_map_category_order)
    )
  )
  
  
  # ------------------------------------------------------------
  # Source text
  # ------------------------------------------------------------
  
  data_source_text <- paste0(
    
    "Source: ",
    nlcd_year,
    " Annual NLCD Collection 1.2,\n",
    "U.S. Geological Survey."
  )
  
  
  # ------------------------------------------------------------
  # Build custom legend
  # ------------------------------------------------------------
  
  custom_nlcd_legend <-
    ggplot2::ggplot() +
    
    
    # ----------------------------------------------------------
  # NLCD color swatches
  # ----------------------------------------------------------
  
  ggplot2::geom_rect(
    
    data = nlcd_legend_data,
    
    ggplot2::aes(
      
      xmin = 0.05,
      
      xmax = 0.16,
      
      ymin = y - 0.032,
      
      ymax = y + 0.032,
      
      fill = category
    ),
    
    color = NA
  ) +
    
    
    # ----------------------------------------------------------
  # NLCD category labels
  # ----------------------------------------------------------
  
  ggplot2::geom_text(
    
    data = nlcd_legend_data,
    
    ggplot2::aes(
      
      x = 0.21,
      
      y = y,
      
      label = category
    ),
    
    hjust = 0,
    
    size = legend_item_size
  ) +
    
    
    # ----------------------------------------------------------
  # Landscape-scale symbol and label
  # ----------------------------------------------------------
  
  ggplot2::annotate(
    "segment",
    x = 0.05,
    xend = 0.17,
    y = 0.10,
    yend = 0.10,
    color = buffer_line_color,
    linewidth = buffer_line_width,
    linetype = buffer_line_type
  ) +
    
    ggplot2::annotate(
      "text",
      x = 0.21,
      y = 0.10,
      label = "5-mile intervals",
      hjust = 0,
      size = legend_item_size
    ) +
    
    
    # ----------------------------------------------------------
  # Management-area line symbol
  # ----------------------------------------------------------
  
  ggplot2::annotate(
    "segment",
    x = 0.05,
    xend = 0.17,
    y = -0.10,
    yend = -0.10,
    color = ma_line_color,
    linewidth = ma_line_width,
    linetype = ma_line_type
  ) +
    
    
    # ----------------------------------------------------------
  # Management-area label
  # ----------------------------------------------------------
  
  ggplot2::annotate(
    
    "text",
    
    x = 0.21,
    
    y = -0.10,
    
    label = map_management_area_name_wrapped,
    
    hjust = 0,
    
    vjust = 1,
    
    size = legend_item_size
  ) +
    
    
    # ----------------------------------------------------------
  # Land-cover heading
  # ----------------------------------------------------------
  
  ggplot2::annotate(
    
    "text",
    
    x = 0.05,
    
    y = 0.96,
    
    label = "Land cover",
    
    hjust = 0,
    
    fontface = "bold",
    
    size = legend_heading_size
  ) +
    
    
    # ----------------------------------------------------------
  # Landscape-scale heading
  # ----------------------------------------------------------
  
  ggplot2::annotate(
    
    "text",
    
    x = 0.05,
    
    y = 0.20,
    
    label = "Landscape scale",
    
    hjust = 0,
    
    fontface = "bold",
    
    size = legend_heading_size
  ) +
    
    
    # ----------------------------------------------------------
  # Management-area heading
  # ----------------------------------------------------------
  
  ggplot2::annotate(
    
    "text",
    
    x = 0.05,
    
    y = 0.00,
    
    label = "Management area",
    
    hjust = 0,
    
    fontface = "bold",
    
    size = legend_heading_size
  ) +
    
    
    # ----------------------------------------------------------
  # Data source
  # ----------------------------------------------------------
  
  ggplot2::annotate(
    
    "text",
    
    x = 0.05,
    
    y = -0.37,
    
    label = data_source_text,
    
    hjust = 0,
    
    vjust = 1,
    
    size = 2.8,
    
    color = "grey35",
    
    lineheight = 1.05
  ) +
    
    
    # ----------------------------------------------------------
  # Apply NLCD colors
  # ----------------------------------------------------------
  
  ggplot2::scale_fill_manual(
    
    values = nlcd_map_colors,
    
    breaks = nlcd_map_category_order,
    
    drop = FALSE
  ) +
    
    
    # ----------------------------------------------------------
  # Fixed legend canvas
  # ----------------------------------------------------------
  
  ggplot2::coord_cartesian(
    
    xlim = c(
      0,
      1
    ),
    
    ylim = c(
      -0.53,
      1
    ),
    
    clip = "off"
  ) +
    
    ggplot2::theme_void() +
    
    ggplot2::theme(
      
      legend.position = "none",
      
      plot.margin = ggplot2::margin(
        4,
        6,
        4,
        4
      )
    )
  
  
  ###############################################################################
  ## 🔹 30. Assemble and save management-area NLCD map ----
  ###############################################################################
  
  # PURPOSE
  # -------
  # Combine the main NLCD map, Michigan inset, and fixed legend using the same
  # figure proportions as the existing Blueprint map.
  
  
  # ------------------------------------------------------------
  # Build fixed right-side information panel
  # ------------------------------------------------------------
  
  selected_nlcd_information_panel <-
    cowplot::plot_grid(
      
      michigan_inset_map,
      
      custom_nlcd_legend,
      
      ncol = 1,
      
      rel_heights = c(
        0.36,
        0.64
      ),
      
      align = "v"
    )
  
  
  # ------------------------------------------------------------
  # Combine map and information panel
  # ------------------------------------------------------------
  
  selected_nlcd_figure <-
    cowplot::plot_grid(
      
      selected_nlcd_map,
      
      selected_nlcd_information_panel,
      
      ncol = 2,
      
      rel_widths = c(
        0.74,
        0.26
      ),
      
      align = "h"
    )
  
  
  # ------------------------------------------------------------
  # Preview complete figure
  # ------------------------------------------------------------
  
  if (preview) print(selected_nlcd_figure)
  
  
  # ------------------------------------------------------------
  # Define output filename
  # ------------------------------------------------------------
  
  selected_nlcd_map_path <- map_paths(area_name)$png

  # ------------------------------------------------------------
  # Save final figure
  # ------------------------------------------------------------
  
  ggplot2::ggsave(
    filename = selected_nlcd_map_path,
    plot = selected_nlcd_figure,
    width = map_width_inches,
    height = map_height_inches,
    units = "in",
    dpi = map_dpi,
    bg = "white"
  )
  
  message(
    "Selected management-area NLCD map saved: ",
    selected_nlcd_map_path
  )
  
  
  invisible(selected_nlcd_map_path)
}

map_key <- NULL
if (file.exists(county_path) && all(vapply(map_packages, requireNamespace,
                                         logical(1), quietly = TRUE))) {
  map_key <- list(
    map_cache_version = "png_only_v1",
    extraction_key = cache_key,
    crosswalk = nlcd_crosswalk,
    category_order = cover_group_order,
    county_fingerprint = unname(tools::md5sum(county_path)),
    map_code = paste(deparse(body(build_nlcd_map)), collapse = "\n"),
    png_settings = c(map_width_inches, map_height_inches, map_dpi),
    packages = sapply(map_packages, function(x) as.character(packageVersion(x)))
  )
}

map_is_current <- function(area_name) {
  p <- map_paths(area_name)
  if (is.null(map_key) || !all(file.exists(unlist(p)))) return(FALSE)
  stamp <- tryCatch(readRDS(p$stamp), error = function(e) NULL)
  if (is.null(stamp)) return(FALSE)
  identical(stamp$key, map_key) &&
    identical(stamp$files, unname(tools::md5sum(p$png))) &&
    isTRUE(file.info(p$png)$size > 0)
}

if (make_map) {
  if (is.null(map_key)) stop("Mapping requires Michigan counties and all map packages listed in Section 28.")
  ###############################################################################
  ## 🔹 31. Prepare shared spatial inputs for mapping ----
  ###############################################################################
  
  # PURPOSE
  # -------
  # Prepare an Annual NLCD landscape-context map for the selected area using
  # the same cartographic structure as the existing Blueprint map.
  #
  # The map displays:
  #
  #   • broad NLCD land-cover classes;
  #   • 5-, 10-, and 15-mile landscape boundaries;
  #   • the selected management-area boundary;
  #   • a north arrow;
  #   • a Michigan location inset; and
  #   • a fixed right-side legend panel.
  #
  # This map provides the spatial component of landscape context:
  #
  #   How are the land-cover patterns arranged around the management area?
  
  
  # ------------------------------------------------------------
  # Required map packages
  # ------------------------------------------------------------
  
  library(ggplot2)
  library(tidyterra)
  library(ggspatial)
  library(cowplot)
  
  # Broad raster is needed only for cartography. Reclassify the selected extent
  # after cropping, rather than classifying the entire statewide raster.
  rcl <- nlcd_crosswalk %>% select(nlcd_class, cover_code) %>% as.matrix()
  
  
  # ------------------------------------------------------------
  # Read Michigan counties for the location inset
  # ------------------------------------------------------------
  
  county_path <- file.path(
    processed_dir,
    "MI_Counties.gpkg"
  )
  
  if (!file.exists(county_path)) {
    stop(
      "Michigan county layer was not found at: ",
      county_path
    )
  }
  
  
  mi_counties <- sf::st_read(
    dsn = county_path,
    layer = "MI_Counties",
    quiet = TRUE
  )
  
  
  # Transform counties to NLCD CRS and dissolve to one Michigan polygon
  
  mi_counties_nlcd_crs <- mi_counties %>%
    sf::st_transform(
      terra::crs(
        nlcd_crop
      )
    )
  
  
  michigan_boundary_nlcd <- mi_counties_nlcd_crs %>%
    sf::st_union() %>%
    sf::st_as_sf()
  
  

  #############################################################################
  ## 🔁 32. Generate selected or statewide maps ----
  #############################################################################
  target_areas <- if (map_all_areas) map_areas else example_management_area
  for (area_name in target_areas) {
    p <- map_paths(area_name)
    if (reuse_maps && map_is_current(area_name)) {
      message("Reusing current map: ", area_name)
      if (!map_all_areas) message("Cached PNG: ", p$png)
    } else {
      # Remove the previous stamp before rewriting the PNG.
      if (file.exists(p$stamp)) unlink(p$stamp)
      build_nlcd_map(area_name, preview = !map_all_areas)
      saveRDS(list(key = map_key,
                   files = unname(tools::md5sum(p$png))), p$stamp)
    }
  }
}

###############################################################################
# PHASE 7 — TOOL-READY OUTPUTS AND QA/QC ----
###############################################################################

###############################################################################
## 💾 33. Export lightweight evidence ----
###############################################################################
# Quarto needs only the text and identifiers, not the underlying spatial data.
# Coverage flags are separate from the evidence so the viewer can display a
# single warning per area/scale rather than repeating it for every cover group.

nlcd_tool_evidence <- nlcd_evidence %>%
  select(management_area, scale_order, scale_title, cover_group, summary_text)
write_csv(nlcd_tool_evidence, file.path(tool_dir, "Evidence.csv"))

nlcd_tool_coverage <- coverage_check %>%
  transmute(management_area, scale_title = as.character(scale), mapped_percent,
            coverage_note = if_else(mapped_percent < coverage_review_threshold,
              "Coverage limitation: This landscape extends beyond available NLCD coverage. Results describe only the mapped portion of the landscape.",
              ""))
write_csv(nlcd_tool_coverage, file.path(tool_dir, "Coverage.csv"))

###############################################################################
## 🔍 34. Validate and index tool-ready maps ----
###############################################################################
# Map paths are relative to Outputs/Tool_Ready/NLCD/ (the index directory).
# Quarto resolves them against that directory, not its working directory.
# PNGs remain in Outputs/Maps/NLCD/; no duplicate images are generated.
# A relative path is supplied only when the map matches current source data,
# map code and settings. Partial runs remain valid for inspection but are not
# declared ready for statewide Quarto integration.

nlcd_tool_map_index <- map_dfr(map_areas, function(area_name) {
  p <- map_paths(area_name)
  current <- map_is_current(area_name)
  tibble::tibble(management_area = area_name,
                 map_file = if (current) file.path("..", "..", "Maps", "NLCD", basename(p$png)) else NA_character_,
                 map_ready = current,
                 map_bytes = if (current) file.info(p$png)$size else NA_real_)
})
write_csv(nlcd_tool_map_index, file.path(tool_dir, "Map_Index.csv"))

stopifnot(nrow(nlcd_tool_evidence) == n_management_areas * 4 * length(focal_cover_groups),
          !anyDuplicated(nlcd_tool_evidence[c("management_area", "scale_order", "cover_group")]),
          !anyNA(nlcd_tool_evidence$summary_text),
          all(nzchar(nlcd_tool_evidence$summary_text)),
          nrow(nlcd_tool_map_index) == n_management_areas)

n_ready <- sum(nlcd_tool_map_index$map_ready)
message("Tool-ready evidence statements: ", nrow(nlcd_tool_evidence))
message("Current tool-ready maps: ", n_ready, " / ", n_management_areas)
message("Current PNG collection: ", round(sum(nlcd_tool_map_index$map_bytes, na.rm = TRUE) / 1e6, 2), " MB")
if (n_ready == n_management_areas) {
  message("NLCD tool-ready outputs are complete for the current inventory.")
} else if (make_map && map_all_areas) {
  stop("Statewide map generation incomplete. Review Map_Index.csv.")
} else {
  message("Partial map collection: set make_map and map_all_areas to TRUE for statewide export.")
}
