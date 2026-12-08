###############################################################################
###############################################################################

# 🗺 Landscape Context Analysis
# Midwest Conservation Blueprint — Statewide Conservation-Priority Analysis
#
# Supporting Analytical Workflow for:
# Michigan Department of Natural Resources
# Wildlife Division, Planning and Adaptation Section
# Author: Steven M. Gurney
# Last updated: 8 DECEMBER 2026

###############################################################################
###############################################################################

# PURPOSE
# -------
# Evaluate how Wildlife Division management areas relate to broader regional
# conservation priorities using the 2026 Midwest Conservation Blueprint.
#
# Four complementary measures describe:
#   1) Management-area composition.
#   2) Surrounding-landscape composition (excluding the management area).
#   3) Landscape contribution (share of feature acreage in the complete landscape).
#   4) Relative concentration (composition inside versus outside).
#
# Individual Blueprint classes are retained. Two overlapping priority measures
# are calculated: Medium + High + Highest, and High + Highest. Staff-facing
# summaries retain the selection used in the 1 December 2026 Quarto tool:
# both priority measures at the management-area scale and the broader measure
# at 5, 10, and 15 miles. Connectivity is displayed separately in maps.

# WORKFLOW
# --------
# Prepared Blueprint raster and standardized landscape extents
#       ↓
# Original-class fractional-cell acreage extraction and spatial coverage QA
#       ↓
# Individual and combined priority measures
#       ↓
# Composition, landscape contribution, and relative concentration
#       ↓
# Statewide evidence statements and analytical output tables
#       ↓
# Selected or statewide management-area maps
#       ↓
# Lightweight tool-ready evidence and index of publication PNG maps

# INPUTS
# ------
#   • Blueprint_2026_Michigan.tif (prepared categorical raster)
#   • WLD_Management_Area_Landscape_Extents.gpkg (shared with NLCD)
#   • MI_Counties.gpkg (location inset only)

# OUTPUTS
# -------
#   • Outputs/Tables/Blueprint/ — original classes, priority composition,
#       landscape metrics, feature definitions, card and sentence evidence.
#   • Outputs/QA_QC/Blueprint/ — nesting, coverage, composition, growth,
#       comparative metrics, and optional comparison with the old Quarto cache.
#   • Outputs/Intermediate/Blueprint/ — source-class extraction cache.
#   • Outputs/Maps/Blueprint/ — publication-quality PNG maps.
#   • Outputs/Tool_Ready/Blueprint/ — evidence, coverage notes, and PNG map index.

# IMPORTANT INTERPRETATION NOTES
# ------------------------------
# Complete landscapes INCLUDE the management area. Surrounding landscapes
# EXCLUDE the management area. The extents are nested, not separate rings.
#
# The denominator includes all nonmissing Blueprint classes, including classes
# not displayed in the map. Unlike NLCD, open water is not independently removed.
#
# The two combined priority measures overlap. Do not add them together or
# sum their percentages with individual classes. Connectivity is excluded from
# both combined priority measures, but its original class acreage is retained.
#
# Fractional-cell extraction replaces the original prototype and Quarto
# whole-cell crop/mask/frequency approach. Boundary cells contribute only
# their intersected area. This matches the NLCD method; original results may
# differ slightly. Cell equivalents are sums of coverage fractions, not counts
# of whole raster cells. Coverage QA evaluates mapped geographic coverage,
# not the accuracy of the source classifications.
# Acreage uses nominal projected cell area, as in the original Blueprint
# analysis. UTM area distortion is not corrected; coverage QA uses polygon
# area in the same projected CRS.
#
# The prepared Michigan raster may not cover complete interstate or international
# landscape extents. Unmapped cells do not enter the denominator. Inspect the
# coverage tables and compare the prepared raster footprint with the original
# regional product before interpreting cross-border results.
#
# These measures describe mapped conservation priorities, not ecological condition,
# demonstrated connectivity, or conservation outcomes. Interpretation remains
# with staff. Large concentration ratios can reflect scarce surrounding features.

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
library(readr)
library(janitor)
library(exactextractr)

# Mapping dependencies are loaded only when required.

###############################################################################
## 📁 2. File paths and analysis parameters ----
###############################################################################

# Relative paths are referenced to the R Project root.
processed_dir <- "Data/Processed"
blueprint_year <- 2026
blueprint_path <- file.path(processed_dir, "Blueprint_2026_Michigan.tif")
landscape_file <- file.path(processed_dir, "WLD_Management_Area_Landscape_Extents.gpkg")
landscape_layer <- "WLD_Landscape_Extents"
example_management_area <- "Maple River SGA"
make_map <- TRUE
map_all_areas <- TRUE
reuse_maps <- TRUE
map_width_inches <- 9
map_height_inches <- 5.75
map_dpi <- 300
reuse_extraction <- TRUE

# Optional regression check against the prior Quarto cache, if available.
# It is not an input to the new analysis and may contain stale results.
compare_legacy_cache <- TRUE
legacy_cache_path <- file.path(processed_dir, "Blueprint_Analysis_All_Management_Areas.rds")

output_dir <- "Outputs"
tables_dir <- file.path(output_dir, "Tables", "Blueprint")
qa_dir <- file.path(output_dir, "QA_QC", "Blueprint")
map_output_dir <- file.path(output_dir, "Maps", "Blueprint")
cache_dir <- file.path(output_dir, "Intermediate", "Blueprint")
tool_dir <- file.path(output_dir, "Tool_Ready", "Blueprint")
map_cache_dir <- file.path(cache_dir, "Map_Fingerprints")
for (folder in c(tables_dir, qa_dir, map_output_dir, cache_dir,
                 tool_dir, map_cache_dir)) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
}
coverage_review_threshold <- 99
area_tolerance_acres <- 0.01
percent_tolerance <- 0.01
square_meters_per_acre <- 4046.8564224

###############################################################################
## 🔹 3. Confirm required inputs exist ----
###############################################################################

for (path in c(blueprint_path, landscape_file)) {
  if (!file.exists(path)) stop("Required spatial input not found: ", path)
}

###############################################################################
## 🔹 4. Read spatial data ----
###############################################################################

blueprint_mi <- terra::rast(blueprint_path)
landscape_extents <- sf::st_read(landscape_file, layer = landscape_layer, quiet = TRUE)
print(blueprint_mi)
print(landscape_extents)
stopifnot(terra::nlyr(blueprint_mi) == 1L)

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
## 🌐 6. Match landscape CRS to Blueprint ----
###############################################################################
# ⭐ Why this matters:
# The saved landscape extents are the common spatial framework for all datasets.
# Reusing them avoids independently generating buffers for each analysis.

landscape_blueprint_crs <- landscape_extents %>%
  st_transform(terra::crs(blueprint_mi)) %>%
  st_make_valid()

if (any(st_is_empty(landscape_blueprint_crs)) ||
    anyNA(st_is_valid(landscape_blueprint_crs)) ||
    any(!st_is_valid(landscape_blueprint_crs))) {
  stop("Invalid or empty landscape geometries remain after CRS transformation.")
}

###############################################################################
## 🔍 7. Inspect raster grid and category metadata ----
###############################################################################
# The prepared raster and source category labels are retained from Quarto.
# Do not reproject categorical data or remove classes from the denominator.

raster_crs <- st_crs(terra::crs(blueprint_mi))
if (is.na(raster_crs) || terra::is.lonlat(blueprint_mi) ||
    !raster_crs$units_gdal %in% c("metre", "meter", "m")) {
  stop("Expected a projected, metre-based Blueprint raster. Inspect its CRS.")
}

# Retain the original Blueprint acreage convention: nominal projected cell
# area (900 m² for the 30-m grid), converted to acres. The native UTM grid
# is not equal-area, so these are projected-area estimates rather than
# distortion-corrected ground areas. Fractional extraction improves boundary
# representation without resampling the raster or introducing area weights.
cell_area_acres <- prod(terra::res(blueprint_mi)) / square_meters_per_acre
blueprint_category_table <- levels(blueprint_mi)[[1]] %>%
  janitor::clean_names()
if (!all(c("value", "descript") %in% names(blueprint_category_table))) {
  stop("Expected Blueprint category metadata with value and descript fields.")
}
blueprint_crosswalk <- blueprint_category_table %>%
  as_tibble() %>%
  transmute(blueprint_code = as.numeric(as.character(value)),
            blueprint_category = as.character(descript))
stopifnot(nrow(blueprint_crosswalk) > 0,
          !anyNA(blueprint_crosswalk),
          all(nzchar(blueprint_crosswalk$blueprint_category)),
          !anyDuplicated(blueprint_crosswalk$blueprint_code),
          !anyDuplicated(blueprint_crosswalk$blueprint_category))
print(blueprint_crosswalk, n = Inf)
message("Blueprint nominal projected cell acreage: ", cell_area_acres)

# Numeric copy for fractional-cell extraction and mapping. Original class
# labels are joined from the saved lookup, preserving source class codes.
blueprint_numeric <- blueprint_mi
if (is.factor(blueprint_numeric)) levels(blueprint_numeric) <- NULL
names(blueprint_numeric) <- "value"

# Crop to the common statewide analysis footprint without resampling.
# Retain all available source coverage within the complete landscape extents.
analysis_footprint <- st_as_sfc(st_bbox(landscape_blueprint_crs))
blueprint_crop <- terra::crop(blueprint_numeric,
                            terra::vect(st_as_sf(analysis_footprint)),
                            snap = "out")

###############################################################################
# PHASE 2 — CLASSIFICATION AND ORIGINAL-CLASS EXTRACTION ----
###############################################################################

###############################################################################
## 🔹 8. Define Blueprint priority measures ----
###############################################################################
# ⭐ Why this matters:
# Original classes are mutually exclusive; the combined priority measures are
# overlapping features. Aggregate original-class acreage, never ratios.

priority_categories <- c("Medium Conservation Priority",
                         "High Conservation Priority",
                         "Highest Conservation Priority")
high_priority_categories <- c("High Conservation Priority",
                              "Highest Conservation Priority")
connectivity_category <- "Connections Between Priority Areas"
broad_feature <- "Medium + High + Highest Conservation Priority"
high_feature <- "High + Highest Conservation Priority"
combined_features <- c(broad_feature, high_feature)
stopifnot(all(c(priority_categories, connectivity_category) %in%
                blueprint_crosswalk$blueprint_category))

priority_crosswalk <- bind_rows(
  tibble(feature = broad_feature, blueprint_category = priority_categories),
  tibble(feature = high_feature, blueprint_category = high_priority_categories)
)

###############################################################################
## 📏 9. Verify landscape nesting ----
###############################################################################
# Subtracting management-area acreage requires genuinely nested extents.

landscape_blueprint_crs <- landscape_blueprint_crs %>%
  mutate(landscape_id = row_number())
landscape_reference <- landscape_blueprint_crs %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  select(landscape_id, management_area, scale)
scale_order <- expected_scales

nesting_check <- map_dfr(unique(landscape_reference$management_area), function(area) {
  ext <- landscape_blueprint_crs[landscape_blueprint_crs$management_area == area, ]
  ext <- ext[match(expected_scales, ext$scale), ]
  map_dfr(2:length(expected_scales), function(i) {
    outside <- st_difference(st_geometry(ext[i - 1, ]), st_geometry(ext[i, ]))
    tibble(management_area = area, inner_scale = expected_scales[i - 1],
           outer_scale = expected_scales[i],
           outside_acres = sum(as.numeric(st_area(outside))) / square_meters_per_acre)
  })
})
write_csv(nesting_check, file.path(qa_dir, paste0("Blueprint_Nesting_QA_", blueprint_year, ".csv")))
if (any(nesting_check$outside_acres > area_tolerance_acres)) {
  stop("Landscape extents are not nested. Review the nesting QA table.")
}

###############################################################################
## 🔍 10. Extract original Blueprint class acreage statewide ----
###############################################################################
# ⭐ Why this matters:
# Extract original class acreage using fractional raster-cell coverage,
# matching the NLCD analytical method. Keep the source class codes and sum
# intersected cell fractions before aggregating priority groups. A class
# absent from a covered extent is zero; a completely unmapped extent has
# no meaningful composition denominator. The method fingerprint prevents
# reuse of a legacy whole-cell extraction cache.

cache_file <- file.path(cache_dir, paste0("Blueprint_Original_Extraction_", blueprint_year, ".rds"))
# Include category metadata sidecars if present, as well as the raster and GPKG.
raster_sidecars <- c(paste0(blueprint_path, ".aux.xml"),
                     paste0(blueprint_path, ".vat.dbf"),
                     paste0(tools::file_path_sans_ext(blueprint_path), ".aux.xml"))
source_files <- unique(c(blueprint_path, landscape_file,
                         raster_sidecars[file.exists(raster_sidecars)]))
cache_key <- list(method = "original_fraction_v1",
                  year = blueprint_year, layer = landscape_layer,
                  fingerprints = tools::md5sum(source_files),
                  reference = landscape_reference,
                  categories = blueprint_crosswalk,
                  cell_area_acres = cell_area_acres,
                  packages = sapply(c("terra", "sf", "exactextractr"),
                                    function(x) as.character(packageVersion(x))))
cache <- if (reuse_extraction && file.exists(cache_file)) {
  tryCatch(readRDS(cache_file), error = function(e) NULL)
} else NULL

extract_one_polygon <- function(i) {
  polygon <- landscape_blueprint_crs[i, ]
  empty_result <- tibble(blueprint_code = numeric(), cell_equivalents = numeric(),
                         acres = numeric(), landscape_id = integer())

  # A polygon outside the available raster footprint has no mapped acreage.
  e <- terra::ext(terra::vect(polygon))
  r <- terra::ext(blueprint_crop)
  if (e$xmax <= r$xmin || e$xmin >= r$xmax ||
      e$ymax <= r$ymin || e$ymin >= r$ymax) return(empty_result)

  extracted <- exact_extract(blueprint_crop, polygon, progress = FALSE)[[1]]
  if (is.null(extracted) || nrow(extracted) == 0L) return(empty_result)
  extracted %>%
    filter(!is.na(value), coverage_fraction > 0) %>%
    group_by(blueprint_code = value) %>%
    summarise(cell_equivalents = sum(coverage_fraction), .groups = "drop") %>%
    mutate(acres = cell_equivalents * cell_area_acres,
           landscape_id = rep(polygon$landscape_id, dplyr::n()))
}

if (!is.null(cache) && identical(cache$key, cache_key)) {
  original_extracted <- cache$data
  message("Reusing original Blueprint class extraction cache.")
} else {
  message("Extracting Blueprint classes for ", nrow(landscape_reference), " extents.")
  original_extracted <- map_dfr(seq_len(nrow(landscape_reference)), function(i) {
    tryCatch(extract_one_polygon(i), error = function(e) {
      stop("Extraction failed for ", landscape_reference$management_area[i], " / ",
           landscape_reference$scale[i], ": ", conditionMessage(e), call. = FALSE)
    })
  })
  saveRDS(list(key = cache_key, data = original_extracted), cache_file)
}
stopifnot(!anyNA(original_extracted$blueprint_code),
          all(is.finite(original_extracted$acres)), all(original_extracted$acres >= 0),
          all(is.finite(original_extracted$cell_equivalents)),
          all(original_extracted$cell_equivalents >= 0),
          !anyDuplicated(original_extracted[c("landscape_id", "blueprint_code")]))
unmatched <- setdiff(unique(original_extracted$blueprint_code), blueprint_crosswalk$blueprint_code)
if (length(unmatched)) stop("Unmatched Blueprint codes: ", paste(unmatched, collapse = ", "))

###############################################################################
## 📋 11. Complete original classes and evaluate mapped coverage ----
###############################################################################
# NoData and areas outside raster coverage are excluded from mapped acreage.
# Fractional-cell acreage and polygon acreage use the same projected CRS.
# The 99% threshold is a screening flag, not an exclusion criterion.

blueprint_original <- landscape_reference %>%
  crossing(blueprint_crosswalk) %>%
  left_join(original_extracted, by = c("landscape_id", "blueprint_code")) %>%
  mutate(cell_equivalents = replace_na(cell_equivalents, 0), acres = replace_na(acres, 0),
         year = blueprint_year) %>%
  group_by(landscape_id) %>%
  mutate(blueprint_acres = sum(acres),
         percent = if_else(blueprint_acres > 0, 100 * acres / blueprint_acres, NA_real_)) %>%
  ungroup()

coverage_check <- landscape_reference %>%
  mutate(polygon_acres = as.numeric(st_area(landscape_blueprint_crs)) / square_meters_per_acre) %>%
  left_join(blueprint_original %>% distinct(landscape_id, blueprint_acres), by = "landscape_id") %>%
  mutate(year = blueprint_year,
         unmapped_acres = polygon_acres - blueprint_acres,
         mapped_percent = 100 * blueprint_acres / polygon_acres,
         coverage_status = case_when(
           blueprint_acres <= 0 ~ "No mapped coverage",
           mapped_percent < coverage_review_threshold ~ "Review partial coverage",
           TRUE ~ "Above screening threshold"))
stopifnot(all(is.finite(coverage_check$polygon_acres)), all(coverage_check$polygon_acres > 0))
write_csv(coverage_check, file.path(qa_dir, paste0("Blueprint_Spatial_Coverage_QA_", blueprint_year, ".csv")))
if (any(coverage_check$unmapped_acres < -area_tolerance_acres)) {
  stop("Mapped Blueprint acreage exceeds polygon acreage. Review coverage QA.")
}
coverage_check %>% count(scale, coverage_status) %>% as_tibble() %>% print(n = Inf)
if (any(coverage_check$mapped_percent < coverage_review_threshold)) {
  warning("Potential partial Blueprint coverage. Review prepared raster and coverage QA.")
}
ma_coverage <- coverage_check %>% filter(scale == "Management Area") %>%
  select(management_area, ma_polygon_acres = polygon_acres, ma_mapped_acres = blueprint_acres)
surrounding_coverage <- coverage_check %>% filter(scale != "Management Area") %>%
  left_join(ma_coverage, by = "management_area") %>%
  mutate(surrounding_polygon_acres = polygon_acres - ma_polygon_acres,
         surrounding_mapped_acres = blueprint_acres - ma_mapped_acres,
         surrounding_mapped_percent = if_else(surrounding_polygon_acres > 0,
            100 * surrounding_mapped_acres / surrounding_polygon_acres, NA_real_))
write_csv(surrounding_coverage, file.path(qa_dir, paste0("Blueprint_Surrounding_Coverage_QA_", blueprint_year, ".csv")))

###############################################################################
## 🔹 12. Aggregate original classes into combined priority measures ----
###############################################################################
# Each combined feature uses the same total valid Blueprint acreage denominator.
# Do not use only the prioritized classes or subtract connectivity from totals.

blueprint_combined <- map_dfr(combined_features, function(current_feature) {
  members <- priority_crosswalk$blueprint_category[priority_crosswalk$feature == current_feature]
  blueprint_original %>%
    filter(blueprint_category %in% members) %>%
    group_by(landscape_id, management_area, scale, year, blueprint_acres) %>%
    summarise(cell_equivalents = sum(cell_equivalents), acres = sum(acres), .groups = "drop") %>%
    mutate(feature = current_feature, feature_type = "Combined priority")
})
blueprint_summary <- bind_rows(
  blueprint_original %>% transmute(landscape_id, management_area, scale, year,
    blueprint_acres, cell_equivalents, acres, feature = blueprint_category,
    feature_type = "Original class"),
  blueprint_combined
)

###############################################################################
# PHASE 3 — LANDSCAPE METRICS AND NUMERICAL QA/QC ----
###############################################################################

###############################################################################
## 🔹 13. Calculate percent composition ----
###############################################################################
# Equation 1 uses all mapped Blueprint acreage within the management area.
# Full-landscape composition is also retained for supplementary analyses.

blueprint_summary <- blueprint_summary %>%
  mutate(percent = if_else(blueprint_acres > 0, 100 * acres / blueprint_acres, NA_real_))
feature_order <- c(blueprint_crosswalk$blueprint_category, combined_features)

###############################################################################
## 🔍 14. Composition and acreage QA ----
###############################################################################
# Check original classes only when summing composition to 100%. Combined
# measures overlap and therefore must not be included in the sum.

percent_check <- blueprint_original %>% group_by(landscape_id, management_area, scale) %>%
  summarise(blueprint_acres = first(blueprint_acres),
            percent_sum = sum(percent, na.rm = TRUE), .groups = "drop")
write_csv(percent_check, file.path(qa_dir, paste0("Blueprint_Composition_QA_", blueprint_year, ".csv")))
stopifnot(all(abs(percent_check$percent_sum[percent_check$blueprint_acres > 0] - 100) <= percent_tolerance),
          nrow(blueprint_original) == nrow(landscape_reference) * nrow(blueprint_crosswalk),
          nrow(blueprint_summary) == nrow(landscape_reference) * length(feature_order),
          !anyDuplicated(blueprint_summary[c("landscape_id", "feature_type", "feature")]),
          all(blueprint_summary$acres <= blueprint_summary$blueprint_acres + area_tolerance_acres))

original_growth_check <- blueprint_original %>%
  arrange(management_area, blueprint_code, match(scale, expected_scales)) %>%
  group_by(management_area, blueprint_code, blueprint_category) %>%
  summarise(monotonic = all(diff(acres) >= -area_tolerance_acres), .groups = "drop")
write_csv(original_growth_check, file.path(qa_dir, paste0("Blueprint_Original_Class_Growth_QA_", blueprint_year, ".csv")))
if (any(!original_growth_check$monotonic)) {
  stop("Original-class acreage decreases across nested extents. Review extraction and geometry QA.")
}
priority_check <- blueprint_summary %>% filter(feature_type == "Combined priority") %>%
  select(landscape_id, feature, acres) %>% pivot_wider(names_from = feature, values_from = acres)
stopifnot(all(priority_check[[high_feature]] <= priority_check[[broad_feature]] + area_tolerance_acres))
message("QA passed: original-class composition, nesting growth, and combined-priority acreage.")

###############################################################################
## 💾 15. Save statewide composition table ----
###############################################################################

blueprint_composition_output <- blueprint_summary %>%
  select(management_area, scale, year, feature_type, feature, cell_equivalents,
         acres, percent, blueprint_acres) %>%
  arrange(management_area, match(scale, expected_scales), match(feature, feature_order))
write_csv(blueprint_composition_output,
          file.path(tables_dir, paste0("WLD_Blueprint_Composition_", blueprint_year, ".csv")))

###############################################################################
## 📋 16. Create management-area reference table ----
###############################################################################
# The management-area numerator and composition remain fixed at all scales.

ma_reference <- blueprint_summary %>% filter(scale == "Management Area") %>%
  select(management_area, feature_type, feature, ma_acres = acres,
         ma_percent = percent, ma_blueprint_acres = blueprint_acres)

###############################################################################
## 📊 17. Calculate landscape contribution ----
###############################################################################
# Equation 3: feature acreage inside MA / feature acreage in complete landscape.
# No mapped coverage or zero feature acreage in the complete landscape makes
# contribution undefined. At the management-area scale it is not applicable.

blueprint_metrics <- blueprint_summary %>% filter(scale != "Management Area") %>%
  left_join(ma_reference, by = c("management_area", "feature_type", "feature")) %>%
  mutate(landscape_contribution = case_when(
    ma_blueprint_acres > 0 & acres > 0 ~ 100 * ma_acres / acres,
    TRUE ~ NA_real_))

###############################################################################
## 📊 18. Calculate surrounding-landscape composition ----
###############################################################################
# Equation 2: subtract the corresponding management-area acreage from both
# numerator and denominator; multiply by 100 to retain percentage units.

blueprint_metrics <- blueprint_metrics %>%
  mutate(surrounding_feature_acres = acres - ma_acres,
         surrounding_total_acres = blueprint_acres - ma_blueprint_acres)
if (any(blueprint_metrics$surrounding_feature_acres < -area_tolerance_acres) ||
    any(blueprint_metrics$surrounding_total_acres < -area_tolerance_acres)) {
  stop("Unexpected negative surrounding-landscape acreage.")
}
blueprint_metrics <- blueprint_metrics %>%
  mutate(surrounding_feature_acres = if_else(blueprint_acres > 0 & ma_blueprint_acres > 0,
                                             pmax(surrounding_feature_acres, 0), NA_real_),
         surrounding_total_acres = if_else(blueprint_acres > 0 & ma_blueprint_acres > 0,
                                          pmax(surrounding_total_acres, 0), NA_real_),
         surrounding_percent = if_else(surrounding_total_acres > 0,
            100 * surrounding_feature_acres / surrounding_total_acres, NA_real_))

###############################################################################
## 📊 19. Calculate relative concentration ----
###############################################################################
# Equation 4: MA composition / surrounding composition (unitless).
# Match NLCD's zero-denominator conventions. A present feature with zero
# surrounding abundance has an unbounded ratio; both absent is undefined.

blueprint_metrics <- blueprint_metrics %>%
  mutate(relative_concentration = case_when(
    is.na(ma_percent) | is.na(surrounding_percent) ~ NA_real_,
    surrounding_percent > 0 ~ ma_percent / surrounding_percent,
    ma_percent > 0 & surrounding_percent == 0 ~ Inf,
    TRUE ~ NA_real_))

###############################################################################
## 🔍 20. Comparative-metric QA ----
###############################################################################
# Verify the mathematical identities and plausible ranges, without treating
# combined priority features as mutually exclusive classes.

surrounding_percent_check <- blueprint_metrics %>% filter(feature_type == "Original class") %>%
  group_by(management_area, scale) %>%
  summarise(surrounding_total_acres = first(surrounding_total_acres),
            percent_sum = sum(surrounding_percent, na.rm = TRUE), .groups = "drop")
write_csv(surrounding_percent_check,
          file.path(qa_dir, paste0("Blueprint_Surrounding_Composition_QA_", blueprint_year, ".csv")))
stopifnot(!any(abs(surrounding_percent_check$percent_sum - 100) > percent_tolerance &
                surrounding_percent_check$surrounding_total_acres > 0, na.rm = TRUE),
          all(blueprint_metrics$landscape_contribution >= -0.0001 &
                blueprint_metrics$landscape_contribution <= 100.0001, na.rm = TRUE),
          all(blueprint_metrics$surrounding_percent >= -0.0001 &
                blueprint_metrics$surrounding_percent <= 100.0001, na.rm = TRUE),
          all(blueprint_metrics$relative_concentration >= 0, na.rm = TRUE))

###############################################################################
## 🔹 21. Add management-area rows to final metrics ----
###############################################################################
# At the management-area scale, only composition is applicable.

ma_metrics <- blueprint_summary %>% filter(scale == "Management Area") %>%
  transmute(management_area, scale, year, feature_type, feature,
            ma_acres = acres, ma_percent = percent, ma_blueprint_acres = blueprint_acres,
            landscape_acres = acres, landscape_percent = percent,
            landscape_blueprint_acres = blueprint_acres,
            surrounding_feature_acres = NA_real_, surrounding_total_acres = NA_real_,
            surrounding_percent = NA_real_, landscape_contribution = NA_real_,
            relative_concentration = NA_real_)

###############################################################################
## 🔹 22. Combine all four scales ----
###############################################################################

blueprint_metrics_final <- bind_rows(
  ma_metrics,
  blueprint_metrics %>% transmute(management_area, scale, year, feature_type, feature,
    ma_acres, ma_percent, ma_blueprint_acres,
    landscape_acres = acres, landscape_percent = percent,
    landscape_blueprint_acres = blueprint_acres,
    surrounding_feature_acres, surrounding_total_acres, surrounding_percent,
    landscape_contribution, relative_concentration)
) %>%
  arrange(management_area, match(scale, expected_scales), match(feature, feature_order))
stopifnot(nrow(blueprint_metrics_final) == nrow(blueprint_summary))

###############################################################################
## 💾 23. Save statewide metrics table ----
###############################################################################

write_csv(blueprint_metrics_final,
          file.path(tables_dir, paste0("WLD_Blueprint_Landscape_Metrics_", blueprint_year, ".csv")))

###############################################################################
# PHASE 4 — STATEWIDE EVIDENCE STATEMENTS ----
###############################################################################

###############################################################################
## 🔹 24. Helper functions for staff-facing wording ----
###############################################################################
# Preserve the priority selections from Quarto while applying the clearer
# NLCD evidence conventions: explicit mapped denominator, contribution first,
# inside/outside percentages, inverse ratios, and zero/missing cases.

format_pct <- function(x) {
  case_when(is.na(x) ~ NA_character_, x > 0 & x < 0.1 ~ "less than 0.1%",
            TRUE ~ paste0(sprintf("%.1f", x), "%"))
}
priority_text <- function(x) {
  case_when(x == broad_feature ~ "Medium, High, or Highest Conservation Priority",
            x == high_feature ~ "High or Highest Conservation Priority",
            TRUE ~ x)
}

###############################################################################
## 📝 25. Build statewide evidence statements ----
###############################################################################
# ⭐ Why this matters:
# Each card stands on its own at the selected scale. At MA, report both
# combined priority measures; at broader scales, report contribution and
# concentration for the broader priority measure, as in the Quarto tool.
# Both priority measures and all original classes remain available at every
# scale in the metrics table.

blueprint_evidence <- blueprint_metrics_final %>%
  filter(feature_type == "Combined priority", scale == "Management Area" | feature == broad_feature) %>%
  mutate(
    scale_order = c(0, 5, 10, 15)[match(scale, expected_scales)],
    scale_title = as.character(scale),
    feature_text = priority_text(feature),
    ma_display = format_pct(ma_percent),
    surrounding_display = format_pct(surrounding_percent),
    contribution_display = format_pct(landscape_contribution),
    ratio_display = case_when(
      is.na(relative_concentration) | !is.finite(relative_concentration) ~ NA_character_,
      relative_concentration >= 1 ~ sprintf("%.1f", relative_concentration),
      relative_concentration > 0 ~ sprintf("%.1f", 1 / relative_concentration),
      TRUE ~ NA_character_),
    composition_statement = case_when(
      scale_order != 0 ~ "",
      is.na(ma_percent) ~ paste0("Mapped Blueprint composition was unavailable for ", management_area, "."),
      ma_percent == 0 ~ paste0("No mapped acreage within ", management_area, " is identified as ", feature_text, "."),
      TRUE ~ paste0(if_else(ma_percent < 0.1, "Less than 0.1%", paste0("Approximately ", ma_display)),
        " of mapped Blueprint acreage within ", management_area, " is identified as ", feature_text, ".")),
    contribution_statement = case_when(
      scale_order == 0 ~ "",
      is.na(landscape_contribution) & !is.na(ma_percent) & !is.na(surrounding_percent) &
        ma_percent == 0 & surrounding_percent == 0 ~
          paste0("No mapped ", feature_text, " acreage was detected across ", management_area,
                 " and its surrounding ", scale_order, "-mile landscape."),
      is.na(landscape_contribution) ~ paste0("Landscape contribution could not be calculated at the ", scale_order, "-mile scale."),
      landscape_contribution == 0 ~ paste0(management_area, " does not contribute any mapped ", feature_text,
        " acreage across the management area and its surrounding ", scale_order, "-mile landscape (landscape contribution)."),
      TRUE ~ paste0(management_area, if_else(landscape_contribution < 0.1, " contributes ", " contributes approximately "),
        contribution_display, " of all mapped ", feature_text,
        " acreage across the management area and its surrounding ", scale_order, "-mile landscape (landscape contribution).")),
    concentration_statement = case_when(
      scale_order == 0 ~ "",
      is.na(ma_percent) | is.na(surrounding_percent) ~
        paste0("Relative concentration could not be calculated at the ", scale_order, "-mile scale."),
      ma_percent == 0 & surrounding_percent == 0 ~
        paste0(feature_text, " lands were not detected within the management area or its surrounding landscape."),
      ma_percent == 0 ~ paste0(feature_text, " lands were not detected within the management area but represent ",
        surrounding_display, " of mapped Blueprint acreage in the surrounding landscape."),
      surrounding_percent == 0 ~ paste0(feature_text, " lands represent ", ma_display,
        " of mapped Blueprint acreage within the management area but were not detected in the surrounding landscape."),
      relative_concentration > 1.05 ~ paste0(feature_text, " lands are ", ratio_display,
        " times as concentrated within the management area (", ma_display,
        " of mapped Blueprint acreage) as in the surrounding landscape (", surrounding_display, ")."),
      relative_concentration < 0.95 ~ paste0(feature_text, " lands are ", ratio_display,
        " times as concentrated in the surrounding landscape (", surrounding_display,
        " of mapped Blueprint acreage) as within the management area (", ma_display, ")."),
      TRUE ~ paste0(feature_text, " lands represent approximately the same proportion of mapped Blueprint acreage within the management area (",
        ma_display, ") as in the surrounding landscape (", surrounding_display, ").")),
    summary_text = case_when(
      scale_order == 0 ~ composition_statement,
      !is.na(ma_percent) & !is.na(surrounding_percent) & ma_percent == 0 & surrounding_percent == 0 ~ contribution_statement,
      TRUE ~ trimws(paste(contribution_statement, concentration_statement)))
  ) %>%
  select(management_area, year, scale, scale_order, scale_title, feature,
         ma_percent, surrounding_percent, relative_concentration, landscape_contribution,
         composition_statement, contribution_statement, concentration_statement, summary_text) %>%
  arrange(management_area, scale_order, match(feature, combined_features))

# The 99% coverage screening threshold is a review flag, not an exclusion rule.
# Retain the warning separately so the Quarto interface can place it alongside
# the evidence rather than making it part of every copy-ready statement.
blueprint_evidence <- blueprint_evidence %>%
  left_join(coverage_check %>% select(management_area, scale, mapped_percent),
            by = c("management_area", "scale")) %>%
  left_join(ma_coverage %>% transmute(management_area,
              ma_mapped_percent = 100 * ma_mapped_acres / ma_polygon_acres), by = "management_area") %>%
  left_join(surrounding_coverage %>% select(management_area, scale, surrounding_mapped_percent),
            by = c("management_area", "scale")) %>%
  mutate(coverage_note = if_else(
    mapped_percent < coverage_review_threshold | ma_mapped_percent < coverage_review_threshold |
      coalesce(surrounding_mapped_percent < coverage_review_threshold, FALSE),
    "Coverage limitation: This landscape may extend beyond available Blueprint coverage. Results describe only mapped acreage.",
    ""))

# Keep the eight-row-per-area sentence structure used by the original Quarto
# browser interface, in addition to the five-row-per-area card table.
blueprint_evidence_browser <- bind_rows(
  blueprint_evidence %>% filter(scale_order == 0) %>%
    transmute(management_area, evidence_type = "Management-area composition", scale,
      buffer_miles = scale_order, sort_order = match(feature, combined_features),
      statement = composition_statement),
  blueprint_evidence %>% filter(scale_order > 0) %>%
    transmute(management_area, evidence_type = "Landscape contribution", scale,
      buffer_miles = scale_order, sort_order = scale_order * 10 + 1,
      statement = contribution_statement),
  blueprint_evidence %>% filter(scale_order > 0) %>%
    transmute(management_area, evidence_type = "Relative concentration", scale,
      buffer_miles = scale_order, sort_order = scale_order * 10 + 2,
      statement = concentration_statement)
) %>% arrange(management_area, sort_order)
stopifnot(nrow(blueprint_evidence) == n_management_areas * 5,
          nrow(blueprint_evidence_browser) == n_management_areas * 8,
          !anyNA(blueprint_evidence$summary_text), all(nzchar(blueprint_evidence$summary_text)),
          !anyNA(blueprint_evidence_browser$statement), all(nzchar(blueprint_evidence_browser$statement)))

###############################################################################
# PHASE 5 — INSPECTION AND STATEWIDE OUTPUTS ----
###############################################################################

###############################################################################
## 🔎 26. Inspect selected management area and optional legacy comparison ----
###############################################################################
# This is an inspection example, not a separate analysis. All results above
# are generated statewide regardless of the selected map area.

stopifnot(example_management_area %in% landscape_reference$management_area)
selected_metrics <- blueprint_metrics_final %>% filter(management_area == example_management_area)
selected_original <- blueprint_original %>% filter(management_area == example_management_area)
selected_evidence <- blueprint_evidence %>% filter(management_area == example_management_area)
print(selected_metrics, n = Inf, width = Inf)
print(selected_original %>% filter(scale == "Management Area", acres > 0), n = Inf)
for (extent in expected_scales) {
  message("----- ", extent, " -----")
  statements <- selected_evidence %>% filter(scale == extent)
  cat(paste(statements$summary_text, collapse = "\n\n"), "\n")
  if (any(nzchar(statements$coverage_note))) message(unique(statements$coverage_note[nzchar(statements$coverage_note)]))
}
coverage_check %>% filter(management_area == example_management_area) %>%
  as_tibble() %>% print(n = Inf, width = Inf)

# Compare both priority measures with the old Quarto analysis cache, if present.
# Differences can reflect revised spatial extents, previous cache staleness,
# the intentional fractional-cell change, or zero/missing conventions. Do not force agreement.
if (compare_legacy_cache && file.exists(legacy_cache_path)) {
  tryCatch({
    legacy <- readRDS(legacy_cache_path)
    legacy_metrics <- map_dfr(legacy, function(x) {
      bind_rows(x$priority_context, x$high_priority_context) %>%
        transmute(management_area, scale, feature,
                  old_ma_acres = management_area_acres,
                  old_landscape_acres = landscape_acres,
                  old_ma_percent = management_area_percent,
                  old_surrounding_percent = surrounding_feature_percent,
                  old_contribution = contribution_percent,
                  old_relative_concentration = relative_concentration,
                  old_present = TRUE)
    })
    current <- blueprint_metrics_final %>% filter(feature_type == "Combined priority") %>%
      select(management_area, scale, feature, ma_acres, landscape_acres, ma_percent,
             surrounding_percent, landscape_contribution, relative_concentration) %>%
      mutate(new_present = TRUE)
    stopifnot(!anyDuplicated(legacy_metrics[c("management_area", "scale", "feature")]))
    legacy_comparison <- full_join(current, legacy_metrics, by = c("management_area", "scale", "feature")) %>%
      mutate(ma_acres_difference = ma_acres - old_ma_acres,
             landscape_acres_difference = landscape_acres - old_landscape_acres,
             ma_percent_difference = ma_percent - old_ma_percent,
             surrounding_percent_difference = surrounding_percent - old_surrounding_percent,
             contribution_difference = landscape_contribution - old_contribution,
             concentration_difference = relative_concentration - old_relative_concentration)
    write_csv(legacy_comparison, file.path(qa_dir, paste0("Blueprint_Legacy_Cache_Comparison_", blueprint_year, ".csv")))
    message("Legacy Quarto comparison saved; review differences and unmatched rows.")
  }, error = function(e) warning("Optional legacy cache comparison unavailable: ", conditionMessage(e)))
}

###############################################################################
## 💾 27. Export statewide original classes, crosswalks, and evidence ----
###############################################################################

write_csv(blueprint_original, file.path(tables_dir, paste0("WLD_Blueprint_Original_Classes_", blueprint_year, ".csv")))
write_csv(blueprint_crosswalk, file.path(tables_dir, "Blueprint_Classification_Crosswalk.csv"))
write_csv(priority_crosswalk, file.path(tables_dir, "Blueprint_Priority_Crosswalk.csv"))
write_csv(blueprint_evidence, file.path(tables_dir, paste0("WLD_Blueprint_Card_Evidence_", blueprint_year, ".csv")))
write_csv(blueprint_evidence_browser, file.path(tables_dir, paste0("WLD_Blueprint_Sentence_Evidence_", blueprint_year, ".csv")))
message("Statewide analysis complete: ", nrow(blueprint_evidence), " evidence rows; ",
        nrow(blueprint_evidence_browser), " browser statements.")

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
                 "_Blueprint_", blueprint_year, "_5_10_15_Mile_Context")
  list(png = file.path(map_output_dir, paste0(stem, ".png")),
       stamp = file.path(map_cache_dir, paste0(stem, ".rds")))
}
stopifnot(!anyDuplicated(vapply(map_areas, function(a) map_paths(a)$png, character(1))))
county_path <- file.path(processed_dir, "MI_Counties.gpkg")
map_packages <- c("terra", "sf", "ggplot2", "tidyterra", "ggspatial", "cowplot")

# Only the three stronger priority classes and connectivity are displayed.
# Other mapped classes remain in the analytical denominator.
map_category_labels <- c(
  "Highest Conservation Priority" = "Highest Priority",
  "High Conservation Priority" = "High Priority",
  "Medium Conservation Priority" = "Medium Priority",
  "Connections Between Priority Areas" = "Connections"
)
blueprint_map_category_order <- unname(map_category_labels)
blueprint_map_levels <- blueprint_crosswalk %>%
  filter(blueprint_category %in% names(map_category_labels)) %>%
  transmute(value = blueprint_code,
            category = unname(map_category_labels[blueprint_category])) %>%
  arrange(value) %>% as.data.frame()
map_blueprint_values <- blueprint_map_levels$value


# Include the actual map-building code in the fingerprint, so future styling
# edits invalidate existing maps automatically.

build_blueprint_map <- function(area_name, preview = FALSE) {
  # ------------------------------------------------------------
  # Select management-area landscape extents
  # ------------------------------------------------------------
  
  selected_management_area <- landscape_blueprint_crs %>%
    filter(
      management_area == area_name,
      scale == "Management Area"
    )
  
  
  selected_landscape_buffers <- landscape_blueprint_crs %>%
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
  # Crop and mask Blueprint to the 15-mile landscape
  # ------------------------------------------------------------
  
  selected_buffer_15_vect <- terra::vect(
    selected_buffer_15
  )
  
  
  selected_blueprint_crop <- terra::crop(
    blueprint_numeric,
    selected_buffer_15_vect,
    snap = "out"
  )
  selected_blueprint_landscape <- terra::mask(
    selected_blueprint_crop,
    selected_buffer_15_vect
  )
  selected_blueprint_landscape <- terra::ifel(
    selected_blueprint_landscape %in% map_blueprint_values,
    selected_blueprint_landscape,
    NA
  )
  levels(selected_blueprint_landscape) <- blueprint_map_levels


  # ------------------------------------------------------------
  ### Define standard Blueprint colors ----
  # ------------------------------------------------------------
  # Conservation-priority colors approximate the Midwest Conservation
  # Blueprint Explorer palette. Connections are shown in neutral gray
  # to distinguish connectivity from conservation-priority categories.
  blueprint_map_colors <- c(
    #"Highest Priority" = "#A50026",
    #"High Priority"    = "#F46D43",
    #"Medium Priority"  = "#FEE08B",
    #"Connections"      = "#BDBDBD"
    "Highest Priority" = "#00441B",
    "High Priority"    = "#238B45",
    "Medium Priority"  = "#74C476",
    "Connections"      = "#BDBDBD"
  )
  stopifnot(setequal(names(blueprint_map_colors), blueprint_map_category_order))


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
  
  # Match the NLCD map by adding a small margin around the 15-mile extent.
  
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
  ## 🔹 29. Build management-area Blueprint map components ----
  ###############################################################################
  
  
  # ============================================================
  ### MAIN MAP ----
  # ============================================================
  
  selected_blueprint_map <-
    ggplot2::ggplot() +
    
    
    # ----------------------------------------------------------
  # Conservation-priority classes and connectivity
  # ----------------------------------------------------------
  
  tidyterra::geom_spatraster(
    data = selected_blueprint_landscape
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
  # Blueprint colors
  # ----------------------------------------------------------
  
  ggplot2::scale_fill_manual(
    
    values = blueprint_map_colors,
    
    breaks = blueprint_map_category_order,
    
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
      
      data = michigan_boundary_blueprint,
      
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
  # Blueprint legend data
  # ------------------------------------------------------------
  
  blueprint_legend_data <- tibble::tibble(
    
    category = factor(
      blueprint_map_category_order,
      levels = blueprint_map_category_order
    ),
    
    y = seq(
      from = 0.84,
      to = 0.51,
      length.out = length(blueprint_map_category_order)
    )
  )
  
  
  # ------------------------------------------------------------
  # Source text
  # ------------------------------------------------------------
  
  data_source_text <- paste0(
    "Source: 2026 Midwest\n",
    "Conservation Blueprint,\n",
    "Midwest Landscape Initiative."
  )
  
  
  # ------------------------------------------------------------
  # Build custom legend
  # ------------------------------------------------------------
  
  custom_blueprint_legend <-
    ggplot2::ggplot() +
    
    
    # ----------------------------------------------------------
  # Blueprint color swatches
  # ----------------------------------------------------------
  
  ggplot2::geom_rect(
    
    data = blueprint_legend_data,
    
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
  # Blueprint category labels
  # ----------------------------------------------------------
  
  ggplot2::geom_text(
    
    data = blueprint_legend_data,
    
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
    y = 0.24,
    yend = 0.24,
    color = buffer_line_color,
    linewidth = buffer_line_width,
    linetype = buffer_line_type
  ) +
    
    ggplot2::annotate(
      "text",
      x = 0.21,
      y = 0.24,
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
    y = -0.02,
    yend = -0.02,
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
    
    y = -0.02,
    
    label = map_management_area_name_wrapped,
    
    hjust = 0,
    
    vjust = 1,
    
    size = legend_item_size
  ) +
    
    
    # ----------------------------------------------------------
  # Blueprint heading
  # ----------------------------------------------------------
  
  ggplot2::annotate(
    
    "text",
    
    x = 0.05,
    
    y = 0.96,
    
    label = "Conservation priority",
    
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
    
    y = 0.35,
    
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
    
    y = 0.10,
    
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
  # Apply Blueprint colors
  # ----------------------------------------------------------
  
  ggplot2::scale_fill_manual(
    
    values = blueprint_map_colors,
    
    breaks = blueprint_map_category_order,
    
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
  ## 🔹 30. Assemble and save management-area Blueprint map ----
  ###############################################################################
  
  # PURPOSE
  # -------
  # Combine the main Blueprint map, Michigan inset, and fixed legend using the same
  # figure proportions as the standalone NLCD map.
  
  
  # ------------------------------------------------------------
  # Build fixed right-side information panel
  # ------------------------------------------------------------
  
  selected_blueprint_information_panel <-
    cowplot::plot_grid(
      
      michigan_inset_map,
      
      custom_blueprint_legend,
      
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
  
  selected_blueprint_figure <-
    cowplot::plot_grid(
      
      selected_blueprint_map,
      
      selected_blueprint_information_panel,
      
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
  
  if (preview) print(selected_blueprint_figure)
  
  
  # ------------------------------------------------------------
  # Define output filename
  # ------------------------------------------------------------
  
  selected_blueprint_map_path <- map_paths(area_name)$png

  # ------------------------------------------------------------
  # Save final figure
  # ------------------------------------------------------------
  
  ggplot2::ggsave(
    filename = selected_blueprint_map_path,
    plot = selected_blueprint_figure,
    width = map_width_inches,
    height = map_height_inches,
    units = "in",
    dpi = map_dpi,
    bg = "white"
  )
  
  message(
    "Selected management-area Blueprint map saved: ",
    selected_blueprint_map_path
  )
  invisible(selected_blueprint_map_path)
}

map_key <- NULL
if (file.exists(county_path) && all(vapply(map_packages, requireNamespace,
                                         logical(1), quietly = TRUE))) {
  map_key <- list(
    map_cache_version = "png_only_v1",
    extraction_key = cache_key,
    crosswalk = blueprint_crosswalk,
    category_order = blueprint_map_category_order,
    map_levels = blueprint_map_levels,
    county_fingerprint = unname(tools::md5sum(county_path)),
    map_code = paste(deparse(body(build_blueprint_map)), collapse = "\n"),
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
  # Prepare a Midwest Conservation Blueprint landscape-context map for the management areas using
  # the same cartographic structure as the standalone NLCD map.
  #
  # The map displays:
  #
  #   • selected conservation-priority classes and connectivity;
  #   • 5-, 10-, and 15-mile landscape boundaries;
  #   • the selected management-area boundary;
  #   • a north arrow;
  #   • a Michigan location inset; and
  #   • a fixed right-side legend panel.
  #
  # This map provides the spatial component of landscape context:
  #
  #   How are the conservation-priority patterns arranged around the management area?
  
  
  # ------------------------------------------------------------
  # Required map packages
  # ------------------------------------------------------------
  
  library(ggplot2)
  library(tidyterra)
  library(ggspatial)
  library(cowplot)
  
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
  
  
  # Transform counties to Blueprint CRS and dissolve to one Michigan polygon
  
  mi_counties_blueprint_crs <- mi_counties %>%
    sf::st_transform(
      terra::crs(
        blueprint_mi
      )
    )
  
  
  michigan_boundary_blueprint <- mi_counties_blueprint_crs %>%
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
      build_blueprint_map(area_name, preview = !map_all_areas)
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
# Quarto consumes only the display-ready evidence, coverage notes, and map index.
# Retain both priority groups at MA and only the broad group at buffer scales.

blueprint_tool_evidence <- blueprint_evidence %>%
  select(management_area, scale_order, scale_title, feature, summary_text)
write_csv(blueprint_tool_evidence, file.path(tool_dir, "Evidence.csv"))

# Report the coverage of the complete extent and warn if the management area,
# complete extent, or surrounding landscape falls below the screening threshold.
# This protects the inside/outside comparisons when one portion is unmapped.
blueprint_tool_coverage <- coverage_check %>%
  left_join(ma_coverage %>% transmute(management_area,
            ma_mapped_percent = 100 * ma_mapped_acres / ma_polygon_acres),
            by = "management_area") %>%
  left_join(surrounding_coverage %>% select(management_area, scale, surrounding_mapped_percent),
            by = c("management_area", "scale")) %>%
  transmute(management_area, scale_title = as.character(scale), mapped_percent,
            coverage_note = if_else(
              mapped_percent < coverage_review_threshold |
                ma_mapped_percent < coverage_review_threshold |
                coalesce(surrounding_mapped_percent < coverage_review_threshold, FALSE),
              "Coverage limitation: This landscape extends beyond available Blueprint coverage. Results describe only the mapped portion of the landscape.",
              ""))
write_csv(blueprint_tool_coverage, file.path(tool_dir, "Coverage.csv"))

###############################################################################
## 🔍 34. Validate and index tool-ready maps ----
###############################################################################
# Map paths are relative to Outputs/Tool_Ready/Blueprint/ (the index directory).
# Quarto resolves them against that directory, not its working directory.
# PNGs remain in Outputs/Maps/Blueprint/; no duplicate images are generated.
# A relative path is supplied only when the map matches current source data,
# map code and settings. Partial runs remain valid for inspection but are not
# declared ready for statewide Quarto integration.

blueprint_tool_map_index <- map_dfr(map_areas, function(area_name) {
  p <- map_paths(area_name)
  current <- map_is_current(area_name)
  tibble::tibble(management_area = area_name,
                 map_file = if (current) file.path("..", "..", "Maps", "Blueprint", basename(p$png)) else NA_character_,
                 map_ready = current,
                 map_bytes = if (current) file.info(p$png)$size else NA_real_)
})
write_csv(blueprint_tool_map_index, file.path(tool_dir, "Map_Index.csv"))

stopifnot(nrow(blueprint_tool_evidence) == n_management_areas * 5,
          !anyDuplicated(blueprint_tool_evidence[c("management_area", "scale_order", "feature")]),
          !anyNA(blueprint_tool_evidence$summary_text),
          all(nzchar(blueprint_tool_evidence$summary_text)),
          nrow(blueprint_tool_coverage) == n_management_areas * length(expected_scales),
          !anyDuplicated(blueprint_tool_coverage[c("management_area", "scale_title")]),
          !anyNA(blueprint_tool_coverage$coverage_note),
          nrow(blueprint_tool_map_index) == n_management_areas)

n_ready <- sum(blueprint_tool_map_index$map_ready)
message("Tool-ready evidence statements: ", nrow(blueprint_tool_evidence))
message("Current tool-ready maps: ", n_ready, " / ", n_management_areas)
message("Current PNG collection: ", round(sum(blueprint_tool_map_index$map_bytes, na.rm = TRUE) / 1e6, 2), " MB")
if (n_ready == n_management_areas) {
  message("Blueprint tool-ready outputs are complete for the current inventory.")
} else if (make_map && map_all_areas) {
  stop("Statewide map generation incomplete. Review Map_Index.csv.")
} else {
  message("Partial map collection: set make_map and map_all_areas to TRUE for statewide export.")
}
