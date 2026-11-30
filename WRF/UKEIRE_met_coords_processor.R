# ==========================================================================
# USER INPUT
# ==========================================================================

YEAR = 2025

# Directory containing the processed GHCNh observations and station metadata.

OBS_REPO = NULL


# ==========================================================================
# UK STATION COORDINATES - MET OFFICE CPAS
# ==========================================================================

CPAS_METADATA_FILE =
  '/home/tomasliska/QAQC_ANCILLARY_FILES/Met_coords_data/CPAS.DATA'

# Maximum acceptable coordinate difference (km).
# NULL means that no distance threshold is applied.

CPAS_WMO_MAX_DIST_KM = NULL
CPAS_ICAO_MAX_DIST_KM = 1

# Exclude stations without a reliable metadata match.

CPAS_EXCLUDE_UNMATCHED = TRUE

# Require the station location to be valid throughout the observation year.

CPAS_REQUIRE_VALID_LOCATION = TRUE


# ==========================================================================
# IRISH STATION COORDINATES - MET EIREANN
# ==========================================================================

MET_EIREANN_METADATA_FILE =
  '/home/tomasliska/QAQC_ANCILLARY_FILES/Met_coords_data/StationDetails.csv'

# Maximum acceptable coordinate difference (km).
# NULL means that no distance threshold is applied.

MET_EIREANN_WMO_MAX_DIST_KM = NULL
MET_EIREANN_ICAO_MAX_DIST_KM = 1

# Exclude stations without a reliable metadata match.

MET_EIREANN_EXCLUDE_UNMATCHED = TRUE

# Require the station location to be valid throughout the observation year.

MET_EIREANN_REQUIRE_VALID_LOCATION = TRUE

# Apply manual exclusions defined in ukeire_functions.R.

MET_EIREANN_APPLY_MANUAL_EXCLUSIONS = TRUE

# ==========================================================================
# SETUP
# ==========================================================================

library(dplyr)

source('/home/tomasliska/QAQC_SOURCE_CODE/utils/met_stations_metadata/ukeire_funcs.R')
source('/home/tomasliska/QAQC_SOURCE_CODE/utils/met_stations_metadata/station_coordinate_funcs.R')

checkmate::assert_int(YEAR)
checkmate::assert_directory_exists(OBS_REPO)
checkmate::assert_file_exists(CPAS_METADATA_FILE)
checkmate::assert_file_exists(MET_EIREANN_METADATA_FILE)


# ==========================================================================
# INPUT AND OUTPUT PATHS
# ==========================================================================

sites_original_pth = fs::path(
  OBS_REPO,
  paste0('Sites_available_', YEAR, '_original.rds')
)

sites_updated_pth = fs::path(
  OBS_REPO,
  paste0('Sites_available_', YEAR, '.rds')
)

coordinate_summary_pth = fs::path(
  OBS_REPO,
  paste0('station_coordinate_summary_', YEAR, '.rds')
)

readme_pth = fs::path(OBS_REPO, 'readme.txt')

checkmate::assert_file_exists(sites_original_pth)


# ==========================================================================
# READ ORIGINAL GHCNh STATION METADATA
# ==========================================================================

sites_available = readr::read_rds(sites_original_pth)

message(glue::glue(
  "Loaded {nrow(sites_available)} original GHCNh stations."
))


# ==========================================================================
# UK STATION COORDINATE PROCESSING
# ==========================================================================

message("Processing Met Office CPAS metadata...")

cpas_metadata = process_cpas_metadata(
  metadata_file = CPAS_METADATA_FILE
)

cpas_coordinate_summary = compare_ghcnh_cpas_coordinates(
  sites = sites_available,
  cpas_metadata = cpas_metadata,
  year = YEAR
)

cpas_coordinate_summary = select_cpas_coordinates(
  coordinate_summary = cpas_coordinate_summary,
  wmo_max_dist_km = CPAS_WMO_MAX_DIST_KM,
  icao_max_dist_km = CPAS_ICAO_MAX_DIST_KM,
  exclude_unmatched = CPAS_EXCLUDE_UNMATCHED,
  require_valid_location = CPAS_REQUIRE_VALID_LOCATION
)


# ==========================================================================
# IRISH STATION COORDINATE PROCESSING
# ==========================================================================

message("Processing Met Eireann metadata...")

met_eireann_metadata = process_met_eireann_metadata(
  metadata_file = MET_EIREANN_METADATA_FILE
)

met_eireann_coordinate_summary =
  compare_ghcnh_met_eireann_coordinates(
    sites = sites_available,
    met_eireann_metadata = met_eireann_metadata,
    year = YEAR
  )

met_eireann_coordinate_summary =
  select_met_eireann_coordinates(
    coordinate_summary = met_eireann_coordinate_summary,
    wmo_max_dist_km = MET_EIREANN_WMO_MAX_DIST_KM,
    icao_max_dist_km = MET_EIREANN_ICAO_MAX_DIST_KM,
    exclude_unmatched = MET_EIREANN_EXCLUDE_UNMATCHED,
    require_valid_location = MET_EIREANN_REQUIRE_VALID_LOCATION,
    apply_manual_exclusions = MET_EIREANN_APPLY_MANUAL_EXCLUSIONS
  )


# ==========================================================================
# COMBINE COORDINATE PROCESSING SUMMARIES
# ==========================================================================

station_coordinate_summary = dplyr::bind_rows(
  cpas_coordinate_summary,
  met_eireann_coordinate_summary
) %>%
  dplyr::arrange(country, code)

station_coordinate_summary %>%
  dplyr::count(
    country, coord_action, coord_selection_reason
  ) %>%
  print(n = Inf, width = Inf)


# ==========================================================================
# APPLY COORDINATE UPDATES AND STATION EXCLUSIONS
# ==========================================================================

sites_available_updated = apply_station_coordinate_updates(
  sites = sites_available,
  coordinate_summary = station_coordinate_summary
)

n_excluded = sum(
  station_coordinate_summary$coord_action == 'Exclude'
)

n_replaced = sum(
  station_coordinate_summary$coord_action == 'Replace'
)

n_retained = nrow(sites_available_updated) - n_replaced

checkmate::assert_true(
  nrow(sites_available_updated) ==
    nrow(sites_available) - n_excluded
)

message(glue::glue(
  "Original stations: {nrow(sites_available)}"
))

message(glue::glue(
  "Coordinate replacements: {n_replaced}"
))

message(glue::glue(
  "Original coordinates retained: {n_retained}"
))

message(glue::glue(
  "Excluded stations: {n_excluded}"
))

message(glue::glue(
  "Stations available for evaluation: {nrow(sites_available_updated)}"
))

# ==========================================================================
# DOCUMENT COORDINATE SELECTION CRITERIA
# ==========================================================================

format_distance_threshold = function(max_dist_km) {
  
  if (is.null(max_dist_km)) {
    return('no maximum coordinate distance.')
  }
  
  glue::glue(
    "maximum coordinate distance of {max_dist_km} km."
  )
}

format_unmatched_criterion = function(exclude_unmatched) {
  
  if (exclude_unmatched) {
    return('Unmatched stations: excluded.')
  }
  
  'Unmatched stations: original GHCNh coordinates retained.'
}

format_location_criterion = function(require_valid_location) {
  
  if (require_valid_location) {
    return(
      'Station location must be valid throughout the observation year.'
    )
  }
  
  'Station location validity during the observation year is not required.'
}

selection_criteria = c(
  'UK - Met Office CPAS:',
  '  Matching based on WMO and ICAO identifiers.',
  
  glue::glue(
    "  Automatic ICAO matches: {format_distance_threshold(CPAS_ICAO_MAX_DIST_KM)}"
  ),
  
  '  Manually verified ICAO overrides are exempt from the distance threshold.',
  '  Station identity and coordinate accuracy are assessed manually for these overrides.',
  
  glue::glue(
    "  ICAO matches: {format_distance_threshold(CPAS_ICAO_MAX_DIST_KM)}"
  ),
  
  paste0(
    '  ',
    format_unmatched_criterion(CPAS_EXCLUDE_UNMATCHED)
  ),
  
  paste0(
    '  ',
    format_location_criterion(CPAS_REQUIRE_VALID_LOCATION)
  ),
  
  '',
  'Ireland - Met Eireann:',
  '  Matching based on a manually assessed station ID cross-reference.',
  
  glue::glue(
    "  WMO matches: {format_distance_threshold(MET_EIREANN_WMO_MAX_DIST_KM)}"
  ),
  
  glue::glue(
    "  ICAO matches: {format_distance_threshold(MET_EIREANN_ICAO_MAX_DIST_KM)}"
  ),
  
  paste0(
    '  ',
    format_unmatched_criterion(MET_EIREANN_EXCLUDE_UNMATCHED)
  ),
  
  paste0(
    '  ',
    format_location_criterion(MET_EIREANN_REQUIRE_VALID_LOCATION)
  ),
  
  if (MET_EIREANN_APPLY_MANUAL_EXCLUSIONS) {
    '  Manual station exclusions applied.'
  } else {
    '  Manual station exclusions not applied.'
  }
)

# ==========================================================================
# SAVE OUTPUTS
# ==========================================================================

readr::write_rds(
  sites_available_updated,
  sites_updated_pth
)

readr::write_rds(
  station_coordinate_summary,
  coordinate_summary_pth
)

write_station_coordinate_readme(
  sites_original = sites_available,
  sites_updated = sites_available_updated,
  coordinate_summary = station_coordinate_summary,
  selection_criteria = selection_criteria,
  year = YEAR,
  output_pth = readme_pth
)

message(glue::glue(
  "Updated station metadata saved to: {sites_updated_pth}"
))

message(glue::glue(
  "Coordinate processing summary saved to: {coordinate_summary_pth}"
))

message(glue::glue(
  "README saved to: {readme_pth}"
))

message("Station coordinate processing completed.")
