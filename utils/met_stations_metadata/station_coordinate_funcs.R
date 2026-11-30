apply_station_coordinate_updates = function(
    sites,
    coordinate_summary) {
  
  checkmate::assert_class(sites, 'sf')
  
  checkmate::assert_names(
    names(coordinate_summary),
    must.include = c(
      'code', 'coord_action', 'coord_source',
      'metadata_id', 'match_method',
      'metadata_latitude', 'metadata_longitude',
      'coord_diff_km'
    )
  )
  
  checkmate::assert_character(
    sites$code, any.missing = FALSE, unique = TRUE
  )
  
  checkmate::assert_character(
    coordinate_summary$code,
    any.missing = FALSE,
    unique = TRUE
  )
  
  checkmate::assert_subset(
    coordinate_summary$code, sites$code
  )
  
  checkmate::assert_subset(
    coordinate_summary$coord_action,
    c('Replace', 'Retain', 'Exclude')
  )
  
  coordinate_updates = coordinate_summary %>%
    dplyr::select(
      code, coord_action, coord_source,
      metadata_id, match_method,
      metadata_latitude, metadata_longitude,
      coord_diff_km
    )
  
  sites_updated = sites %>%
    sf::st_drop_geometry() %>%
    dplyr::left_join(
      coordinate_updates,
      by = 'code',
      relationship = 'one-to-one'
    ) %>%
    dplyr::mutate(
      coord_action = dplyr::coalesce(
        coord_action, 'Retain'
      )
    ) %>%
    dplyr::filter(coord_action != 'Exclude') %>%
    dplyr::mutate(
      lat_original = lat,
      lng_original = lng,
      
      lat = dplyr::if_else(
        coord_action == 'Replace',
        metadata_latitude, lat
      ),
      
      lng = dplyr::if_else(
        coord_action == 'Replace',
        metadata_longitude, lng
      ),
      
      coord_source = dplyr::coalesce(
        coord_source, 'GHCNh'
      ),
      
      coord_match_method = dplyr::if_else(
        coord_action == 'Replace',
        match_method, NA_character_
      ),
      
      coord_metadata_id = dplyr::if_else(
        coord_action == 'Replace',
        metadata_id, NA_character_
      ),
      
      coord_diff_km = dplyr::if_else(
        coord_action == 'Replace',
        coord_diff_km, 0
      )
    ) %>%
    dplyr::select(
      -coord_action,
      -metadata_id,
      -match_method,
      -metadata_latitude,
      -metadata_longitude
    ) %>%
    sf::st_as_sf(
      coords = c('lng', 'lat'),
      crs = 4326,
      remove = FALSE
    )
  
  return(sites_updated)
}

write_station_coordinate_readme = function(
    sites_original,
    sites_updated,
    coordinate_summary,
    selection_criteria,
    year,
    output_pth) {
  
  format_table = function(x) {
    
    capture.output(
      print(
        as.data.frame(x),
        row.names = FALSE,
        right = FALSE,
        max = max(1, nrow(x) * ncol(x))
      )
    )
  }
  
  metadata_sources = coordinate_summary %>%
    dplyr::distinct(metadata_source, metadata_file) %>%
    dplyr::arrange(metadata_source)
  
  country_summary = sites_original %>%
    sf::st_drop_geometry() %>%
    dplyr::select(code, country) %>%
    dplyr::left_join(
      coordinate_summary %>%
        dplyr::select(code, coord_action),
      by = 'code',
      relationship = 'one-to-one'
    ) %>%
    dplyr::mutate(
      coord_action = dplyr::coalesce(
        coord_action, 'Retain'
      )
    ) %>%
    dplyr::group_by(country) %>%
    dplyr::summarise(
      original = dplyr::n(),
      replaced = sum(coord_action == 'Replace'),
      retained = sum(coord_action == 'Retain'),
      excluded = sum(coord_action == 'Exclude'),
      available = replaced + retained,
      .groups = 'drop'
    )
  
  replacement_summary = coordinate_summary %>%
    dplyr::filter(coord_action == 'Replace') %>%
    dplyr::count(
      metadata_source, match_method,
      name = 'stations'
    )
  
  replaced_sites = coordinate_summary %>%
    dplyr::filter(coord_action == 'Replace') %>%
    dplyr::arrange(
      country, dplyr::desc(coord_diff_km)
    ) %>%
    dplyr::transmute(
      code, name,
      source = metadata_source,
      method = match_method,
      metadata_id,
      lat_original = sprintf('%.6f', lat),
      lng_original = sprintf('%.6f', lng),
      lat_updated = sprintf('%.6f', metadata_latitude),
      lng_updated = sprintf('%.6f', metadata_longitude),
      distance_km = sprintf('%.3f', coord_diff_km)
    )
  
  excluded_sites = coordinate_summary %>%
    dplyr::filter(coord_action == 'Exclude') %>%
    dplyr::arrange(country, code) %>%
    dplyr::transmute(
      code, name,
      metadata_id,
      metadata_name,
      method = match_method,
      distance_km = round(coord_diff_km, 3),
      reason = coord_selection_reason
    )
  
  exclusion_summary = coordinate_summary %>%
    dplyr::filter(coord_action == 'Exclude') %>%
    dplyr::count(
      country, coord_selection_reason,
      name = 'stations'
    )
  
  readme_lines = c(
    'GHCNh STATION COORDINATE PROCESSING',
    '==================================',
    '',
    glue::glue("Observation year: {year}"),
    glue::glue(
      "Processing date: {format(Sys.time(), '%Y-%m-%d %H:%M:%S %Z')}"
    ),
    '',
    '1. OVERVIEW',
    '-----------',
    '',
    'Meteorological observations originate from the GHCNh database.',
    '',
    'Station coordinates for the UK and Ireland have been assessed',
    'against national meteorological station metadata.',
    'Stations with unreliable or unavailable coordinate matches may',
    'have been excluded from the operational station dataset.',
    '',
    'Stations outside the UK and Ireland retain their original',
    'GHCNh coordinates.',
    '',
    'Station elevations and processed meteorological observations',
    'have not been modified.',
    '',
    '2. STATION METADATA FILES',
    '-------------------------',
    '',
    glue::glue(
      "Sites_available_{year}_original.rds"
    ),
    '  Original station metadata from the GHCNh processor.',
    '',
    glue::glue(
      "Sites_available_{year}.rds"
    ),
    '  Operational station metadata for model evaluation.',
    '  Contains retained stations and updated coordinates.',
    '',
    glue::glue(
      "station_coordinate_summary_{year}.rds"
    ),
    '  Detailed coordinate assessment, including excluded stations.',
    '',
    '3. EXTERNAL METADATA SOURCES',
    '----------------------------',
    '',
    format_table(metadata_sources),
    '',
    '4. COORDINATE SELECTION CRITERIA',
    '--------------------------------',
    '',
    selection_criteria,
    '',
    '5. PROCESSING SUMMARY',
    '---------------------',
    '',
    glue::glue(
      "Original stations: {nrow(sites_original)}"
    ),
    glue::glue(
      "Coordinate replacements: {nrow(replaced_sites)}"
    ),
    glue::glue(
      "Excluded stations: {nrow(excluded_sites)}"
    ),
    glue::glue(
      "Stations available for evaluation: {nrow(sites_updated)}"
    ),
    '',
    'Summary by country:',
    '',
    format_table(country_summary),
    '',
    'Coordinate replacements by source and match method:',
    '',
    format_table(replacement_summary),
    '',
    'Exclusions by country and reason:',
    '',
    format_table(exclusion_summary),
    '',
    '6. STATIONS WITH UPDATED COORDINATES',
    '------------------------------------',
    '',
    format_table(replaced_sites),
    '',
    '7. EXCLUDED STATIONS',
    '--------------------',
    '',
    format_table(excluded_sites),
    '',
    '8. REPROCESSING',
    '---------------',
    '',
    'Coordinate processing always starts from the original GHCNh',
    'station metadata file.',
    '',
    'The operational station metadata can be regenerated using',
    'different selection criteria without reprocessing the',
    'meteorological observations.',
    '',
    'Rerunning the GHCNh processor resets the operational station',
    'metadata to the original GHCNh coordinates. Coordinate',
    'processing must then be rerun if required.',
    ''
  )
  
  readr::write_lines(readme_lines, output_pth)
  
  invisible(output_pth)
}
