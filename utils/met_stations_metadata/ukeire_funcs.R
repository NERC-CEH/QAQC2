

compare_ghcnh_cpas_coordinates = function(sites,
                                          cpas_metadata,
                                          year) {
  
  checkmate::assert_names(
    names(sites),
    must.include = c(
      'code', 'name', 'country', 'wmo_id',
      'lat', 'lng', 'elevation'
    )
  )
  
  checkmate::assert_int(year)
  
  year_start = as.Date(paste0(year, '-01-01'))
  year_end = as.Date(paste0(year, '-12-31'))
  
  # Manually verified ICAO identifier overrides.
  # CPAS station locations have been assessed using satellite imagery.
  # These matches are exempt from the ICAO distance threshold.
  
  icao_overrides = c(
    UKMU0043917 = 'EGAA', # Aldergrove
    UKI0000EGDB = 'EGRP', # Plymouth Mountbatten
    UKI0000EGYM = 'EGYM', # Marham
    UKI0000EGDM = 'EGDM', # Boscombe Down
    UKI0000EGVN = 'EGVN', # Brize Norton
    UKI0000EGYD = 'EGYD'  # Cranwell
  )
  
  # Prepare CPAS metadata.
  cpas_sites = cpas_metadata$sites %>%
    dplyr::filter(coords_available) %>%
    dplyr::mutate(
      current_id = id_end_date == as.Date('3999-12-31')
    )
  
  # Identify identifiers associated with conflicting coordinates.
  ambiguous_ids = cpas_sites %>%
    dplyr::distinct(
      id_type, station_id,
      cpas_latitude, cpas_longitude
    ) %>%
    dplyr::add_count(id_type, station_id) %>%
    dplyr::filter(n > 1) %>%
    dplyr::distinct(id_type, station_id)
  
  # Exclude ambiguous identifiers and retain one record per identifier.
  # Prefer current identifiers where multiple records exist.
  cpas_sites = cpas_sites %>%
    dplyr::anti_join(
      ambiguous_ids,
      by = c('id_type', 'station_id')
    ) %>%
    dplyr::arrange(
      dplyr::desc(current_id),
      dplyr::desc(id_end_date),
      dplyr::desc(id_start_date)
    ) %>%
    dplyr::distinct(id_type, station_id, .keep_all = TRUE)
  
  # Prepare UK GHCNh station metadata.
  uk_sites = sites %>%
    sf::st_drop_geometry() %>%
    dplyr::filter(country == 'UK') %>%
    dplyr::select(
      code, name, country, wmo_id,
      lat, lng, elevation
    ) %>%
    dplyr::mutate(
      wmo_number = stringr::str_extract(
        stringr::str_trim(wmo_id),
        '^\\d{5}(?!\\d)'
      ),
      icao_id = stringr::str_extract(code, '[A-Z]{4}$'),
      icao_override = unname(icao_overrides[code]),
      icao_id = dplyr::coalesce(icao_override, icao_id)
    )
  
  # Generate potential WMO and ICAO matches.
  wmo_matches = uk_sites %>%
    dplyr::filter(!is.na(wmo_number)) %>%
    dplyr::inner_join(
      cpas_sites %>% dplyr::filter(id_type == 'WMO'),
      by = c('wmo_number' = 'station_id'),
      relationship = 'many-to-one'
    ) %>%
    dplyr::mutate(
      metadata_id = wmo_number,
      match_method = 'WMO',
      match_priority = 2L
    )
  
  icao_matches = uk_sites %>%
    dplyr::filter(!is.na(icao_id)) %>%
    dplyr::inner_join(
      cpas_sites %>% dplyr::filter(id_type == 'ICAO'),
      by = c('icao_id' = 'station_id'),
      relationship = 'many-to-one'
    ) %>%
    dplyr::mutate(
      metadata_id = icao_id,
      match_method = dplyr::if_else(
        !is.na(icao_override),
        'ICAO override',
        'ICAO'
      ),
      match_priority = dplyr::if_else(
        !is.na(icao_override),
        1L, 3L
      )
    )
  
  # Retain the preferred match for each GHCNh station.
  cpas_matches = dplyr::bind_rows(
    wmo_matches,
    icao_matches
  ) %>%
    dplyr::arrange(match_priority) %>%
    dplyr::distinct(code, .keep_all = TRUE) %>%
    dplyr::select(
      code, cpas_id, cpas_name,
      metadata_id, match_method,
      cpas_latitude, cpas_longitude,
      id_start_date, id_end_date,
      location_start_date, location_end_date
    )
  
  # Assemble the coordinate assessment summary.
  station_coordinate_summary = uk_sites %>%
    dplyr::left_join(
      cpas_matches,
      by = 'code',
      relationship = 'one-to-one'
    ) %>%
    dplyr::mutate(
      metadata_source = 'Met Office CPAS',
      metadata_name = cpas_name,
      metadata_latitude = cpas_latitude,
      metadata_longitude = cpas_longitude,
      metadata_elevation = NA_real_,
      elevation_diff_m = NA_real_,
      coord_diff_km = geosphere::distGeo(
        cbind(lng, lat),
        cbind(metadata_longitude, metadata_latitude)
      ) / 1000,
      match_status = dplyr::case_when(
        !is.na(cpas_id) ~ 'Matched',
        is.na(wmo_number) & is.na(icao_id) ~
          'No WMO or ICAO identifier',
        wmo_number %in% ambiguous_ids$station_id[
          ambiguous_ids$id_type == 'WMO'
        ] |
          icao_id %in% ambiguous_ids$station_id[
            ambiguous_ids$id_type == 'ICAO'
          ] ~ 'Ambiguous match',
        TRUE ~ 'No CPAS match'
      ),
      location_date_status = dplyr::case_when(
        is.na(cpas_id) ~ NA_character_,
        is.na(location_start_date) |
          is.na(location_end_date) ~ 'Unknown',
        location_start_date > year_end ~
          'Location established after year',
        location_end_date < year_start ~
          'Location closed before year',
        location_start_date > year_start |
          location_end_date < year_end ~
          'Location valid for part of year',
        TRUE ~ 'Consistent'
      ),
      identifier_date_status = dplyr::case_when(
        is.na(cpas_id) ~ NA_character_,
        is.na(id_start_date) |
          is.na(id_end_date) ~ 'Unknown',
        id_start_date > year_end ~
          'Identifier established after year',
        id_end_date < year_start ~
          'Identifier expired before year',
        id_start_date > year_start |
          id_end_date < year_end ~
          'Identifier valid for part of year',
        TRUE ~ 'Consistent'
      ),
      metadata_file = as.character(cpas_metadata$metadata_file)
    ) %>%
    dplyr::select(
      code, name, country, lat, lng, elevation,
      metadata_source, metadata_id, metadata_name,
      metadata_latitude, metadata_longitude,
      metadata_elevation,
      coord_diff_km, elevation_diff_m,
      match_method, match_status,
      wmo_id, wmo_number, icao_id,
      cpas_id,
      id_start_date, id_end_date,
      location_start_date, location_end_date,
      identifier_date_status, location_date_status,
      metadata_file
    )
  
  return(station_coordinate_summary)
}

compare_ghcnh_met_eireann_coordinates = function(
    sites,
    met_eireann_metadata,
    year) {
  
  checkmate::assert_names(
    names(sites),
    must.include = c(
      'code', 'name', 'country', 'network',
      'wmo_id', 'lat', 'lng', 'elevation'
    )
  )
  
  checkmate::assert_int(year)
  
  station_ids = get_met_eireann_station_ids()
  
  met_eireann_sites = met_eireann_metadata$sites
  
  irish_sites = sites %>%
    sf::st_drop_geometry() %>%
    dplyr::filter(country == 'EI') %>%
    dplyr::select(
      code, name, country, network,
      wmo_id, lat, lng, elevation
    )
  
  station_coordinate_summary = irish_sites %>%
    dplyr::left_join(
      station_ids,
      by = 'code',
      relationship = 'one-to-one'
    ) %>%
    dplyr::left_join(
      met_eireann_sites,
      by = 'met_id',
      relationship = 'many-to-one',
      na_matches = 'never'
    ) %>%
    dplyr::mutate(
      metadata_source = 'Met Eireann',
      metadata_id = met_id,
      metadata_name = met_name,
      metadata_latitude = met_latitude,
      metadata_longitude = met_longitude,
      metadata_elevation = met_elevation,
      
      manual_exclude = dplyr::coalesce(
        manual_exclude, FALSE
      ),
      
      coord_diff_km = geosphere::distGeo(
        cbind(lng, lat),
        cbind(metadata_longitude, metadata_latitude)
      ) / 1000,
      
      elevation_diff_m = metadata_elevation - elevation,
      
      match_method = dplyr::case_when(
        !is.na(metadata_name) & network == 'M' ~ 'WMO',
        !is.na(metadata_name) & network == 'I' ~ 'ICAO',
        !is.na(metadata_name) ~ 'Other',
        TRUE ~ NA_character_
      ),
      
      match_status = dplyr::case_when(
        is.na(met_id) ~ 'No station cross-reference',
        is.na(metadata_name) ~ 'No Met Eireann match',
        is.na(coords_available) |
          !coords_available ~ 'Coordinates unavailable',
        TRUE ~ 'Matched'
      ),
      
      location_date_status = dplyr::case_when(
        match_status != 'Matched' ~ NA_character_,
        
        !is.na(open_year) &
          open_year > year ~ 'Location established after year',
        
        !is.na(close_year) &
          close_year < year ~ 'Location closed before year',
        
        is.na(open_year) ~ 'Unknown',
        
        open_year == year |
          (!is.na(close_year) &
             close_year == year) ~ 'Location valid for part of year',
        
        TRUE ~ 'Consistent'
      ),
      
      metadata_file = as.character(
        met_eireann_metadata$metadata_file
      )
    ) %>%
    dplyr::select(
      code, name, country,
      lat, lng, elevation,
      metadata_source, metadata_id, metadata_name,
      metadata_latitude, metadata_longitude,
      metadata_elevation,
      coord_diff_km, elevation_diff_m,
      match_method, match_status,
      network, wmo_id, county,
      open_year, close_year,
      location_date_status,
      manual_exclude, manual_exclude_reason,
      metadata_file
    )
  
  return(station_coordinate_summary)
}

get_met_eireann_station_ids = function() {
  
  tibble::tribble(
    ~code,         ~met_id, ~manual_exclude, ~manual_exclude_reason,
    'EII0000EIDW', '532',   TRUE,            'Unreliable station location',
    'EII0000EIKN', '4935',  TRUE,            'Uncertain station location',
    'EII0000EIME', '3723',  FALSE,           NA_character_,
    'EII0000EISG', '5285',  FALSE,           NA_character_,
    'EIM00003951', '775',   FALSE,           NA_character_,
    'EIM00003952', '1075',  FALSE,           NA_character_,
    'EIM00003953', '2275',  FALSE,           NA_character_,
    'EIM00003956', '1775',  FALSE,           NA_character_,
    'EIM00003961', '375',   FALSE,           NA_character_,
    'EIM00003963', '275',   FALSE,           NA_character_,
    'EIM00003966', '1475',  FALSE,           NA_character_,
    'EIM00003971', '875',   FALSE,           NA_character_,
    'EIM00003976', '2375',  FALSE,           NA_character_,
    'EIM00003978', '2075',  FALSE,           NA_character_,
    'EIM00003979', '675',   FALSE,           NA_character_,
    'EIM00003980', '1575',  FALSE,           NA_character_
  )
}

process_cpas_metadata = function(metadata_file) {
  
  checkmate::assert_file_exists(metadata_file)
  
  cpas_lines = readr::read_lines(metadata_file)
  
  parse_cpas_sites = function(lines,
                              id_type,
                              obs_type,
                              current_id_only = TRUE) {
    
    id_pattern = switch(
      id_type,
      WMO = '\\d{5}',
      ICAO = '[A-Z]{4}'
    )
    
    pattern = paste0(
      ',\\s*', id_type,
      '\\s*,\\s*', id_pattern,
      '\\s*,\\s*', obs_type,
      '\\s*,'
    )
    
    lines[stringr::str_detect(lines, pattern)] %>%
      stringr::str_split(',') %>%
      purrr::map_dfr(function(fields) {
        
        fields = stringr::str_trim(fields)
        
        id_idx = which(fields == id_type)[1]
        n = length(fields)
        
        # Retain current station locations only.
        if (fields[n] != '3999-12-31') {
          return(NULL)
        }
        
        # Optionally retain current identifiers only.
        if (current_id_only &&
            fields[id_idx + 4] != '3999-12-31') {
          return(NULL)
        }
        
        tibble::tibble(
          cpas_id = as.integer(fields[1]),
          cpas_name = paste(
            fields[2:(id_idx - 1)],
            collapse = ', '
          ),
          id_type = id_type,
          station_id = fields[id_idx + 1],
          obs_type = obs_type,
          id_start_date = as.Date(fields[id_idx + 3]),
          id_end_date = as.Date(fields[id_idx + 4]),
          cpas_latitude = as.numeric(fields[n - 10]),
          cpas_longitude = as.numeric(fields[n - 9]),
          location_start_date = as.Date(fields[n - 1]),
          location_end_date = as.Date(fields[n])
        )
        
      }) %>%
      dplyr::distinct()
  }
  
  cpas_sites = dplyr::bind_rows(
    parse_cpas_sites(
      cpas_lines,
      id_type = 'WMO',
      obs_type = 'SYNOP',
      current_id_only = TRUE
    ),
    parse_cpas_sites(
      cpas_lines,
      id_type = 'ICAO',
      obs_type = 'METAR',
      current_id_only = FALSE
    )
  )
  
  cpas_sites = cpas_sites %>%
    dplyr::mutate(
      coords_available =
        !is.na(cpas_latitude) &
        !is.na(cpas_longitude) &
        dplyr::between(cpas_latitude, -90, 90) &
        dplyr::between(cpas_longitude, -180, 180)
    )
  
  return(list(
    sites = cpas_sites,
    metadata_file = fs::path_abs(metadata_file)
  ))
}

process_met_eireann_metadata = function(metadata_file) {
  
  checkmate::assert_file_exists(metadata_file)
  
  metadata_lines = readr::read_lines(metadata_file)
  
  # Correct malformed apostrophes in station names.
  metadata_lines = stringr::str_replace_all(
    metadata_lines, ',S\\b', "'S"
  )
  
  met_eireann_raw = readr::read_csv(
    I(paste(metadata_lines, collapse = '\n')),
    col_types = readr::cols(
      .default = readr::col_character()
    ),
    na = c('', 'NA', '(null)'),
    show_col_types = FALSE
  )
  
  if (nrow(readr::problems(met_eireann_raw)) > 0) {
    stop("Parsing problems detected in the Met Eireann metadata file.")
  }
  
  met_eireann_sites = met_eireann_raw %>%
    dplyr::transmute(
      met_id = `station name`,
      met_name = name,
      county,
      met_latitude = as.numeric(latitude),
      met_longitude = as.numeric(longitude),
      met_elevation = as.numeric(`height(m)`),
      open_year = as.integer(`open year`),
      close_year = as.integer(`close year`),
      coords_available =
        !is.na(met_latitude) &
        !is.na(met_longitude) &
        dplyr::between(met_latitude, -90, 90) &
        dplyr::between(met_longitude, -180, 180)
    )
  
  return(list(
    sites = met_eireann_sites,
    metadata_file = fs::path_abs(metadata_file)
  ))
}

select_cpas_coordinates = function(
    coordinate_summary,
    wmo_max_dist_km = NULL,
    icao_max_dist_km = 1,
    exclude_unmatched = TRUE,
    require_valid_location = TRUE) {
  
  checkmate::assert_number(
    wmo_max_dist_km, lower = 0, null.ok = TRUE
  )
  
  checkmate::assert_number(
    icao_max_dist_km, lower = 0, null.ok = TRUE
  )
  
  checkmate::assert_flag(exclude_unmatched)
  checkmate::assert_flag(require_valid_location)
  
  wmo_limit = if (is.null(wmo_max_dist_km)) {
    Inf
  } else {
    wmo_max_dist_km
  }
  
  icao_limit = if (is.null(icao_max_dist_km)) {
    Inf
  } else {
    icao_max_dist_km
  }
  
  coordinate_summary = coordinate_summary %>%
    dplyr::mutate(
      coord_selection_reason = dplyr::case_when(
        match_status != 'Matched' ~
          'No reliable CPAS match',
        
        require_valid_location &
          (is.na(location_date_status) |
             location_date_status != 'Consistent') ~
          'CPAS location not valid throughout observation year',
        
        is.na(metadata_latitude) |
          is.na(metadata_longitude) ~
          'CPAS coordinates unavailable',
        
        match_method == 'WMO' &
          is.finite(wmo_limit) &
          (is.na(coord_diff_km) |
             coord_diff_km > wmo_limit) ~
          'WMO coordinate difference exceeds threshold or is unavailable',
        
        match_method == 'ICAO' &
          is.finite(icao_limit) &
          (is.na(coord_diff_km) | coord_diff_km > icao_limit) ~
          'ICAO coordinate difference exceeds threshold or is unavailable',
        
        TRUE ~ 'CPAS coordinates accepted'
      ),
      
      coord_action = dplyr::case_when(
        coord_selection_reason == 'CPAS coordinates accepted' ~
          'Replace',
        
        match_status != 'Matched' & !exclude_unmatched ~
          'Retain',
        
        TRUE ~ 'Exclude'
      ),
      
      coord_source = dplyr::case_when(
        coord_action == 'Replace' ~ 'Met Office CPAS',
        coord_action == 'Retain' ~ 'GHCNh',
        TRUE ~ NA_character_
      )
    )
  
  return(coordinate_summary)
}

select_met_eireann_coordinates = function(
    coordinate_summary,
    wmo_max_dist_km = NULL,
    icao_max_dist_km = 1,
    exclude_unmatched = TRUE,
    require_valid_location = TRUE,
    apply_manual_exclusions = TRUE) {
  
  checkmate::assert_number(
    wmo_max_dist_km, lower = 0, null.ok = TRUE
  )
  
  checkmate::assert_number(
    icao_max_dist_km, lower = 0, null.ok = TRUE
  )
  
  checkmate::assert_flag(exclude_unmatched)
  checkmate::assert_flag(require_valid_location)
  checkmate::assert_flag(apply_manual_exclusions)
  
  wmo_limit = if (is.null(wmo_max_dist_km)) {
    Inf
  } else {
    wmo_max_dist_km
  }
  
  icao_limit = if (is.null(icao_max_dist_km)) {
    Inf
  } else {
    icao_max_dist_km
  }
  
  coordinate_summary = coordinate_summary %>%
    dplyr::mutate(
      coord_selection_reason = dplyr::case_when(
        apply_manual_exclusions & manual_exclude ~
          manual_exclude_reason,
        
        match_status != 'Matched' ~
          'No reliable Met Eireann match',
        
        require_valid_location &
          (is.na(location_date_status) |
             location_date_status != 'Consistent') ~
          'Met Eireann location not valid throughout observation year',
        
        match_method == 'WMO' &
          is.finite(wmo_limit) &
          (is.na(coord_diff_km) |
             coord_diff_km > wmo_limit) ~
          'WMO coordinate difference exceeds threshold or is unavailable',
        
        match_method == 'ICAO' &
          is.finite(icao_limit) &
          (is.na(coord_diff_km) |
             coord_diff_km > icao_limit) ~
          'ICAO coordinate difference exceeds threshold or is unavailable',
        
        TRUE ~ 'Met Eireann coordinates accepted'
      ),
      
      coord_action = dplyr::case_when(
        apply_manual_exclusions & manual_exclude ~
          'Exclude',
        
        coord_selection_reason ==
          'Met Eireann coordinates accepted' ~
          'Replace',
        
        match_status != 'Matched' & !exclude_unmatched ~
          'Retain',
        
        TRUE ~ 'Exclude'
      ),
      
      coord_source = dplyr::case_when(
        coord_action == 'Replace' ~ 'Met Eireann',
        coord_action == 'Retain' ~ 'GHCNh',
        TRUE ~ NA_character_
      )
    )
  
  return(coordinate_summary)
}

