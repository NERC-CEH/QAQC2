MAP_TEMPLATE_BREAKS = c(
  0, 0.1, 0.2, 0.3, 0.5, 1, 2, 3, 4, 5,
  10, 15, 20, 25, 30, 40, 50, 100, 200
)

MAP_TEMPLATE_DIFF_BREAKS = c(seq(-10, -1, 1), -0.5, 0.5, seq(1, 10, 1))

MAP_TEMPLATE_MB_BREAKS = c(seq(-10, -2, 2), -1, 1, seq(2, 10, 2))
MAP_TEMPLATE_RMSE_BREAKS = c(0, 1, 2, 3, 5, 8, 10)
MAP_TEMPLATE_NMB_BREAKS = c(-100, -50, -25, -10, 10, 25, 50, 100)
MAP_TEMPLATE_R_BREAKS = c(seq(-1,-0.2,0.2), -0.05, 0.05, seq(0.2, 1, 0.2))

UEMEP_VAR_PARAMS_LIST = list(
  no2_concentration = list(
    units = 'ug/m3',
    
    maps = list(testref_breaks = MAP_TEMPLATE_BREAKS,
                absdiff_breaks = MAP_TEMPLATE_DIFF_BREAKS,
                reldiff_breaks = 10 * MAP_TEMPLATE_DIFF_BREAKS
    ),
    
    mobs = list(lab = 'NO[2]',
                
                mod_colour = '#377eb8',
                mod_linewidth = 0.5,
                mod_linetype = 'solid',
                
                obs_fill = '#b3cde3',
                obs_colour = 'gray10',
                
                pointsize = 2,
                
                map_mb_breaks = MAP_TEMPLATE_MB_BREAKS,
                map_rmse_breaks = MAP_TEMPLATE_RMSE_BREAKS,
                map_nmb_breaks = MAP_TEMPLATE_NMB_BREAKS,
                map_r_breaks = MAP_TEMPLATE_R_BREAKS
    )
    
  ),
  o3_concentration = list(
    units = 'ug/m3',
    
    maps = list(testref_breaks = seq(20, 50, 2),
                absdiff_breaks = 20 * MAP_TEMPLATE_DIFF_BREAKS,
                reldiff_breaks = 2 * MAP_TEMPLATE_DIFF_BREAKS
    ),
    
    mobs = list(lab = 'O[3]',
                
                mod_colour = '#4daf4a',
                mod_linewidth = 0.5,
                mod_linetype = 'solid',
                
                obs_fill = '#ccebc5',
                obs_colour = 'gray10',
                
                pointsize = 2,
                
                map_mb_breaks = MAP_TEMPLATE_MB_BREAKS,
                map_rmse_breaks = MAP_TEMPLATE_RMSE_BREAKS,
                map_nmb_breaks = MAP_TEMPLATE_NMB_BREAKS,
                map_r_breaks = MAP_TEMPLATE_R_BREAKS
    )
  ),
  
  pm25_concentration = list(
    units = 'ug/m3',
    
    maps = list(testref_breaks = 0.3 * MAP_TEMPLATE_BREAKS,
                absdiff_breaks = 0.1 * MAP_TEMPLATE_DIFF_BREAKS,
                reldiff_breaks = MAP_TEMPLATE_DIFF_BREAKS
    ),
    
    mobs = list(lab = 'PM[2.5]',
                
                mod_colour = '#ff7f00',
                mod_linewidth = 0.5,
                mod_linetype = 'solid',
                
                obs_fill = '#fed9a6',
                obs_colour = 'gray10',
                
                pointsize = 2,
                
                map_mb_breaks = MAP_TEMPLATE_MB_BREAKS,
                map_rmse_breaks = MAP_TEMPLATE_RMSE_BREAKS,
                map_nmb_breaks = MAP_TEMPLATE_NMB_BREAKS,
                map_r_breaks = MAP_TEMPLATE_R_BREAKS
    )
  ),
  
  pm10_concentration = list(
    units = 'ug/m3',
    
    maps = list(testref_breaks = 0.5 * MAP_TEMPLATE_BREAKS,
                absdiff_breaks = 0.1 * MAP_TEMPLATE_DIFF_BREAKS,
                reldiff_breaks = MAP_TEMPLATE_DIFF_BREAKS
    ),
    
    mobs = list(lab = 'PM[10]',
                
                mod_colour = '#a65628',
                mod_linewidth = 0.5,
                mod_linetype = 'solid',
                
                obs_fill = '#e5d8bd',
                obs_colour = 'gray10',
                
                pointsize = 2,
                
                map_mb_breaks = MAP_TEMPLATE_MB_BREAKS,
                map_rmse_breaks = MAP_TEMPLATE_RMSE_BREAKS,
                map_nmb_breaks = MAP_TEMPLATE_NMB_BREAKS,
                map_r_breaks = MAP_TEMPLATE_R_BREAKS
    )
  )
)
  