### ----------------------------------------------------------------------------
### Functions for C efflux analysis --------------------------------------------
### ----------------------------------------------------------------------------

# # Function to get effort from the binned effort table by area/fleet
# getFleetEffort <- function(fleet_name, 
#                            df,
#                            connection,
#                            bq_table = "gfw_binned_effort_by_ssvid",
#                            type = "ais",
#                            group_var = "flag",
#                            effort_var = "fishing_hours_trawl"){
#   
#   # Get all vessel-years for the area/fleet of interest
#   fleet <- df %>%
#     {if (fleet_name!="ALL") dplyr::filter(., !!as.symbol(group_var) == fleet_name) else .} %>%
#     dplyr::select(ssvid, year, p_depth_m)
#   
#   # Get all effort by year for that area/fleet
#   effort <- connection %>%
#     tbl(bq_table) %>%
#     inner_join(fleet) %>%
#     dplyr::filter(!!as.symbol(effort_var) > 0) %>%
#     group_by(year, lon_bin, lat_bin) %>%
#     summarise(area_km2 = sum(swept_area_m2_trawl, na.rm = T)/1e6, # convert m2 to km2
#               vol_km3 = sum(p_depth_m*swept_area_m2_trawl, na.rm = T)/1e9) %>% # convert m3 to km3
#     ungroup() %>%
#     dplyr::select(year, lon_bin, lat_bin, vol_km3, area_km2) %>%
#     collect() %>%
#     mutate(group = fleet_name)
#   
#   return(effort)
#   
# }

# Make raster of swept volume
estimateSV <- function(effort_df, x_var = "lon_bin", y_var = "lat_bin"){
  
  sv <- effort_df %>% 
    dplyr::select(x = (!!as.name(x_var)), y = (!!as.name(y_var)), swept_vol_km3, year) %>% 
    group_split(year, .keep = F) %>%
    map(.f = terra::rast,
        type="xyz",
        crs = "+proj=longlat +ellps=WGS84 +datum=WGS84 +no_defs")
  
  names(sv) <- paste0("sv_", unique(effort_df$year))
  
  return(sv)
  
}

# # Crop model rasters
# cropParams <- function(params, crop_ext){
#   
#   # Crop parameters 
#   params <- terra::crop(params,
#                         crop_ext)
#   return(params)
#   
# }

# Estimate swept volume ratio
estimateSVR <- function(sv, params){
  
  # if(carbon_to_use == "regular"){
  #   c_rast <- params$carbon
  # }else if(carbon_to_use == "interpolated"){
  #   c_rast <- params$carbon_filled
  # }
  
  svr <- sv %>% 
    map(.f = terra::resample, 
        y = params$cell_km3, 
        method = "bilinear") %>% 
    map(.f = ~.x/params$cell_km3) %>% 
    terra::rast() 
  
  names(svr) <- str_replace(names(sv),  "sv", "svr")
  
  return(svr)
  
}

# Estimate CO2 flux from disturbed sediment
calculateCO2Flux <- function(svr, params, atmospheric_fraction = 0.55, p_crd = 0.87, co2_mt_to_mol = 22722, c_to_co2_conversion = 3.67,
                             k_to_use = "regular", carbon_to_use = "regular"){
  
  if(k_to_use == "regular"){
    k_use <- params$k_decay
    suf <- "_1"
  }else if(k_to_use == "10th"){
    k_use <- params$k_decay_0.1
    suf <- "_0.1"
  }else if(k_to_use == "100th"){
    k_use <- params$k_decay_0.01
    suf <- "_0.01"
  }
  
  if(carbon_to_use == "regular"){
    c_rast <- params$carbon
  }else if(carbon_to_use == "interpolated"){
    c_rast <- params$carbon_filled
  }
  
  # Fraction of total organic carbon in first m of marine sediments that is remineralized to aqueous CO2 (from Sala et al. 2021):
  frac_released <- svr * p_crd * params$p_labile * (1-exp(-k_use*1))
  
  # Amount of carbon remineralized that gets released to atmosphere (mt)
  c <- c_rast * params$depletion_factor * frac_released * atmospheric_fraction
  
  # Convert mt of carbon to mmol of CO2
  co2 <- c * co2_mt_to_mol * 1e3 * c_to_co2_conversion # Turns units of C into mmol of CO2
  
  # Output
  names(co2) <-  str_replace(names(svr), "svr", paste0("mmol_co2", suf))
  
  return(co2)
  
}

# Function to run all of the calculations by fleet
runFleetCalcs <- function(fleet_name, 
                          fleet_effort_df, 
                          params, 
                          crop_ext, 
                          eez_areas,
                          atmospheric_fraction = 0.55, 
                          save_dir,
                          co2_mt_to_mol = 22722, c_to_co2_conversion = 3.67, co2_to_c_conversion = 0.2725,
                          c_layer = "regular"
                          ){
  
  fleet_sv <- estimateSV(effort_df = fleet_effort_df)
  
  fleet_params <- params
  #fleet_params <- cropParams(params = params, crop_ext = crop_ext)
  
  fleet_svr <- estimateSVR(sv = fleet_sv, params = fleet_params)
  
  fleet_co2_efflux <- calculateCO2Flux(svr = fleet_svr, params = fleet_params, atmospheric_fraction = atmospheric_fraction, k_to_use = "regular", carbon_to_use = c_layer)
  fleet_co2_efflux_0.1 <- calculateCO2Flux(svr = fleet_svr, params = fleet_params, atmospheric_fraction = atmospheric_fraction, k_to_use = "10th", carbon_to_use = c_layer)
  fleet_co2_efflux_0.01 <- calculateCO2Flux(svr = fleet_svr, params = fleet_params, atmospheric_fraction = atmospheric_fraction, k_to_use = "100th", carbon_to_use = c_layer)
  
  # Start putting results together
  print("Creating results raster")
  fleet_results <- fleet_params
  
  add(fleet_results) <- fleet_co2_efflux
  add(fleet_results) <- fleet_co2_efflux_0.1
  add(fleet_results) <- fleet_co2_efflux_0.01
  
  add(fleet_results) <- fleet_svr
  
  # Rasterize EEZ areas of interest and add
  
   eez_index_r <- fasterize(eez_areas, raster(fleet_results), field = "eez_id", fun="first")
   eez_index_rast <- rast(eez_index_r)
  
  add(fleet_results) <- eez_index_rast
  
  # Save as a raster
  terra::writeRaster(fleet_results,
                     file.path(save_dir, paste0("sediment_emissions_pixel_", fleet_name,".tif")),
                     overwrite = T)
  
  # And convert to a dataframe
  print("Converting to data frame")
  fleet_results_df <- fleet_results %>%
    terra::as.data.frame(xy = T) %>%
    rename(lon = x,  lat = y) %>%
    dplyr::filter(!is.na(carbon)) |>
    rename(eez = layer)
  
  # And create cleaner version
  fleet_results_df_out <- fleet_results_df %>%
    pivot_longer(cols = c(contains("mmol"), contains("svr"))) %>%
    dplyr::filter(!is.na(value)) %>%
    mutate(k_value = case_when(grepl("_1_", name) ~ "1",
                               grepl("_0.1_", name) ~ "0.1",
                               grepl("_0.01_", name) ~ "0.01"),
           variable = case_when(grepl("mmol_co2", name) ~ "mmol_co2",
                                grepl("svr", name) ~ "svr"),
           year = case_when(grepl("mmol_co2", name) ~ str_sub(name, -4),
                            grepl("svr", name) ~ str_sub(name, -4))) %>%
    mutate(year = as.numeric(year),
           fleet = fleet_name) %>%
    dplyr::select(-name) %>%
    pivot_wider(names_from = variable, values_from = value) |>
    arrange(year, eez, lat, lon)
  
  # Save .csv (aggregate fleet only)
  if(fleet_name == "ALL"){
    
    write_csv(fleet_results_df_out,
              file.path(save_dir, paste0("sediment_emissions_pixel_", fleet_name,".csv")))

  }
  
  # And finally, summaries by year
  fleet_summary_df <- fleet_results_df_out %>%
    group_by(year, eez, fleet, k_value) %>%
    summarize(n_pixels = n(),
              carbon = sum(carbon, na.rm = T),
              avg_depletion_factor = mean(depletion_factor, na.rm = T),
              avg_p_labile = mean(p_labile, na.rm = T),
              avg_k_decay = mean(k_decay, na.rm = T),
              area_km2 = sum(cell_km2, na.rm = T),
              area_km3 = sum(cell_km3, na.rm = T),
              mmol_co2 = sum(mmol_co2, na.rm = T),
              avg_svr = mean(svr, na.rm = T)) %>%
    mutate(co2_emissions_mt = round(mmol_co2/(co2_mt_to_mol*1000), 3),
           c_emissions_mt = co2_emissions_mt * co2_to_c_conversion)
  
  svr <- fleet_summary_df |> dplyr::filter(is.na(k_value)) |> dplyr::select(year, eez, fleet, avg_svr) 
  
  fleet_summary_df <- fleet_summary_df %>% dplyr::filter(!is.na(k_value)) |> dplyr::select(-avg_svr) |>
    left_join(svr, by = c("year", "eez", "fleet"))
  
  return(fleet_summary_df)
}