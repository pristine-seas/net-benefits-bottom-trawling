### ----------------------------------------------------------------------------
### Functions for C efflux analysis --------------------------------------------
### ----------------------------------------------------------------------------

# Function to get effort from the binned effort table by area/fleet
getFleetEffort <- function(fleet_name, 
                           df,
                           connection,
                           bq_table = "gfw_binned_effort_by_ssvid",
                           type = "ais",
                           group_var = "flag",
                           effort_var = "fishing_hours_trawl"){
  
  # Get all vessel-years for the area/fleet of interest
  fleet <- df %>%
    {if (fleet_name!="ALL") dplyr::filter(., !!as.symbol(group_var) == fleet_name) else .} %>%
    dplyr::select(ssvid, year, p_depth_m)
  
  # Get all effort by year for that area/fleet
  effort <- connection %>%
    tbl(bq_table) %>%
    inner_join(fleet) %>%
    dplyr::filter(!!as.symbol(effort_var) > 0) %>%
    group_by(year, lon_bin, lat_bin) %>%
    summarise(area_km2 = sum(swept_area_m2_trawl, na.rm = T)/1e6, # convert m2 to km2
              vol_km3 = sum(p_depth_m*swept_area_m2_trawl, na.rm = T)/1e9) %>% # convert m3 to km3
    ungroup() %>%
    dplyr::select(year, lon_bin, lat_bin, vol_km3, area_km2) %>%
    collect() %>%
    mutate(group = fleet_name)
  
  return(effort)
  
}

# Make raster of swept volume
estimateSV <- function(effort_df, x_var = "lon_bin", y_var = "lat_bin"){
  
  sv <- effort_df %>% 
    dplyr::select(x = (!!as.name(x_var)), y = (!!as.name(y_var)), vol_km3, year) %>% 
    group_split(year, .keep = F) %>%
    map(.f = terra::rast,
        type="xyz",
        crs = "+proj=longlat +ellps=WGS84 +datum=WGS84 +no_defs")
  
  names(sv) <- paste0("sv_", unique(effort_df$year))
  
  return(sv)
  
}

# Crop model rasters
cropParams <- function(params, crop_ext){
  
  # Crop parameters 
  params <- terra::crop(params,
                        crop_ext)
  return(params)
  
}

# Estimate swept volume ratio
estimateSVR <- function(sv, params){
  
  svr <- sv %>% 
    map(.f = terra::resample, 
        y = params$carbon, 
        method = "bilinear") %>% 
    map(.f = ~.x/params$cell_km3) %>% 
    terra::rast() 
  
  names(svr) <- str_replace(names(sv),  "sv", "svr")
  
  return(svr)
  
}

# Estimate CO2 flux from disturbed sediment
calculateCO2Flux <- function(svr, params, atmospheric_fraction = 0.55, p_crd = 0.87, co2_mt_to_mol = 22722, c_to_co2_conversion = 3.67){
  
  # Fraction of total organic carbon in first m of marine sediments that is remineralized to aqueous CO2 (from Sala et al. 2021):
  frac_released <- svr * p_crd * params$p_labile * (1-exp(-params$k_decay*1))
  
  # Amount of carbon remineralized that gets released to atmosphere (mt)
  c <- params$carbon * params$depletion_factor * frac_released * atmospheric_fraction
  
  # Convert mt of carbon to mmol of CO2
  co2 <- c * co2_mt_to_mol * 1e3 * c_to_co2_conversion # Turns units of C into mmol of CO2
  
  # Output
  names(co2) <-  str_replace(names(svr), "svr", "mmol_co2")
  
  return(co2)
  
}

# Function to run all of the calculations by fleet
runFleetCalcs <- function(fleet_name, 
                          df, 
                          connection, 
                          params, 
                          crop_ext, 
                          eez_raster,
                          bq_table, 
                          atmospheric_fraction = 0.55, 
                          save_dir,
                          co2_mt_to_mol = 22722, c_to_co2_conversion = 3.67, co2_to_c_conversion = 0.2725,
                          type = "ais", group_var = "flag", effort_var = "fishing_hours_trawl"){
  
  fleet_effort_df <- getFleetEffort(fleet_name = fleet_name, df = df, connection = connection, bq_table = bq_table, type = type, 
                                    group_var = group_var, effort_var = effort_var)
  
  fleet_sv <- estimateSV(effort_df = fleet_effort_df)
  
  fleet_params <- cropParams(params = params, crop_ext = crop_ext)
  
  fleet_svr <- estimateSVR(sv = fleet_sv, params = fleet_params)
  
  fleet_co2_efflux <- calculateCO2Flux(svr = fleet_svr, params = fleet_params, atmospheric_fraction = atmospheric_fraction)
  
  # Start putting results together
  print("Creating results raster")
  fleet_results <- fleet_params
  
  add(fleet_results) <- fleet_co2_efflux
  
  add(fleet_results) <- fleet_svr
  
  browser()
  
  # # Add EEZ info
  # add(fleet_results) <- eez_raster
  
  # Save as a raster
  terra::writeRaster(fleet_results,
                     file.path(save_dir, paste0("sediment_emissions_", fleet_name,".tif")),
                     overwrite = T)

  # Convert to df
  sed_emissions_by_eez_df <- sed_emissions_by_eez_rast %>%
    terra::as.data.frame(xy = T) %>%
    rename(lon = x,  lat = y) %>%
    dplyr::filter(!is.na(carbon))
  
  # And convert to a dataframe
  print("Converting to data frame")
  fleet_results_df <- fleet_results %>%
    terra::as.data.frame(xy = T) %>%
    rename(lon = x,  lat = y) %>%
    dplyr::filter(!is.na(carbon))
  
  # # Aggregate by year and EEZ and export
  # sed_emissions_by_eez_df_out <- sed_emissions_by_eez_df %>%
  #   group_by(layer) %>%
  #   summarize_at(vars(c(contains("mmol"))), ~sum(., na.rm = T)) %>%
  #   rename(eez_id = layer) %>%
  #   dplyr::filter(!is.na(eez_id)) %>%
  #   gather("year", "co2_emissions_mmol", -c(eez_id)) %>%
  #   mutate(year = str_replace(year, "mmol_co2_", "")) %>%
  #   mutate(co2_emissions_mt = round(co2_emissions_mmol/(22722*1000), 4)) %>%
  #   mutate(c_value_usd_low = co2_emissions_mt * 51,
  #          c_value_usd_high = co2_emissions_mt * 190)
  
  # And create cleaner version
  fleet_results_df_out <- fleet_results_df %>%
    pivot_longer(cols = c(contains("mmol"), contains("svr"))) %>%
    dplyr::filter(!is.na(value)) %>%
    mutate(variable = case_when(grepl("mmol_co2", name) ~ "mmol_co2",
                                grepl("svr", name) ~ "svr"),
           year = case_when(grepl("mmol_co2", name) ~ str_replace(name, "mmol_co2_", ""),
                            grepl("svr", name) ~ str_replace(name, "svr_", ""))) %>%
    mutate(year = as.numeric(year),
           fleet = fleet_name) %>%
    dplyr::select(-name) %>%
    spread(variable, value) %>%
    arrange(year, lat, lon)
  
  # Save .csv (aggregate fleet only)
  if(fleet_name == "ALL"){
    
    write_csv(fleet_results_df_out,
              file.path(save_dir, paste0("sediment_emissions_", fleet_name,".csv")))

  }
  
  # And finally, summaries by year
  fleet_summary_df <- fleet_results_df_out %>%
    group_by(year, fleet) %>%
    summarize(n_cells = n(),
              carbon = sum(carbon, na.rm = T),
              avg_depletion_factor = mean(depletion_factor, na.rm = T),
              avg_p_labile = mean(p_labile, na.rm = T),
              avg_k_decay = mean(k_decay, na.rm = T),
              area_km2 = sum(cell_km2, na.rm = T),
              area_km3 = sum(cell_km3, na.rm = T),
              avg_depth = mean(depth, na.rm = T),
              mmol_co2 = sum(mmol_co2, na.rm = T),
              avg_svr = mean(svr, na.rm = T)) %>%
    mutate(co2_emissions_mt = round(mmol_co2/(co2_mt_to_mol*1000), 3),
           c_emissions_mt = co2_emissions_mt * co2_to_c_conversion)
  
  return(fleet_summary_df)
}