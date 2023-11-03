### ----------------------------------------------------------------------------
### Functions for C efflux analysis --------------------------------------------
### ----------------------------------------------------------------------------

# Function to get effort from the binned effort table by fleet 
getFleetEffort <- function(fleet_name, 
                           df,
                           connection,
                           bq_table = "gfw_binned_effort_by_ssvid",
                           type = "ais"){
  
  # Get all vessel-years for that fleet
  fleet <- df %>%
    {if (fleet_name!="ALL") dplyr::filter(., flag == fleet_name) else .} %>%
    dplyr::select(ssvid, year, p_depth_m)
  
  # Get all effort by year for that fleet
  effort <- connection %>%
    tbl(bq_table) %>%
    inner_join(fleet) %>%
    dplyr::filter(fishing_hours > 0) %>%
    group_by(year, lon_bin, lat_bin) %>%
    summarise(area_km2 = sum(swept_area_m2, na.rm = T)/1e6, # convert m2 to km2
              vol_km3 = sum(p_depth_m*swept_area_m2, na.rm = T)/1e9) %>% # convert m3 to km3
    ungroup() %>%
    dplyr::select(year, lon_bin, lat_bin, vol_km3, area_km2) %>%
    collect() %>%
    mutate(flag = fleet_name)
  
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
  
  # Fraction released 
  frac_released <- svr * p_crd * params$p_labile * (1-exp(-params$k_decay*1)) * atmospheric_fraction
  
  # Magnitude of released carbon
  c <- params$carbon * params$depletion_factor * frac_released
  
  # Magnitude of released CO2 (mmol)
  co2 <- c * co2_mt_to_mol * 1e3 * c_to_co2_conversion # Turns units of C into mmol of CO2
  
  # Output
  names(co2) <-  str_replace(names(svr), "svr", "mmol_co2")
  
  return(co2)
  
}

# Function to run all of the calculations by fleet
runFleetCalcs <- function(fleet_name, df, connection, params, crop_ext, bq_table, atmospheric_fraction = 0.55, type = "ais", 
                          co2_mt_to_mol = 22722, c_to_co2_conversion = 3.67, co2_to_c_conversion = 0.2725, 
                          c_price_usd_mt_low = 51, c_price_usd_mt_high = 190){
  
  fleet_effort_df <- getFleetEffort(fleet_name = fleet_name, df = df, connection = connection, bq_table = bq_table, type = type)
  
  fleet_sv <- estimateSV(effort_df = fleet_effort_df)
  
  fleet_params <- cropParams(params = params, crop_ext = crop_ext)
  
  fleet_svr <- estimateSVR(sv = fleet_sv, params = fleet_params)
  
  fleet_co2_efflux <- calculateCO2Flux(svr = fleet_svr, params = fleet_params, atmospheric_fraction = atmospheric_fraction)
  
  # Start putting results together
  print("Creating results raster")
  fleet_results <- fleet_params
  
  add(fleet_results) <- fleet_co2_efflux
  
  add(fleet_results) <- fleet_svr
  
  # Save as a raster
  terra::writeRaster(fleet_results,
                     file.path(eu_project_dir, "data", "02-processed", "emissions", "sediment-efflux", paste0(type, "_", fleet_name,"_results.tif")),
                     overwrite = T)
  
  # And convert to a dataframe
  print("Converting to data frame")
  fleet_results_df <- fleet_results %>%
    terra::as.data.frame(xy = T) %>%
    rename(lon = x,  lat = y)
  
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
              file.path(eu_project_dir, "data", "02-processed", "emissions", "sediment-efflux", paste0(type, "_", fleet_name,"_results.csv")))
    
  }
  
  #Note - There was an error in this portion, causing the volume of CO2 emissions to be way too high. I don't think we should have been dividing by 0.277 when converting mmol of CO2 back to metric tons of CO2. This factor should have come into play in the next step, converting CO2 to C (which it was).
  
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
           #round(mmol_co2/(22722*1000)/0.277, 3) - ERROR FROM EARLIER, KEEPING FOR REFERENCE,
           c_emissions_mt = co2_emissions_mt * co2_to_c_conversion,
           c_value_usd_low = co2_emissions_mt * c_price_usd_mt_low, # Using CO2 to value
           c_value_usd_high = co2_emissions_mt * c_price_usd_mt_high) # Using CO2 to value
  
  return(fleet_summary_df)
}