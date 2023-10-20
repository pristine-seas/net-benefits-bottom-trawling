### ----------------------------------------------------------------------------
### Decision making framework - Modeling functions
### ----------------------------------------------------------------------------

### Bimomass growth function
GrowStock <- function(B, r, K, harvest_mt){
  
  B_tplus <- B + r * B * (1 - (B/K)) - harvest_mt
  
  return(B_tplus)
  
}

# ### Bimomass growth function using B/Bmsy instead of B... 
# biomass_growth_Bmsy <- function(B_t, r, K, harvest_f){
#   
#   B_tplus <- B_t + r*B_t*(1-(B_t/K)) - harvest_f
#   
#   return(B_tplus)
#   
# }

# ------------------------------------------------------------------------------

### Fuel Costs [fleet-level]
FuelCosts <- function(E_active_kwh, frac_fishing, p_fuel_usd_mt, KW, avg_KW, avg_KW_aux, SFC_g_kwh, SFC_aux_g_kwh = 217, 
                      LF_fishing = 0.75, LF_cruising = 1, LF_fishing_aux = 0.5, LF_cruising_aux = 0.3){
  
  # Calculate hours
  h_fishing <- (E_active_kwh*frac_fishing)/KW
  h_cruising <- (E_active_kwh*(1-frac_fishing))/KW
  
  # Total amount of fuel consumed by the main engine (g)
  fuel_consumed_g <- SFC_g_kwh * avg_KW * ((h_fishing*LF_fishing) + (h_cruising*LF_cruising))
  
  # Total amount of fuel consumed by the aux engine (g)
  fuel_consumed_g_aux <- SFC_aux_g_kwh * avg_KW_aux * ((h_fishing*LF_fishing_aux) + (h_cruising*LF_cruising_aux))

  # Combine
  fuel_consumed_mt_out <- (fuel_consumed_g + fuel_consumed_g_aux)/1e6
  fuel_consumed_l_out <- fuel_consumed_mt_out * 1388.9 # 1 mt = 1388.9 litres
  fuel_cost_out <- fuel_consumed_mt_out * (p_fuel_usd_mt*1.5)
  
  return(list(fuel_consumed_l = fuel_consumed_l_out,
              fuel_consumed_mt = fuel_consumed_mt_out,
              fuel_cost_usd = fuel_cost_out))
}

# ------------------------------------------------------------------------------

### Labor Costs/Direct Employment Value [fleet-level]
LaborCosts <- function(E_active_kwh, KW, crew_wage_usd_h){
  
  # V1 - wasn't yielding correct values
  # direct_person_hours <- (E_active_kwh/KW)*crew_size
  # 
  # # Calculate labor utilized
  # direct_person_days <- ((E_active_kwh/(KW*24))) * crew_size
  # direct_fte <- direct_person_days/83 # Check on this calculation
  # 
  # # Calculate labor costs
  # labor_cost <- direct_person_days * crew_wage_usd_person_day
  
  # V2
  labor_cost <- (E_active_kwh/KW) * crew_wage_usd_h
  
  return(list(direct_fte_crew = 0,
              labor_cost_usd = labor_cost))
}

# ------------------------------------------------------------------------------

### Fisheries profits [fleet-level]
# If version == "1", subsidies are not included in calculation
# If version == "2", subsidies are included in calculation
Profits <- function(q, E_active_kwh, frac_fishing, phi, total_costs, B, p_exvessel_usd_mt, bad_subs_usd_kwh = NULL, version = "2"){
  
  # Harvest and revenue 
  harvest <- pmax(q * (E_active_kwh * frac_fishing) * (B * phi), 0)
  revenue <- p_exvessel_usd_mt * harvest
  
  # Profits
  if(version == "1"){
    
    subsidies <- NA
    
    pi <- revenue - total_costs
    
  }else if(version == "2"){
    
    subsidies <- E_active_kwh * bad_subs_usd_kwh
    
    pi <- revenue - total_costs + subsidies
    
  }
  
  return(list(harvest_mt = harvest,
              revenue_usd = revenue,
              subsidies_usd = subsidies,
              profits_usd = pi))
}

# # ------------------------------------------------------------------------------
# 
# ### Indirect employment [fleet-level calculation]
# # 
# indirect_employment_f <- function(harvest_f, frac_processing_f, kappa, processing_wage){
#   
#   # # Stop execution if following conditions are not met:
#   # stopifnot(length(frac_processing_f) == 1,
#   #           length(kappa) == 1,
#   #           length(processing_wage) == 1)   # anything other than a single value is provided 
#   
#   # Get value of processing sector employment
#   indirect_fte <- (harvest_f)*frac_processing_f*kappa
#   upsilon <- indirect_fte*processing_wage
#   
#   return(list(indirect_fte = indirect_fte,
#               upsilon = upsilon))
# }

# ------------------------------------------------------------------------------

### Protein supply [fleet-level calculation]
ProteinProvisioning <- function(harvest_mt, frac_consumption, protein_content_g_mt, p_protein_usd_g){
  
  # Get magnitude of catch provided for human consumption (mt)
  food_provided <- harvest_mt * frac_consumption
  
  # Get protein content (g)
  protein_provided <- food_provided * protein_content_g_mt
  
  # Value (usd)
  protein_value <- protein_provided * p_protein_usd_g
  
  return(list(food_provided_mt = food_provided,
              protein_provided_g = protein_provided,
              protein_value_usd = protein_value))
}

# ------------------------------------------------------------------------------

### Carbon Emitted [fleet-level calculation]
CarbonEmitted <- function(fuel_consumed_mt, t, emissions_factor = 3.17, c_to_co2_conversion = 0.2725, cost_carbon_usd_mt #E_f_t, KW_f, FCR_f 
){
  
  # Get mt of CO2 emitted
  co2_emitted_mt <- fuel_consumed_mt*emissions_factor
  
  # Get mt of C emitted
  c_emitted_mt <- co2_emitted_mt * c_to_co2_conversion
  
  # Get total value of carbon emitted and disturbed
  c_value_usd <-  c_emitted_mt * (cost_carbon_usd_mt/((1+0.05)^t)) # Discount this
    
  return(list(fuel_co2_emitted_mt = co2_emitted_mt,
              fuel_c_emitted_mt = c_emitted_mt,
              fuel_c_value_usd = c_value_usd))
}

# ------------------------------------------------------------------------------

### Swept volume ratio [fleet-level calculation]
SVR <- function(E_active_kwh, frac_fishing, KW, dist_m_h, dist_m_kwh, W_m, A_km3, A_km2, penetration_depth_m){
  
  # This was V1 of the calculation, but it wasn't returning values on the correct order of magnitude
  # # Distance swept (m)
  # area_swept <- ((E_active_kwh/KW)*frac_fishing) * dist_m_h * W_m
  # 
  # # Volume swept (km3)
  # volume_swept <- (penetration_depth_m * area_swept)/1e9 # convert m3 to km3
  # 
  # # SVR (ratio)
  # svr <- volume_swept/A_km3
  
  # This was the V2 calculation, also returning values a bit too low
  # area_swept2 <- (((E_active_kwh/KW) * frac_fishing) * dist_m_h * W_m)/1e6
  # frac_area_swept2 <- area_swept2 / (A_km3)
  # svr2 <- frac_area_swept2 * penetration_depth_m
  
  # Turns out that since we calculate the fishing fraction from kwh that we should use that instead of hours and get the distance trawled per kwh
  area_swept <- ((E_active_kwh * frac_fishing) * dist_m_kwh * W_m)/1e6
  frac_area_swept <- area_swept / (A_km2)
  svr <- frac_area_swept * penetration_depth_m # penetration depth in meters is the same as the penetration depth as a fraction of the first meter
  
  return(svr)
}

# ------------------------------------------------------------------------------

### Carbon Disturbed [fleet-level]
CarbonDisturbed <- function(svr, prop_resettle = 0.87, prop_labile, deg_rate_constant, t, carbon_mt, depletion_factor, cost_carbon_usd_mt, bau_sed_co2_emitted = NA, co2_to_c_conversion = 0.2725, c_to_co2_conversion = 3.67, co2_mt_to_mol = 22722){
  
  # Fraction released 
  frac_released <- svr * prop_resettle * prop_labile * (1-exp(-deg_rate_constant*t))
  
  # Magnitude of released carbon (mt? or other units?)
  c <- carbon_mt * depletion_factor * frac_released
  
  # Magnitude of released CO2 (mmol)
  co2_mmol <- c * co2_mt_to_mol * 1000 * c_to_co2_conversion # Turns units of C into mmol of CO2
  
  # Magnitude of CO2 emissions (mt)
  co2_mt = round(co2_mmol / (co2_mt_to_mol*1000), 3)
  
  # Convert CO2 emissions (mt) to C emissions (mt)
  c_mt = co2_mt * co2_to_c_conversion
  
  # Get C value
  c_value <- co2_mt * (cost_carbon_usd_mt/((1+0.05)^t)) # Using CO2 here, discount social cost of carbon
  
  # Check to see if co2 emissions are less than BAU - if so, value the difference. 
  co2_diff <- bau_sed_co2_emitted - co2_mt
  c_credit_value <- ifelse(co2_diff > 0, co2_diff*cost_carbon_usd_mt, 0)

  return(list(sed_co2_emitted_mt = co2_mt,
              sed_c_emitted_mt = c_mt,
              sed_c_value_usd = c_value,
              c_credit_value_usd = c_credit_value))
}

# ------------------------------------------------------------------------------

### Discards [fleet-level calculation]
Discards <- function(harvest_mt, frac_discarded, p_discards_usd_mt){
  
  # Get magnitude of likely discards (mt)
  discards <- harvest_mt * frac_discarded
  
  # Value (usd)
  discard_value <- discards * p_discards_usd_mt
  
  return(list(discards_mt = discards,
              discard_value_usd = discard_value))
}
