### ----------------------------------------------------------------------------
### Decision making framework - Modeling functions
### ----------------------------------------------------------------------------

### Bimomass growth function
biomass_growth <- function(B_t, r, K, harvest_f){
  
  B_tplus <- B_t + r*B_t*(1-(B_t/K)) - harvest_f
  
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

### Fisheries profits [fleet-level]
# If version == "1", subsidies are not included in calculation; if version == "2", subsidies are included in calculation
# Lengths of catchability (q_f), effort (E_f_t), the portion of biomass accessible to the fleet (phi_f), and subsidy (subs_f, if relevant) inputs must be the same. Biomass (B_t) and exvessel price (p_exvessel_t) must be single values. 
profits_f <- function(q_f, E_f_t, frac_fishing_f, phi_f, TC_f, subs_f = NULL, version = "1", B_t, p_exvessel_t){
  
  # # Stop execution if following conditions are not met: 
  # stopifnot(length(q_f) == length(E_f_t), # fleet inputs are not same length
  #           length(q_f) == length(phi_f), # fleet inputs are not same length
  #           length(q_f) == length(TC_f), # fleet_inputs are not same length
  #           length(B_t) == 1, # anything other than a single value is provided for fraction of total costs
  #           length(p_exvessel_t) == 1) # anything other than a single value is provided for biomass
  
  # Harvest and revenue 
  harvest <- pmax(q_f*(E_f_t*frac_fishing_f)*(B_t*phi_f), 0)
  revenue <- p_exvessel_t*harvest
  
  if(version == "1"){
  
    pi <- revenue - TC_f
    pi_subs <- pi
    
  }else if(version == "2"){
    
    pi <- revenue - TC_f
    pi_subs <- pi + subs_f
    
  }
  return(list(harvest = harvest,
              revenue = revenue,
              costs = TC_f,
              pi = pi,
              pi_subs = pi_subs))
}

# ------------------------------------------------------------------------------

### Total Costs [fleet-level or vessel-level calculation] 
# Takes vessel-level or fleet-level fuel and labor costs, but returns are single value. 
# Lengths of provided fuel and labor costs must be the same (single value for fleet-level calculation or values for each vessel for vessel-level calculation)
total_costs <- function(FC, LC, frac_total_costs_f){
    
  # Stop execution if following conditions are not met: 
  stopifnot(length(FC) == length(LC)) # fuel and labor cost inputs must be the same length
            
  # Get single value of total costs for each fleet or vessel
  TC = (FC + LC)/frac_total_costs_f
  
  # Return
  return(TC)
    
}

# ------------------------------------------------------------------------------

### Fuel Costs [vessel-level]
# Notes: lengths of provided times and loading factors must be the same (single value if mapping function over positions or vectors of values)
fuel_costs_i <- function(T_j, LF_j, KW_i, SFC_i, p_fuel_t){
  
  # Stop execution if following conditions are not met: 
  # - vectors of times at each position and loading factors at each position are not the same length
  # - if anything other than a single value is provided for engine power (KW), specific fuel consumption (SFC), or price of fuel in that time step (p_fuel_t)
  # stopifnot(length(T_j) == length(LF_j), 
  #           length(KW_i) == 1,
  #           length(SFC_i) == 1,
  #           length(p_fuel_t) == 1)

  # Calculate fuel costs for each vessel
  FC_i = sum(T_j*LF_j*KW_i*SFC_i*p_fuel_t, na.rm = T)
  
  # Return a single value
  return(FC_i)
}

### Fuel Costs [fleet-level]
# Notes: all inputs should be a single value 
fuel_costs_f <- function(KW_f, SFC_f, frac_fishing_f, E_f_t, LF_fishing_f, LF_cruising_f, p_fuel_t){
  
  # # Stop execution if following conditions are not met: 
  # stopifnot(length(KW_f) == 1,
  #           length(SFC_f) == 1,
  #           length(frac_fishing_f) == 1,
  #           length(E_f_t) ==1,
  #           length(LF_fishing_f) == 1,
  #           length(LF_cruising_f) == 1,
  #           length(p_fuel_t) == 1)# anything other than a single value is provided for any input
  
  # Calculate fuel costs for the whole fleet
  FC_f = KW_f*SFC_f*p_fuel_t*((frac_fishing_f*(E_f_t/KW_f)*LF_fishing_f) + ((1-frac_fishing_f)*(E_f_t/KW_f)*LF_cruising_f))
  
  return(FC_f)
}

# ------------------------------------------------------------------------------

### Fuel Consumption Rate [vessel-level calculation]
# Loading factor can be a vector of those at all positions, or just a single value
fuel_consumption_rate_i <- function(LF_j, KW_i, SFC_i){

  # # Stop execution if following conditions are not met:
  # stopifnot(length(KW_i) == 1,
  #           length(SFC_i) == 1)   # anything other than a single value is provided for engine power (KW) or specific fuel consumption (SFC)

  # Calculate fuel consumption rate for each vessel across all positions
  FCR_i = sum(LF_j*KW_i*SFC_i, na.rm = T)

  # Return a single value
  return(FCR_i)
}

### Fuel Consumption Rate [fleet-level]
# 
fuel_consumption_rate_f <- function(KW_f, SFC_f, frac_fishing_f, LF_fishing_f, LF_cruising_f){

  # # Stop execution if following conditions are not met: 
  # stopifnot(length(KW_f) == 1,
  #           length(SFC_f) == 1,
  #           length(frac_fishing_f) == 1,
  #           length(LF_fishing_f) == 1,
  #           length(LF_cruising_f) == 1) # anything other than a single value is provided for any input

  # Calculate fuel consumption rate for each vessel
  FCR_f = KW_f*SFC_f*((frac_fishing_f*LF_fishing_f) + ((1-frac_fishing_f)*LF_cruising_f))

  # Return a single value
  return(FCR_f)
}

# ------------------------------------------------------------------------------

### Labor Costs [vessel-level]
# 
labor_costs_i <- function(days_at_sea_i, crew_size_i, crew_wage_f){
  
  # # Stop execution if following conditions are not met:
  # stopifnot(length(days_at_sea_i) == 1,
  #           length(crew_size_i) == 1,
  #           length(crew_wage_f) == 1)   # anything other than a single value is provided
  
  # Calculate labor costs for the vessel
  LC_i <- days_at_sea_i*crew_size_i*crew_wage_f
  
  return(LC_i)
}

### Labor Costs [fleet-level] - ALSO direct employment
# 
labor_costs_f <- function(E_f_t, KW_f, crew_size_f, crew_wage_f){
  
  # # Stop execution if following conditions are not met:
  # stopifnot(length(E_f_t) == 1,
  #           length(KW_f) == 1,
  #           length(crew_size_f) == 1,
  #           length(crew_wage_f) == 1)   # anything other than a single value is provided
  
  # Calculate labor costs for the vessel
  direct_person_days <- (E_f_t/(24*KW_f))*crew_size_f
  direct_fte <- direct_person_days/83

  LC_f <- direct_person_days*crew_wage_f
  
  return(list(direct_fte = direct_fte,
              LC_f = LC_f))
}

# ------------------------------------------------------------------------------

### Indirect employment [fleet-level calculation]
# 
indirect_employment_f <- function(harvest_f, frac_processing_f, kappa, processing_wage){
  
  # # Stop execution if following conditions are not met:
  # stopifnot(length(frac_processing_f) == 1,
  #           length(kappa) == 1,
  #           length(processing_wage) == 1)   # anything other than a single value is provided 
  
  # Get value of processing sector employment
  indirect_fte <- (harvest_f)*frac_processing_f*kappa
  upsilon <- indirect_fte*processing_wage
  
  return(list(indirect_fte = indirect_fte,
              upsilon = upsilon))
}

# ------------------------------------------------------------------------------

### Domestic food provisioning [fleet-level calculation]
# 
food_provisioning_f <- function(harvest_f, frac_consumption_f, protein_content_f, p_protein_t){
  
  # # Stop execution if following conditions are not met:
  # stopifnot(length(frac_consumption_f) == 1,
  #           length(protein_content_f) == 1,
  #           length(p_protein_t) == 1)   # anything other than a single value is provided 
  
  # Get value of replacement protein
  food_provided <- harvest_f*frac_consumption_f
  protein_provided <- food_provided*protein_content_f
  phi <- protein_provided*p_protein_t
  
  return(list(food_provided = food_provided,
              protein_provided = protein_provided,
              phi = phi))
}

# ------------------------------------------------------------------------------

### Total Carbon [fleet-level calculation]
# 
carbon_f <- function(CE_f, CD_f){
  
  # Stop execution if following conditions are not met:
  stopifnot(length(CE_f) == length(CD_f))
  
  # Get total value of carbon emitted and disturbed
  sigma <- CE_f + CD_f
  
  return(sigma)
}

# ------------------------------------------------------------------------------

### Carbon Emitted [vessel-level calculation]
# 
carbon_emitted_i <- function(E_i_t, KW_i, FCR_i, emissions_factor, co2_conversion, cost_carbon_t){
  
  # # Stop execution if following conditions are not met:
  # stopifnot(length(CE) == 1,
  #           length(CD) == 1)   # anything other than a single value is provided 
  
  # Get total value of carbon emitted and disturbed
  CE_i <- ((E_i_t/KW_i)*FCR_i)*emissions_factor*co2_conversion*cost_carbon_t
  
  return(CE_i)
}

### Carbon Emitted [fleet-level calculation]
# 
carbon_emitted_f <- function(E_f_t, KW_f, FCR_f, emissions_factor, co2_conversion, cost_carbon_t){
  
  # # Stop execution if following conditions are not met:
  # stopifnot(length(CE) == 1,
  #           length(CD) == 1)   # anything other than a single value is provided 
  
  # Get total value of carbon emitted and disturbed
  CE_f <- (((E_f_t/KW_f)*FCR_f)/1000000)*emissions_factor*co2_conversion*cost_carbon_t
  
  return(CE_f)
}

# ------------------------------------------------------------------------------

### Carbon Disturbed [fleet-level]
# 
carbon_disturbed_f <- function(SVR_f, carbon_stored, cost_carbon_t, prop_resettle, prop_labile, deg_rate_constant, t = t){
  
  # # Stop execution if following conditions are not met:
  # stopifnot(length(CE) == 1,
  #           length(CD) == 1)   # anything other than a single value is provided 
  
  # Get total value of carbon emitted and disturbed
  CD_f = carbon_stored*((SVR_f*prop_resettle*prop_labile*(1-exp(-deg_rate_constant*t))))*cost_carbon_t

  return(CD_f)
}

# ------------------------------------------------------------------------------

### Swept volume ratio [vessel-level calculation]
# 
SVR_i <- function(TD_i_t, W_i, A, penetration_depth_f){
  
  # # Stop execution if following conditions are not met:
  # stopifnot(length(CE) == 1,
  #           length(CD) == 1)   # anything other than a single value is provided 
  
  # Get swept volume ration for the 
  SVR_i <- penetration_depth_f*((TD_i_t*W_i)/A)
  
  return(SVR_i)
}

### Swept volume ratio [fleet-level calculation]
# 
SVR_f <- function(E_f_t, frac_fishing_f,KW_f, dist_f, W_f, A, penetration_depth_f){
  
  # # Stop execution if following conditions are not met:
  # stopifnot(length(CE) == 1,
  #           length(CD) == 1)   # anything other than a single value is provided 
  
  # Get swept volume ration for the 
  SVR_f <- ((penetration_depth_f*(((E_f_t*frac_fishing_f)/KW_f)*dist_f)*W_f)/1e9)/A
  
  return(SVR_f)
}
