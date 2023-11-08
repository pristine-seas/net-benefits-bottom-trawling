### ----------------------------------------------------------------------------
### Decision making framework - Model wrapper
### ----------------------------------------------------------------------------

RunModel <- function(effort_multiplier = 1, fleet_input, bio_input, start_year = 2021, end_year = 2050, return = "last", fleet_names = "ALL", bau_sed_co2_emitted = NA, scc = 51){
  
  ### Time 
  time <- seq(start_year, end_year, by = 1)
  n_years = length(time)
  
  ### Rename inputs for easier use
  fi <- fleet_input
  bi <- bio_input
  f <- fleet_names
  n_f <- length(fleet_names)
  effort <- fi$E_active_kwh * effort_multiplier
  
  ### Deal with SCC
  if(length(scc) == 1){
    scc_out = rep(scc, times = length(time))
  }else{
    scc_out <- scc[which(names(scc) %in% time)]
  }
  
  ### Set up output containers
  # Fishery profits
  profit_df <- tibble(t = rep(time, each = n_f), fleet = rep(f, times = n_years), harvest = NA, revenue = NA, bad_subs = NA, fuel_costs = NA, labor_costs = NA, total_costs = NA, profits = NA)
  
  # Direct employment
  direct_employment_df <- tibble(t = rep(time, each = n_f), fleet = rep(f, times = n_years), direct_fte = NA, direct_value = NA)
  
  # # Indirect employment
  # indirect_employment_df <- tibble(t = rep(time, each = n_f), fleet = rep(f, times = n_years), indirect_fte = NA, indirect_value = NA)
   
  # Protein
  protein_df <- tibble(t = rep(time, each = n_f), fleet = rep(f, times = n_years), food_provided = NA, protein_provided = NA, protein_value = NA)
  
  # Carbon
  carbon_df <- tibble(t = rep(time, each = n_f), fleet = rep(f, times = n_years), fuel_co2_emitted = NA, fuel_c_emitted = NA, fuel_c_value = NA, sed_co2_emitted = NA, sed_c_emitted = NA, sed_c_value = NA, tot_co2_emitted = NA, tot_c_emitted = NA, tot_c_value = NA, c_credit_value = NA)
  
  # Discards
  discard_df <- tibble(t = rep(time, each = n_f), fleet = rep(f, times = n_years), discards = NA, discard_value = NA)
  
  # Subsidies
  subsidy_df <- tibble(t = rep(time, each = n_f), fleet = rep(f, times = n_years), tot_subs = NA)
  
  # Total Utility
  utility_df <- tibble(t = rep(time, each = n_f), fleet = rep(f, times = n_years), industry_utility = NA, local_utility = NA, global_utility = NA, society_utility = NA, society_utility_credits = NA, utility = NA, utility_credits = NA)
  
  # Biomass
  biomass_df <- tibble(t = time, biomass = NA, BvsK = NA)
  
  ### Biomass - will be updated throughout time
  B <- bi$B_0
  
  # Run model for time 
  for(i in 1:length(time)){
    
    # Get sed carbon emissions from BAU
    bau_sed_co2 = ifelse(length(bau_sed_co2_emitted) == length(time), bau_sed_co2_emitted[i], last(bau_sed_co2_emitted))
    
    # Get social cost of carbon
    scc <- ifelse(length(scc_out) == length(time), scc_out[i], first(scc_out))
    
    # Make a row counter to more easily combine data for multiple fleets
    re <- i*n_f
    rs <- re-(n_f-1)
    
    ### 1. Costs/Profits -------------------------------------------------------
    # Fuel - Returns a list with 3 components ("fuel_consumed_l", "fuel_consumed_mt", "fuel_cost_usd")
    FC <- FuelCosts(E_active_kwh = effort,
                    frac_fishing = fi$frac_fishing,
                    KW = fi$KW,
                    avg_KW = fi$avg_KW, 
                    avg_KW_aux = fi$avg_KW_aux,
                    SFC_g_kwh = fi$SFC_g_kwh,
                    p_fuel_usd_mt = fi$p_fuel_usd_mt)
    
    # Labor - Returns a list with 2 components ("direct_fte_crew", "labor_cost_usd")
    LC <- LaborCosts(E_active_kwh = effort,
                     KW = fi$KW,
                     crew_wage_usd_h = fi$crew_wage_usd_h)
    
    # Total costs - Single value per fleet
    TC <- (FC$fuel_cost_usd + LC$labor_cost_usd) / fi$frac_total_costs

    # Profits - Returns a list with 4 components ("harvest_mt", "revenue_usd", "subsidies_usd", "profits_usd")
    profits <- Profits(q = fi$q,
                       E_active_kwh = effort,
                       frac_fishing = fi$frac_fishing,
                       phi = fi$phi,
                       total_costs = TC,
                       B = B,
                       p_exvessel_usd_mt = fi$p_exvessel_usd_mt,
                       bad_subs_usd_kwh = fi$bad_subs_usd_kwh)
    
    profits_value <- profits$profits_usd
    
    # Save outputs
    profit_df[rs:re,] <- tibble(t = rep(i, n_f), fleet = fleet_names, harvest = profits$harvest_mt, revenue = profits$revenue_usd, bad_subs = profits$subsidies_usd, fuel_costs = FC$fuel_cost_usd, labor_costs = LC$labor_cost_usd, total_costs = TC, profits = profits_value)
    
    ### 2. Direct Employment ---------------------------------------------------
    direct_e_value <- LC$labor_cost_usd # Single value
    
    direct_employment_df[rs:re,] <- tibble(t = rep(i, n_f), fleet = fleet_names, direct_fte = LC$direct_fte_crew, direct_value = direct_e_value)
    
    # ### 3. Indirect Employment -----------------------------------------------
    # upsilon_list <- indirect_employment_f(harvest_f = profit_list$harvest,
    #                                       frac_processing_f = fi$frac_processing,
    #                                       kappa = fi$kappa,
    #                                       processing_wage = fi$processing_wage)
    # 
    # # Save outputs
    # indirect_employment_df[rs:re,] <- tibble(t = rep(i, n_f), fleet = fleet_names, indirect_fte = upsilon_list$indirect_fte, indirect_value = upsilon_list$upsilon)
    
    ### 4. Protein -------------------------------------------------------------
    # Protein value - returns a list with 3 components ("food_provided_mt", "protein_provided_g", "protein_value_usd")
    protein <- ProteinProvisioning(harvest_mt = profits$harvest_mt,
                                   frac_consumption = fi$frac_consumption,
                                   protein_content_g_mt = fi$protein_content_g_mt,
                                   p_protein_usd_g = fi$p_protein_usd_g)
    
    protein_value <- protein$protein_value_usd
    
    # Save outputs
    protein_df[rs:re,] <- tibble(t = rep(i, n_f), fleet = fleet_names, food_provided = protein$food_provided_mt, protein_provided = protein$protein_provided_g, protein_value = protein_value)
    
    ### 5. Carbon --------------------------------------------------------------
    # Carbon emitted - Returns a list with 3 components ("fuel_co2_emitted_mt", "fuel_c_emitted_mt", "fuel_c_value_usd")
    CE <- CarbonEmitted(fuel_consumed_mt = FC$fuel_consumed_mt,
                        cost_carbon_usd_mt = scc,
                        t = i)
    
    # Swept volume ratio - Returns a single fraction
    svr <- SVR(E_active_kwh = effort,
               frac_fishing = fi$frac_fishing,
               KW = fi$KW,
               dist_m_h = fi$dist_m_h,
               dist_m_kwh = fi$dist_m_kwh,
               W_m = fi$W_m,
               A_km3 = fi$A_km3,
               A_km2 = fi$A_km2,
               penetration_depth_m = fi$penetration_depth_m)
    
    # Value of carbon disturbed - Returns a list with 4 components ("sed_co2_emitted_mt", "sed_c_emitted_mt", "sed_c_value_usd", "c_credit_value_usd")
    CD <- CarbonDisturbed(svr = svr,
                          prop_labile = fi$prop_labile,
                          deg_rate_constant = fi$deg_rate_constant,
                          t = i,
                          carbon_mt = fi$carbon_stored_mt,
                          depletion_factor = fi$depletion_factor,
                          cost_carbon_usd_mt = scc,
                          bau_sed_co2_emitted = bau_sed_co2)
    
    # Carbon totals
    tot_co2 <- CE$fuel_co2_emitted_mt + CD$sed_co2_emitted_mt
    tot_c <- CE$fuel_c_emitted_mt + CD$sed_c_emitted_mt
    c_value <- CE$fuel_c_value_usd + CD$sed_c_value_usd
    
    # Carbon credits 
    c_credits <- CD$c_credit_value_usd
    
    # Save outputs
    carbon_df[rs:re,] <- tibble(t = rep(i, n_f), fleet = fleet_names, fuel_co2_emitted = CE$fuel_co2_emitted_mt, fuel_c_emitted = CE$fuel_c_emitted_mt, fuel_c_value = CE$fuel_c_value_usd, sed_co2_emitted = CD$sed_co2_emitted_mt, sed_c_emitted = CD$sed_c_emitted_mt, sed_c_value = CD$sed_c_value_usd, tot_co2_emitted = tot_co2, tot_c_emitted = tot_c, tot_c_value = c_value, c_credit_value = c_credits)
    
    ### 6. Discards ------------------------------------------------------------
    # Returns a list with 2 components ("discards_mt", "discard_value_usd")
    D <- Discards(harvest_mt = profits$harvest_mt,
                  frac_discarded = fi$frac_discarded,
                  p_discards_usd_mt = fi$p_discards_usd_mt)
    
    d_value <- D$discard_value_usd
    
    discard_df[rs:re,] <- tibble(t = rep(i, n_f), fleet = fleet_names, discards = D$discards_mt, discard_value = D$discard_value_usd)
    
    ### 7. Total Subsidies -----------------------------------------------------
    # Subsidies borne by taxpayer - single value per fleet
    tot_subs_value <- fi$tot_subs_usd_kwh * effort
    
    subsidy_df[rs:re,] <- tibble(t = rep(i, n_f), fleet = fleet_names, tot_subs = tot_subs_value)
    
    ### 7. Total Utility -------------------------------------------------------
    industry_U <- profits_value
    local_U <- (direct_e_value + protein_value) - (tot_subs_value + d_value)
    global_U <- -1*(c_value)
    society_U <- (direct_e_value + protein_value) - (tot_subs_value + d_value + c_value)
    society_U_credits <- (direct_e_value + protein_value + c_credits) - (tot_subs_value + d_value + c_value)
    net_U <- (profits_value + direct_e_value + protein_value) - (tot_subs_value + d_value + c_value)
    net_U_credits <- (profits_value + direct_e_value + protein_value + c_credits) - (tot_subs_value + d_value + c_value)
    
    # Save
    utility_df[rs:re,] <- tibble(t = rep(i, n_f), fleet = fleet_names, industry_utility = industry_U, local_utility = local_U, global_utility = global_U, society_utility = society_U, society_utility_credits = society_U_credits, utility = net_U, utility_credits = net_U_credits)
    
    ### 7. Grow Stock ----------------------------------------------------------
    B_tplus <- GrowStock(B = B, r = bi$r, K = bi$K, harvest_mt = sum(profits$harvest_mt, na.rm = T))
    
    # Save
    biomass_df[i,] <- tibble(t = i, biomass = B_tplus, BvsK = B_tplus/bi$K)
    
    # Reset stock size
    B <- B_tplus
    
  }
  
  # Combine into single df
  out_df <- profit_df %>% 
    left_join(direct_employment_df, by = c("t", "fleet")) %>%
    #left_join(indirect_employment_df, by = c("t", "fleet")) %>%
    left_join(protein_df, by = c("t", "fleet")) %>%
    left_join(carbon_df, by = c("t", "fleet")) %>%
    left_join(discard_df, by = c("t", "fleet")) %>%
    left_join(subsidy_df, by = c("t", "fleet")) %>%
    left_join(utility_df, by = c("t", "fleet")) %>%
    left_join(biomass_df, by = "t") %>%
    mutate(fleet_effort_multiplier = rep(effort_multiplier, times = n_years),
           tot_effort_multiplier = sum(effort_multiplier))
  
  # Return
  if(return == "last"){
    
    return(out_df %>% dplyr::filter(t == n_years))
    
  }else if (return == "npv"){ # Remove other non-value variables... 
    
    npv_out_df <- out_df %>% 
      dplyr::select(-harvest, -contains("fte"), -contains("provided"), -biomass, -BvsK) %>%
      mutate_at(vars(!c(t, fleet, fleet_effort_multiplier, tot_effort_multiplier)), ~(./((1+0.05)^t))) %>%
      dplyr::select(-t) %>%
      group_by(fleet, fleet_effort_multiplier, tot_effort_multiplier) %>%
      summarize_all(~sum(., na.rm = T)) %>%
      ungroup()
    
    return(npv_out_df)
    
  }else{
    
    return(out_df)
    
  }
}