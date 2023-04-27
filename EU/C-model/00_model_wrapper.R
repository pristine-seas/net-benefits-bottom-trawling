### ----------------------------------------------------------------------------
### Decision making framework - Model wrapper
### ----------------------------------------------------------------------------

RunModel <- function(effort_multiplier = 1, fleet_input, bio_input, n_years = 50, return = "last"){
  
  ### Time 
  time <- seq(1, n_years, by = 1)
  
  ### Rename inputs for easier use
  fi <- fleet_input
  bi <- bio_input
  
  ### Set up output containers
  # Fishery profits
  profit_df <- tibble(t = time, harvest = NA, revenue = NA, costs = NA, profit = NA, profit_subs = NA)
  
  # Direct employment
  direct_employment_df <- tibble(t = time, direct_fte = NA, direct_value = NA)
  
  # Indirect employment
  indirect_employment_df <- tibble(t = time, indirect_fte = NA, indirect_value = NA)
  
  # Food provisioning
  food_provisioning_df <- tibble(t = time, food_provided = NA, protein_provided = NA, protein_value = NA)
  
  # Carbon
  carbon_df <- tibble(t = time, carbon_emitted = NA, carbon_disturbed = NA, carbon_value = NA)
  
  # Total Utility
  utility_df <- tibble(t = time, utility = NA)
  
  # Biomass
  biomass_df <- tibble(t = time, biomass = NA, BvsK = NA)
  
  ### Biomass - will be updated throughout time
  B <- bi$B_0
  
  # Run model for time 
  for(i in 1:length(time)){
    
    ### 1. Costs/Profits
    # Fuel
    FC_f <- fuel_costs_f(KW_f = fi$KW_f, 
                         SFC_f = fi$SFC_f, 
                         frac_fishing_f = fi$frac_fishing_f, 
                         E_f_t = fi$E_f_0 * effort_multiplier, 
                         LF_fishing_f = fi$LF_fishing_f, 
                         LF_cruising_f = fi$LF_cruising_f,
                         p_fuel_t = fi$p_fuel_t)
    
    # Labor
    LC_list <- labor_costs_f(E_f_t = fi$E_f_0 * effort_multiplier,
                               KW_f = fi$KW_f,
                               crew_size_f = fi$crew_size_f,
                               crew_wage_f = fi$crew_wage_f)
    
    # Total costs
    TC_f <- total_costs(FC = FC_f, LC = LC_list$LC_f, frac_total_costs_f = fi$frac_total_costs_f)
    
    # Profits
    profit_list <- profits_f(q_f = fi$q_f,
                             E_f_t = fi$E_f_0 *effort_multiplier,
                             frac_fishing_f = fi$frac_fishing_f,
                             phi_f = fi$phi_f,
                             TC_f = TC_f,
                             subs_f = fi$subs_f,
                             version = "2",
                             B_t = B,
                             p_exvessel_t = fi$p_exvessel_0)
    
    # Save outputs
    profit_df[i,] <- list(t = i, harvest = profit_list$harvest, revenue = profit_list$revenue, costs = TC_f, profit = profit_list$pi, profit_subs = profit_list$pi_subs)
    
    ### 2. Direct Employment
    gamma <- LC_list$LC_f
    
    direct_employment_df[i,] <- list(t = i, direct_fte = LC_list$direct_fte, direct_value = gamma)
    
    ### 3. Indirect Employment
    upsilon_list <- indirect_employment_f(harvest_f = profit_list$harvest,
                                          frac_processing_f = fi$frac_processing_f,
                                          kappa = fi$kappa,
                                          processing_wage = fi$processing_wage)
    
    # Save outputs
    indirect_employment_df[i,] <- list(t = i, indirect_fte = upsilon_list$indirect_fte, indirect_value = upsilon_list$upsilon)
    
    ### 4. Food Provisioning
    phi_list <- food_provisioning_f(harvest_f = profit_list$harvest,
                                    frac_consumption_f = fi$frac_consumption_f,
                                    protein_content_f = fi$protein_content_f,
                                    p_protein_t = fi$p_protein_t)
    
    # Save outputs
    food_provisioning_df[i,] <- list(t = i, food_provided = phi_list$food_provided, protein_provided = phi_list$protein_provided, protein_value = phi_list$phi)
    
    ### 5. Carbon
    # Fuel consumption rate
    FCR_f <- fuel_consumption_rate_f(KW_f = fi$KW_f,
                                     SFC_f = fi$SFC_f,
                                     frac_fishing_f = fi$frac_fishing_f,
                                     LF_fishing_f = fi$LF_fishing_f,
                                     LF_cruising_f = fi$LF_cruising_f)
    # Carbon emitted
    CE_f <- carbon_emitted_f(E_f_t = fi$E_f_0 * effort_multiplier,
                             KW_f = fi$KW_f,
                             FCR_f = FCR_f,
                             emissions_factor = fi$emissions_factor,
                             co2_conversion = fi$co2_conversion,
                             cost_carbon_t = fi$cost_carbon_t)
    # Swept volume ratio
    svr_f <- SVR_f(E_f_t = fi$E_f_0 * effort_multiplier,
                   frac_fishing_f = fi$frac_fishing_f,
                   KW_f = fi$KW_f,
                   dist_f = fi$dist_f,
                   W_f = fi$W_f,
                   A = fi$A,
                   penetration_depth_f = fi$penetration_depth_f)
    
    # Carbon disturbed
    CD_f <- carbon_disturbed_f(SVR_f = svr_f,
                               carbon_stored = fi$carbon_stored,
                               cost_carbon_t = fi$cost_carbon_t,
                               prop_resettle = fi$prop_resettle,
                               prop_labile = fi$prop_labile,
                               deg_rate_constant = fi$deg_rate_constant)
    
    # Total carbon
    C <- carbon_f(CE_f = CE_f, CD_f = CD_f)
    
    # Save outputs
    carbon_df[i,] <- list(t = i, carbon_emitted = CE_f, carbon_disturbed = CD_f, carbon_value = C)
    
    ### 6. Total Utility
    U <- profit_list$pi_subs + gamma + upsilon_list$upsilon - phi_list$phi - C - fi$subs_f
    
    # Save
    utility_df[i,] <- list(t = i, utility = U)
    
    ### 7. Grow stock
    B_tplus <- biomass_growth(B_t = B, r = bi$r, K = bi$K, harvest_f = profit_list$harvest)
    
    # Save
    biomass_df[i,] <- list(t = i, biomass = B_tplus, BvsK = B_tplus/bi$K)
    
    # Reset stock size
    B <- B_tplus
    
  }
  
  # Combine into single df
  out_df <- profit_df %>% 
    left_join(direct_employment_df, by = "t") %>%
    left_join(indirect_employment_df, by = "t") %>%
    left_join(food_provisioning_df, by = "t") %>%
    left_join(carbon_df, by = "t") %>%
    left_join(utility_df, by = "t") %>%
    left_join(biomass_df, by = "t") %>%
    mutate(effort_multiplier = effort_multiplier)
  
  if(return == "last"){
    return(out_df %>% dplyr::filter(t == n_years))
  }else{
    return(out_df)
  }
}