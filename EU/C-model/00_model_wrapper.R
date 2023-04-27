### ----------------------------------------------------------------------------
### Decision making framework - Model wrapper
### ----------------------------------------------------------------------------

# Fleet input needs to include the following components 
## Profits
# p_ex_t: Ex-vessel price (single value or timeseries per fleet) [$]
# q: Catchability (single value per fleet) [kWh^-1]
# E_t: Total effort for the fleet (timeseries per fleet)
# B_t: Total biomass (timeseries)
# phi: Fraction of biomass accessible to the fleet (single value per fleet)
# subs_t: Total subsidies provided to the fleet (timseries per fleet)

## Costs
# frac_total_costs: Fraction that fuel and labor make up of total costs (single value per fleet)
# T_t: Time spent at sea (Timeseries by position + vessel, by vessel, or by fleet)
# mu: Fuel consumption (Timeseries by postion + vessel, by vessel, or by fleet)
# p_fuel_t: Price of fuel (timeseries)
# KW: Total Engine power (timeseries by vessel or by fleet)

RunModel <- function(fleet_input, n_years){
  
  # Time 
  time <- seq(1, n_years, by = 1)
  
  # Set up output containers
  ## Fishery profits
  profits <- tibble(t = time, harvest = NA, revenue = NA, costs = NA, profit = NA, profit_subs = NA)
  
  ## Direct employment
  direct_employment <- tibble(t = time, direct_fte = NA, direct_value = NA)
  
  ## Indirect employment
  indirect_employment <- tibble(t = time, indirect_fte = NA, indirect_value = NA)
  
  ## Food provisioning
  food_provisioning <- tibble(t = time, food_provided = NA, food_value = NA)
  
  ## Carbon
  food_provisioning <- tibble(t = time, food_provided = NA, food_value = NA)
  
  # Run model for time 
  for(i in 1:length(time)){
    
    
  }
}