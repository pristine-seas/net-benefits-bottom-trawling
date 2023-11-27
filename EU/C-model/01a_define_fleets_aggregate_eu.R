### ----------------------------------------------------------------------------
### Define Fleets and Prep Model Inputs - Europe
### Version 1: Aggregate Fleet + Aggregate Stock
### ----------------------------------------------------------------------------

# Setup ------------------------------------------------------------------------

# Source helper script
source(here::here("common.R"))

# Version
version <- "_v2"

# Step 1: Wrangle biological information ---------------------------------------
# Let's use the upsides database for now, but we'll potentially this with more updated data from RAM 
country_names <- countrycode::countrycode(c(eu_states_iso3, other_states_iso3, eu_territories_iso3, other_territories_iso3),
                                          "iso3c", "country.name")

bio_data_raw <- read_csv(file.path(emLab_data_dir, "upsides", "ProjectionData.csv")) %>%
  janitor::clean_names() %>%
  dplyr::filter(country %in% country_names)

# We're going to create an aggregate "trawlfish" stock using this information
bio_data_out <- bio_data_raw %>%
  dplyr::filter(scenario %in% c("Historic", "All Stocks")) %>% # We do have an "all stocks" projection, so we actually have this estimated through 2050. 
  group_by(year) %>%
  summarize(n_stocks = n_distinct(id_orig),
            biomass = sum(biomass, na.rm = T),
            bvbmsy_mean = mean(bv_bmsy, na.rm = T),
            bvbmsy_med = median(bv_bmsy, na.rm = T),
            msy = sum(msy, na.rm = T),
            fvfmsy_mean = mean(fv_fmsy, na.rm = T),
            fvfmsy_med = median(fv_fmsy, na.rm = T),
            g = mean(g, na.rm = T),
            K = sum(k))

# Step 2: Create biological input ----------------------------------------------

# Wrangling of bio
bio_input <- list(
  
  ## Biological
  B_0 = bio_data_out$biomass[bio_data_out$year == 2021],                        # B_0: biomass in base year (mt)
  r = bio_data_out$g[bio_data_out$year == 2021],                                # r: growth rate
  K = bio_data_out$K[bio_data_out$year == 2021]                                 # K: carrying capacity (mt)
)

# Step 3: Wrangle fleet information --------------------------------------------
# Load information by year - already aggregated across all flag states
model_data_raw <- read_rds(file.path(eu_project_dir, "data", "02-processed", "utility", paste0("all_utility_by_year", version, ".rds")))

# For this run use 2021 data only
md <- model_data_raw %>%
  dplyr::filter(year == 2021)

# Step 4: Estimate catchability ------------------------------------------------
catchability <- sum(md$catch_mt)/(sum(md$tot_fishing_kwh)*bio_input$B_0)

# Step 5: Create fleet input ---------------------------------------------------

# October 2023 - We're down to one version of the input since we're going to add the timeseries of the social cost of carbon in the next step. 

fleet_input <- list(
  
  n_vessels = md$n_vessels,
  
  ## Profits
  p_exvessel_usd_mt = md$rev_usd/md$catch_mt,                                   # Average ex-vessel landings price ($/mt)
  q = catchability,                                                             # Catchability (kWh^-1)
  E_active_kwh = md$tot_active_kwh,                                             # Total effort (active kWh)
  phi = 1,                                                                      # Fraction of biomass accessible to the fleet (0-1)
  bad_subs_usd_kwh = md$bad_subs_usd/md$tot_active_kwh,                         # Operating subsidies per active kWh ($/kWh)
  tot_subs_usd_kwh = md$tot_subs_usd/md$tot_active_kwh,                         # Total subsidies per active kWh ($/kWh)
  frac_fishing = md$tot_fishing_kwh/md$tot_active_kwh,                          # Fraction of total active kWh spent fishing
  
  ## Costs/Direct Employment
  frac_total_costs = (md$labor_cost_usd + md$fuel_cost_usd)/md$total_cost_usd,  # Fraction of total costs made up by fuel and labor
  KW = md$tot_engine_power_kw,                                                  # Total fleetwide main engine power (kW)
  KW_aux = md$tot_aux_engine_power_kw,                                          # Total fleetwide auxiliary engine power (kW)
  avg_KW = md$avg_engine_power_kw,                                              # Average main engine power per vessel (kW)
  avg_KW_aux = md$avg_aux_engine_power_kw,                                      # Average auxiliary engine power (kW)
  SFC_g_kwh = md$avg_main_sfc_low,                                              # Average main specific fuel consumption (g/kWh) - LOW
  p_fuel_usd_mt = md$fuel_cost_usd/md$fuel_consumption_mt,                      # Average price of fuel ($/mt) - LOW 
  crew_wage_usd_h = md$labor_cost_usd/md$tot_active_hours,                      # Average crew wage ($/per active hour)
  
  # ## Indirect Employment - NOT INCLUDING RIGHT NOW
  # frac_processing = 0,                                                          # Fraction of harvest processed domestically
  # kappa = 0,                                                                    # Factor scaling harvest to persons employed in processing sector
  # processing_wage = 0,                                                          # Average annual processing wage ($/person * year)
  
  ## Food Provisioning
  frac_consumption = md$catch_hc_mt / md$catch_mt,                              # Fraction of harvest for human consumption
  protein_content_g_mt = 0.18 * 1e6, # convert g protein/g fish to g/mt         # Average protein content of fish harvested (g protein/mt harvest)
  p_protein_usd_g = md$protein_value_usd/(md$catch_hc_mt * 0.18 *1e6),          # Average market price of protein consumed domestically ($/g)
  
  ## Carbon
  #cost_carbon_usd_mt = 190,                                                     # Social cost of emitted carbon ($/mt) - HIGH
  carbon_stored_mt = md$tot_carbon,                                             # Carbon stored in first meter of sediment in fishing area (mt)
  depletion_factor = md$avg_depletion_factor,                                   # Average historical depletion factor for fishing area
  prop_labile = md$avg_p_labile,                                                # Average fraction of carbon that is labile in fishing area
  deg_rate_constant = md$avg_k_decay,                                           # Average degradation rate constant for fishing area
  penetration_depth_m = md$avg_p_depth_m,                                       # Average penetration depth of fishing gear (m)
  dist_m_h = (md$tot_distance_fished_nm / md$tot_fishing_hours) * 1852,         # Average distance fished in one hour (m/h) - 1852 m in 1 nautical mile
  dist_m_kwh = (md$tot_distance_fished_nm / md$tot_fishing_kwh) * 1852, 
  W_m = md$avg_gear_width_m,                                                    # Average width of fishing gear (m)
  A_km2 = md$area_km2,
  A_km3 = md$area_km3,                                                          # Total volume of fishing area (km3) - fishing area (km2) * 1 m
  
  ## Discards
  frac_discarded = md$discards_mt / md$catch_mt,                                # Weight of discards relative to total catch
  p_discards_usd_mt = md$discards_value_usd / md$discards_mt                    # Average value of discards (usd/mt)                  
)

#Save outputs so we can read them in the next file
save(bio_input, fleet_input,
     file = file.path(eu_project_dir, "data", "02-processed", "model-inputs", paste0("aggregate_model_input_best_eu", version, ".Rdata"))) 


# # OLD ----
# 
# # We're going to do two input versions
# # Version 1: low estimates of positive attributes and high estimates of negative attributes
# fleet_input_low <- list(
#   
#   n_vessels = md$n_vessels,
#   
#   ## Profits
#   p_exvessel_usd_mt = md$rev_usd/md$catch_mt,                                   # Average ex-vessel landings price ($/mt)
#   q = catchability,                                                             # Catchability (kWh^-1)
#   E_active_kwh = md$tot_active_kwh,                                             # Total effort (active kWh)
#   phi = 1,                                                                      # Fraction of biomass accessible to the fleet (0-1)
#   bad_subs_usd_kwh = md$bad_subs_usd/md$tot_active_kwh,                         # Operating subsidies per active kWh ($/kWh)
#   tot_subs_usd_kwh = md$tot_subs_usd/md$tot_active_kwh,                         # Total subsidies per active kWh ($/kWh)
#   frac_fishing = md$tot_fishing_kwh/md$tot_active_kwh,                          # Fraction of total active kWh spent fishing
# 
#   ## Costs/Direct Employment
#   frac_total_costs = (md$total_labor_cost + md$total_fuel_cost_high)/md$total_cost_high, # Fraction of total costs made up by fuel and labor
#   KW = md$tot_engine_power_kw,                                                  # Total fleetwide main engine power (kW)
#   KW_aux = md$tot_aux_engine_power_kw,                                          # Total fleetwide auxiliary engine power (kW)
#   avg_KW = md$avg_engine_power_kw,                                              # Average main engine power per vessel (kW)
#   avg_KW_aux = md$avg_aux_engine_power_kw,                                      # Average auxiliary engine power (kW)
#   SFC_g_kwh = md$avg_main_sfc,                                                  # Average main specific fuel consumption (g/kWh) - HIGH
#   p_fuel_usd_mt = md$total_fuel_cost_high/md$total_fuel_consumption_high,       # Average price of fuel ($/mt) - HIGH data
#   crew_wage_usd_h = (md$total_labor_cost)/(md$tot_active_hours),                # Average crew wage ($/per active hour)
#   
#   # ## Indirect Employment - NOT INCLUDING RIGHT NOW
#   # frac_processing = 0,                                                          # Fraction of harvest processed domestically
#   # kappa = 0,                                                                    # Factor scaling harvest to persons employed in processing sector
#   # processing_wage = 0,                                                          # Average annual processing wage ($/person * year)
#   
#   ## Food Provisioning
#   frac_consumption = md$catch_hc_mt / md$catch_mt,                              # Fraction of harvest for human consumption
#   protein_content_g_mt = 0.18 * 1e6, # convert g/g to g/mt                      # Average protein content of fish harvested (g protein/mt harvest)
#   p_protein_usd_g = 4 / 453.6, # convert $/lb to $/g                            # Average market price of protein consumed domestically ($/g) - LOW
#   
#   ## Carbon
#   cost_carbon_usd_mt = 190,                                                     # Social cost of emitted carbon ($/mt) - HIGH
#   carbon_stored_mt = md$tot_carbon,                                             # Carbon stored in first meter of sediment in fishing area (mt)
#   depletion_factor = md$avg_depletion_factor,                                   # Average historical depletion factor for fishing area
#   prop_labile = md$avg_p_labile,                                                # Average fraction of carbon that is labile in fishing area
#   deg_rate_constant = md$avg_k_decay,                                           # Average degradation rate constant for fishing area
#   penetration_depth_m = md$avg_p_depth_m,                                       # Average penetration depth of fishing gear (m)
#   dist_m_h = (md$tot_distance_fished_nm / md$tot_fishing_hours) * 1852,         # Average distance fished in one hour (m/h) - 1852 m in 1 nautical mile
#   dist_m_kwh = (md$tot_distance_fished_nm / md$tot_fishing_kwh) * 1852, 
#   W_m = md$avg_gear_width_m,                                                    # Average width of fishing gear (m)
#   A_km2 = md$area_km2,
#   A_km3 = md$area_km3,                                                          # Total volume of fishing area (km3) - fishing area (km2) * 1 m
#   
#   ## Discards
#   frac_discarded = md$discards_mt / md$catch_mt,                                # Weight of discards relative to total catch
#   p_discards_usd_mt = md$discards_value_usd / md$discards_mt                    # Average value of discards (usd/mt)                  
# )
# 
# #Save outputs so we can read them in the next file
# save(bio_input, fleet_input_low,
#      file = file.path(eu_project_dir, "data", "02-processed", "model-inputs", "aggregate_model_input_low_eu.Rdata"))
# 
# # ----
# 
# # Version 2: high estimates of positive attributes and low estimates of negative attributes
# fleet_input_high <- list(
#   
#   n_vessels = md$n_vessels,
#   
#   ## Profits
#   p_exvessel_usd_mt = md$rev_usd/md$catch_mt,                                   # Average ex-vessel landings price ($/mt)
#   q = catchability,                                                             # Catchability (kWh^-1)
#   E_active_kwh = md$tot_active_kwh,                                             # Total effort (active kWh)
#   phi = 1,                                                                      # Fraction of biomass accessible to the fleet (0-1)
#   bad_subs_usd_kwh = md$bad_subs_usd/md$tot_active_kwh,                         # Operating subsidies per active kWh ($/kWh)
#   tot_subs_usd_kwh = md$tot_subs_usd/md$tot_active_kwh,                         # Total subsidies per active kWh ($/kWh)
#   frac_fishing = md$tot_fishing_kwh/md$tot_active_kwh,                          # Fraction of total active kWh spent fishing
#   
#   ## Costs/Direct Employment
#   frac_total_costs = (md$total_labor_cost + md$total_fuel_cost_high)/md$total_cost_high, # Fraction of total costs made up by fuel and labor
#   KW = md$tot_engine_power_kw,                                                  # Total main engine power (kW)
#   KW_aux = md$tot_aux_engine_power_kw,
#   avg_KW = md$avg_engine_power_kw,                                              # Average main engine power per vessel (kW)
#   avg_KW_aux = md$avg_aux_engine_power_kw,                                      # Average auxiliary engine power (kW)
#   SFC_g_kwh = md$avg_main_sfc_low,                                              # Average specific fuel consumption (g/kWh) - LOW
#   p_fuel_usd_mt = md$total_fuel_cost_low/md$total_fuel_consumption_low,         # Average price of fuel ($/mt) - LOW data
#   crew_wage_usd_h = (md$total_labor_cost)/(md$tot_active_hours),                # Average crew wage ($/per active hour)
#   
#   # ## Indirect Employment - NOT INCLUDING RIGHT NOW
#   # frac_processing = 0,                                                          # Fraction of harvest processed domestically
#   # kappa = 0,                                                                    # Factor scaling harvest to persons employed in processing sector
#   # processing_wage = 0,                                                          # Average annual processing wage ($/person * year)
#   
#   ## Food Provisioning
#   frac_consumption = md$catch_hc_mt / md$catch_mt,                              # Fraction of harvest for human consumption
#   protein_content_g_mt = 0.18 * 1e6, # convert g/g to g/mt                      # Average protein content of fish harvested (g protein/mt harvest)
#   p_protein_usd_g = 7 / 453.6, # convert $/lb to $/g                            # Average market price of protein consumed domestically ($/g) - HIGH
#   
#   ## Carbon
#   cost_carbon_usd_mt = 51,                                                      # Social cost of emitted carbon ($/mt) - LOW
#   carbon_stored_mt = md$tot_carbon,                                             # Carbon stored in first meter of sediment in fishing area (mt)
#   depletion_factor = md$avg_depletion_factor,                                   # Average historical depletion factor for fishing area
#   prop_labile = md$avg_p_labile,                                                # Average fraction of carbon that is labile in fishing area
#   deg_rate_constant = md$avg_k_decay,                                           # Average degradation rate constant for fishing area
#   penetration_depth_m = md$avg_p_depth_m,                                       # Average penetration depth of fishing gear (m)
#   dist_m_h = (md$tot_distance_fished_nm / md$tot_fishing_hours) * 1852,         # Average distance fished in one hour (m/h) - 1852 m in 1 nautical mile
#   dist_m_kwh = (md$tot_distance_fished_nm / md$tot_fishing_kwh) * 1852,
#   W_m = md$avg_gear_width_m,                                                    # Average width of fishing gear (m)
#   A_km2 = md$area_km2,
#   A_km3 = md$area_km3,                                                          # Total volume of fishing area (km3) - fishing area (km2) * 1 m
#   
#   ## Discards
#   frac_discarded = md$discards_mt / md$catch_mt,                                # Weight of discards relative to total catch
#   p_discards_usd_mt = md$discards_value_usd / md$discards_mt                    # Average value of discards (usd/mt)
# )
# 
# #Save outputs so we can read them in the next file
# save(bio_input, fleet_input_high,
#      file = file.path(eu_project_dir, "data", "02-processed", "model-inputs", "aggregate_model_input_high_eu.Rdata"))
# 
