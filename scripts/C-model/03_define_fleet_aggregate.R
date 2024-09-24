### ----------------------------------------------------------------------------
### Define Fleet and Prep Model Inputs
### Aggregate Fleet + Aggregate Stock
### ----------------------------------------------------------------------------

### ----------------------------------------------------------------------------
# Setup ------------------------------------------------------------------------
### ----------------------------------------------------------------------------

# Source helper script
source(here::here("common.R"))

### ----------------------------------------------------------------------------
# Step 1: Load fleet data ------------------------------------------------------
### ----------------------------------------------------------------------------

# Load information by year - already aggregated across all flag states
model_data_raw <- read_rds(file.path(eu_project_dir, "data", "02-processed", "utility", "utility_by_year_for_model.rds"))

# For the main run, we're going to use the 2021 values
md <- model_data_raw %>%
  dplyr::filter(year == 2021)

### ----------------------------------------------------------------------------
# Step 2: Load stock data ------------------------------------------------------
### ----------------------------------------------------------------------------

bio_data <- read_rds(file.path(eu_project_dir, "data", "02-processed", "stock", "bio_data_all_scenarios.rds"))

# Wrangling of bio
bio_input <- list(

  ## B_0: biomass in base year (mt)
  B0 = bio_data$biomass[bio_data$scenario == "REF"],
  B0_ALT = bio_data$biomass[bio_data$scenario == "ALT"],
  ## r: growth rate
  r = bio_data$r[bio_data$scenario == "REF"],
  r_ALT = bio_data$r[bio_data$scenario == "ALT"],
  # K: carrying capacity (mt)
  K = bio_data$K[bio_data$scenario == "REF"],
  K_ALT = bio_data$K[bio_data$scenario == "ALT"]
)

### ----------------------------------------------------------------------------
# Step 3: Estimate catchability ------------------------------------------------
### ----------------------------------------------------------------------------

# units of 1/kWh
catchability <- sum(md$catch_mt)/(sum(md$tot_fishing_kwh)*bio_input$B0)
catchability_ALT <- sum(md$catch_mt)/(sum(md$tot_fishing_kwh)*bio_input$B0_ALT)

### ----------------------------------------------------------------------------
# Step 4: Fleet input ----------------------------------------------------------
### ----------------------------------------------------------------------------
# We only need to create one input because we're going to add the timeseries of the social cost of carbon in the next step. 

fleet_input <- list(
  
  n_vessels = md$n_vessels,
  
  ## Profits
  p_exvessel_usd_mt = md$rev_usd/md$catch_mt,                                   # Average ex-vessel landings price ($/mt)
  q = catchability,                                                             # Catchability (kWh^-1)
  q_ALT = catchability_ALT,
  E_active_kwh = md$tot_active_kwh,                                             # Total effort (active kWh)
  phi = 1,                                                                      # Fraction of biomass accessible to the fleet (0-1)
  bad_subs_usd_kwh = md$bad_subs_usd/md$tot_active_kwh,                         # Operating subsidies per active kWh ($/kWh)
  tot_subs_usd_kwh = md$total_subs_usd/md$tot_active_kwh,                         # Total subsidies per active kWh ($/kWh)
  frac_fishing = md$tot_fishing_kwh/md$tot_active_kwh,                          # Fraction of total active kWh spent fishing
  
  ## Costs/Direct Employment
  frac_total_costs = (md$labor_cost_usd + md$fuel_cost_usd) / 
    (md$labor_cost_usd + md$fuel_cost_usd + md$other_cost_usd),                 # Fraction of total costs made up by fuel and labor
  KW = md$tot_engine_power_kw,                                                  # Total fleetwide main engine power (kW)
  KW_aux = md$tot_aux_engine_power_kw,                                          # Total fleetwide auxiliary engine power (kW)
  avg_KW = md$avg_engine_power_kw,                                              # Average main engine power per vessel (kW)
  avg_KW_aux = md$avg_aux_engine_power_kw,                                      # Average auxiliary engine power (kW)
  SFC_g_kwh = md$avg_main_sfc,                                                  # Average main specific fuel consumption (g/kWh)
  p_fuel_usd_mt = md$fuel_cost_usd/md$fuel_consumption_mt,                      # Average price of fuel ($/mt) - LOW 
  crew_wage_usd_h = md$labor_cost_usd/md$tot_active_hours,                      # Average crew wage ($/per active hour)
  
  ## Food Provisioning
  frac_consumption = md$catch_hc_mt / md$catch_mt,                              # Fraction of harvest for human consumption
  protein_content_g_mt = 0.18 * 1e6, # convert g protein/g fish to g/mt         # Average protein content of fish harvested (g protein/mt harvest)
  p_protein_usd_g = md$protein_value_usd/(md$catch_hc_mt * 0.18 *1e6),          # Average market price of protein consumed domestically ($/g)
  
  ## Carbon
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

### ----------------------------------------------------------------------------
# Step 5: SCC ------------------------------------------------------------------
### ----------------------------------------------------------------------------

scc_dat <- read_rds(file.path(eu_project_dir, "data", "02-processed", "model-inputs", "scc_data_all_scenarios.rds"))
scc_low <- scc_dat[[1]]
scc_high <- scc_dat[[2]]

### ----------------------------------------------------------------------------
# Step 6: Output ---------------------------------------------------------------
### ----------------------------------------------------------------------------
#Save outputs so we can read them in the next file
save(bio_input, fleet_input, scc_low, scc_high, 
     file = file.path(eu_project_dir, "data", "02-processed", "model-inputs", "aggregate_model_input_best_AUG2024.Rdata"))

