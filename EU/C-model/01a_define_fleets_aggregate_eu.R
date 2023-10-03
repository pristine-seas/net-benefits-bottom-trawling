### ----------------------------------------------------------------------------
### Define Fleets and Prep Model Inputs - Europe
### Version 1: Aggregate Fleet + Aggregate Stock
### ----------------------------------------------------------------------------

# Setup ------------------------------------------------------------------------

# Source helper script
source(here::here("common.R"))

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
  # B_t: Total biomass (timeseries)
  # r: growth rate
  # K: carrying capacity
  B_0 = bio_data_out$biomass[bio_data_out$year == 2021]*1.2, # Adjusting to account for improvements since this database was generated
  r = bio_data_out$g[bio_data_out$year == 2021],
  K = bio_data_out$K[bio_data_out$year == 2021]
)

# Step 3: Wrangle fleet information --------------------------------------------
# Load information by fleet
model_data_raw <- read_rds(file.path(eu_project_dir, "data", "02-processed", "utility", "all_utility_by_fleet_year.rds"))

# For this run, aggregate, and use 2017 data only
md <- model_data_raw %>%
  dplyr::filter(year == 2021)

# Step 4: Estimate catchability ------------------------------------------------
catchability <- sum(md$catch_mt)/(sum(md$tot_fishing_kwh)*bio_input$B_0)

# Step 5: Create fleet input ---------------------------------------------------

# We're going to do two input versions
# Version 1: low estimates of positive attributes and high estimates of negative attributes
fleet_input_low <- list(
  
  ## Profits
  # p_ex_t: Ex-vessel price (single value or value per fleet) [$/mt]
  # q_f: Catchability (single value per fleet) [kWh^-1]
  # E_f_t: Total effort for the fleet (single value or timeseries per fleet) [active kWh]
  # phi_f: Fraction of biomass accessible to the fleet (single value per fleet) [0-1]
  # subs_f: Total subsidies provided to the fleet (single value or timeseries per fleet) [$]
  # frac_fishing_f: Fraction of total active kWh that are spent fishing [0-1]
  p_exvessel_usd_mt = sum(md$rev_usd)/sum(md$catch_mt),
  q = catchability,
  E_active_kwh = sum(md$tot_active_kwh),
  phi = 1, # All biomass is accessible
  bad_subs_usd_kwh = sum(md$bad_subs_usd)/sum(md$tot_active_kwh),
  tot_subs_usd_kwh = sum(md$tot_subs_usd)/sum(md$tot_active_kwh),
  frac_fishing = sum(md$tot_fishing_kwh)/sum(md$tot_active_kwh),
                    # mean(md$fishing_frac_of_active_kwh) # yields a very different result - 1 order of mag higher
  
  ## Costs/Direct Employment
  # frac_total_costs_f: Fraction that fuel and labor make up of total costs (single value per fleet)
  # KW_f: Total engine power for the fleet (timeseries by vessel or by fleet) [kwH]
  # SFC_f: Average specific fuel consumption for all vessels in the fleet (single value per fleet) [g/kWh]
  # LF_fishing_f: Average loading factor when fishing for all vessels in the fleet (single value per fleet)
  # LF_cruising_f: Average loading factor when cruising for all vessels in the fleet (single value per fleet)
  # p_fuel_t: Price of fuel (single value or timeseries) [$/g] - check units
  # crew_size_f: Average crew size for all vessels in the fleet (single value per fleet) [# persons]
  # crew_wage_f: Average crew wage (per day) across all vessels in the fleet (single value per fleet) [$/person active day]
  frac_total_costs = (sum(md$total_labor_cost)+sum(md$total_fuel_cost_high))/sum(md$total_cost_high),
  KW = sum(md$tot_engine_power_kw),
  SFC_g_kwh = mean(md$avg_main_sfc), # High end estimate of SFC for this version = higher fuel costs
  LF_fishing = 0.7,
  LF_cruising = 0.01,
  p_fuel_usd_mt = (sum(md$total_fuel_cost_high)/sum(md$total_fuel_consumption_high)),
  crew_size = mean(md$avg_crew),
  crew_wage_usd_person_day = sum(md$total_labor_cost)/(sum(md$tot_active_days)*mean(md$avg_crew)),
  
  ## Indirect Employment - NOT INCLUDING RIGHT NOW
  # frac_processing_f: Fraction of total harvest from the fleet that is processed domestically (single value per fleet)
  # kappa: Factor scaling harvest to number of people involved in processing
  # processing_wage: Average annual wage for a person employed in the processing sector
  frac_processing = 0,
  kappa = 0,
  processing_wage = 0,
  
  ## Food Provisioning
  # frac_consumption_f: Fraction of total harvest from the fleet that is consumed domestically (single value per fleet)
  # protein_content_f: Average protein content of fish harvested by the fleet that is consumed (single value per fleet) [g protein/mt catch]
  # p_protein_t: Average price of protein consumed domestically (single value or timeseries) [$/g]
  frac_consumption = sum(md$catch_hc_mt)/sum(md$catch_mt),
  protein_content_g_mt = 0.18 * 1e6, # convert g protein/g fish to g protein/mt fish
  p_protein_usd_g = 4 / 453.6, # Low price for this version, convert $/lb to $/g
  
  ## Carbon
  # cost_carbon_t: Social cost of carbon [$/mt]
  # carbon_stored_mt: Total amount of carbon stored in the first meter of sediment in trawled pixels [mt?]
  # depletion_factor: Average depletion factor for area trawled
  # prop_labile: Avg proportion that is labile in area fished by the fleet
  # deg_rate_constant: Constant 
  # penetration_depth_m: Average penetration depth of gear in the fleet [m]
  # dist_m_h: Average distance traveled in one hour of fishing by vessels in the fleet [m/h]
  # W_m: average width of gear for vessels in the fleet [m]
  # A_km3: volume trawled by the fishery [km3] - total fishing area (km2) times first meter of sediment
  cost_carbon_usd_mt = 190, # High cost for this version
  carbon_stored_mt = sum(md$tot_carbon),
  depletion_factor = mean(md$avg_depletion_factor),
  prop_labile = mean(md$avg_p_labile),
  deg_rate_constant = mean(md$avg_k_decay),
  penetration_depth_m = mean(md$avg_p_depth_m),
  dist_m_h = (sum(md$tot_distance_fished_nm)/sum(md$tot_fishing_hours))*1852, # 1852 m in 1 nautical mile
  W_m = mean(md$avg_gear_width_m),
  A_km3 = sum(md$area_km3)
                    
)

#Save outputs so we can read them in the next file
save(bio_input, fleet_input_low,
     file = file.path(eu_project_dir, "data", "02-processed", "model-inputs", "aggregate_model_input_low_eu.Rdata"))

# ----

# We're going to do two input versions
# Version 2: high estimates of positive attributes and low estimates of negative attributes
fleet_input_high <- list(
  
  ## Profits
  # p_ex_t: Ex-vessel price (single value or value per fleet) [$/mt]
  # q_f: Catchability (single value per fleet) [kWh^-1]
  # E_f_t: Total effort for the fleet (single value or timeseries per fleet) [active kWh]
  # phi_f: Fraction of biomass accessible to the fleet (single value per fleet) [0-1]
  # subs_f: Total subsidies provided to the fleet (single value or timeseries per fleet) [$]
  # frac_fishing_f: Fraction of total active kWh that are spent fishing [0-1]
  p_exvessel_usd_mt = sum(md$rev_usd)/sum(md$catch_mt),
  q = catchability,
  E_active_kwh = sum(md$tot_active_kwh),
  phi = 1, # All biomass is accessible
  bad_subs_usd_kwh = sum(md$bad_subs_usd)/sum(md$tot_active_kwh),
  tot_subs_usd_kwh = sum(md$tot_subs_usd)/sum(md$tot_active_kwh),
  frac_fishing = sum(md$tot_fishing_kwh)/sum(md$tot_active_kwh),
                  #mean(md$fishing_frac_of_active_kwh),
  ## Costs/Direct Employment
  # frac_total_costs_f: Fraction that fuel and labor make up of total costs (single value per fleet)
  # KW_f: Total engine power for the fleet (timeseries by vessel or by fleet) [kwH]
  # SFC_f: Average specific fuel consumption for all vessels in the fleet (single value per fleet) [g/kWh]
  # LF_fishing_f: Average loading factor when fishing for all vessels in the fleet (single value per fleet)
  # LF_cruising_f: Average loading factor when cruising for all vessels in the fleet (single value per fleet)
  # p_fuel_t: Price of fuel (single value or timeseries) [$/g] - check units
  # crew_size_f: Average crew size for all vessels in the fleet (single value per fleet) [# persons]
  # crew_wage_f: Average crew wage across all vessels in the fleet (single value per fleet) [$/person active days]
  frac_total_costs = (sum(md$total_labor_cost) + sum(md$total_fuel_cost_low))/sum(md$total_cost_low),
  KW = sum(md$tot_engine_power_kw),
  SFC_g_kwh = mean(md$avg_main_sfc_low), # Low end estimate for this version = lower fuel costs
  LF_fishing = 0.7,
  LF_cruising = 0.01,
  p_fuel_usd_mt = (sum(md$total_fuel_cost_low)/sum(md$total_fuel_consumption_low)),
  crew_size = mean(md$avg_crew),
  crew_wage_usd_person_day = sum(md$total_labor_cost)/(sum(md$tot_active_days)*mean(md$avg_crew)),
  
  ## Indirect Employment - NOT INCLUDING HERE
  # frac_processing_f: Fraction of total harvest from the fleet that is processed domestically (single value per fleet)
  # kappa: Factor scaling harvest to number of people involved in processing
  # processing_wage: Average annual wage for a person employed in the processing sector
  frac_processing = 0,
  kappa = 0,
  processing_wage = 0,
  
  ## Food Provisioning
  # frac_consumption_f: Fraction of total harvest from the fleet that is consumed domestically (single value per fleet)
  # protein_content_f: Average protein content of fish harvested by the fleet that is consumed (single value per fleet) [g protein/mt catch]
  # p_protein_t: Average price of protein consumed domestically (single value or timeseries) [$/g]
  frac_consumption = sum(md$catch_hc_mt)/sum(md$catch_mt),
  protein_content_g_mt = 0.18*1e6, # convert g protein/g fish to g protein/mt fish
  p_protein_usd_g = 7/453.6, # High version for this one, conver $/lb to $/g
  
  ## Carbon
  # cost_carbon_usd_mt: Social cost of carbon [$/mt]
  # carbon_stored_mt: Total amount of carbon stored in the first meter of sediment in trawled pixels [mt?]
  # depletion_factor: Average depletion factor for area trawled
  # prop_resettle: Proportion that resettles
  # prop_labile: Proportion that is labile
  # deg_rate_constant: 
  # penetration_depth_f: Average penetration depth of gear in the fleet [m - equivalent to the fraction of the first 1m penetrated]
  # dist: Average distance traveled in one hour of fishing by vessels in the fleet [m/h]
  # W_f: average width of gear for vessels in the fleet [m]
  # A: area trawled in the fishery [km3]
  cost_carbon_usd_mt = 51, # Low cost for this version
  carbon_stored_mt = sum(md$tot_carbon),
  depletion_factor = mean(md$avg_depletion_factor),
  prop_resettle = mean(md$avg_depletion_factor),
  prop_labile = mean(md$avg_p_labile), 
  deg_rate_constant = mean(md$avg_k_decay),
  penetration_depth_m = mean(md$avg_p_depth_m),
  dist_m_h = (sum(md$tot_distance_fished_nm)/sum(md$tot_fishing_hours))*1852, # Average distance trawled in an hour of fishing (m)
  W_m = mean(md$avg_gear_width_m),
  A_m2 = sum(md$area_km2)*1e6 # convert km2 to m2
  
)

#Save outputs so we can read them in the next file
save(bio_input, fleet_input_high,
     file = file.path(eu_project_dir, "data", "02-processed", "model-inputs", "aggregate_model_input_high_eu.Rdata"))

