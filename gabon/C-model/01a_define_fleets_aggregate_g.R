### ----------------------------------------------------------------------------
### Define Fleets and Prep Model Inputs - Gabon
### Version 1: Aggregate Fleet + Aggregate Stock
### ----------------------------------------------------------------------------

# Setup ------------------------------------------------------------------------

# Source helper script
source(here::here("common.R"))

# Step 1: Wrangle biological information ---------------------------------------
# We don't really have any good information on stock status for Gabon, so let's use the upsides database
bio_data_raw <- read_csv(file.path(emLab_data_dir, "upsides", "ProjectionData.csv")) %>%
  janitor::clean_names() %>%
  dplyr::filter(country == "Gabon")

# We're going to create an aggregate "trawlfish" stock using this information
bio_data_out <- bio_data_raw %>%
  dplyr::filter(scenario %in% c("Historic", "BAU")) %>% # Looks like we don't have a BAU projection, so 2012 is the most recent estimate we have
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
  B_0 = bio_data_out$biomass[bio_data_out$year == 2012],
  r = bio_data_out$g[bio_data_out$year == 2012],
  K = bio_data_out$K[bio_data_out$year == 2012]
)

# Step 3: Wrangle fleet information --------------------------------------------
# Load information by fleet
model_data_raw <- read_rds(file.path(gabon_project_dir, "data", "02-processed", "utility", "all_utility_by_fleet_year.rds"))

# For this run, aggregate, and use 2017 data only
md <- model_data_raw %>%
  dplyr::filter(year == 2017)

# Step 4: Estimate catchability ------------------------------------------------
catchability_low <- sum(md$catch_mt_low)/(sum(md$tot_fishing_kwh)*bio_input$B_0)
catchability_high <- sum(md$catch_mt_high)/(sum(md$tot_fishing_kwh)*bio_input$B_0)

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
  p_exvessel_0 = sum(md$revenue_usd_low)/sum(md$catch_mt_low),
  q_f = catchability_low,
  E_f_0 = sum(md$tot_active_kwh),
  phi_f = 1, # All biomass is accessible
  subs_f = 0, # No subsidies for this version
  frac_fishing_f = mean(md$fishing_frac_of_active_kwh),
                    
  ## Costs/Direct Employment
  # frac_total_costs_f: Fraction that fuel and labor make up of total costs (single value per fleet)
  # KW_f: Total engine power for the fleet (timeseries by vessel or by fleet) [kwH]
  # SFC_f: Average specific fuel consumption for all vessels in the fleet (single value per fleet) [g/kWh]
  # LF_fishing_f: Average loading factor when fishing for all vessels in the fleet (single value per fleet)
  # LF_cruising_f: Average loading factor when cruising for all vessels in the fleet (single value per fleet)
  # p_fuel_t: Price of fuel (single value or timeseries) [$/g] - check units
  # crew_size_f: Average crew size for all vessels in the fleet (single value per fleet) [# persons]
  # crew_wage_f: Average crew wage (per day) across all vessels in the fleet (single value per fleet) [$]
  frac_total_costs_f = mean(md$fuel_labor_frac_of_costs),
  KW_f = sum(md$tot_engine_kw),
  SFC_f = mean(md$avg_main_sfc), # High end estimate for this version
  LF_fishing_f = 0.7,
  LF_cruising_f = 0.1,
  p_fuel_t = 900/1000000, # convert to $/gram
  crew_size_f = mean(md$avg_crew_size),
  crew_wage_f = 9.67,
  
  ## Indirect Employment - not included for Gabon
  # frac_processing_f: Fraction of total harvest from the fleet that is processed domestically (single value per fleet)
  # kappa: Factor scaling harvest to number of people involved in processing
  # processing_wage: Average annual wage for a person employed in the processing sector
  frac_processing_f = 0,
  kappa = 0,
  processing_wage = 0,
  
  ## Food Provisioning
  # frac_consumption_f: Fraction of total harvest from the fleet that is consumed domestically (single value per fleet)
  # protein_content_f: Average protein content of fish harvested by the fleet that is consumed (single value per fleet) [g protein/mt catch]
  # p_protein_t: Average price of protein consumed domestically (single value or timeseries) [$/g]
  frac_consumption_f = sum(md$catch_mt_low_eat)/sum(md$catch_mt_low),
  protein_content_f = 205000,
  p_protein_t = 4.37/453.6,
  
  ## Carbon
  # emissions_factor: Emissions factor [constant]
  # co_conversion: CO2 conversion factor [constant]
  # cost_carbon_t: Social cost of carbon [$/mt]
  # carbon_stored: Total amount of carbon stored in the first meter of sediment in trawled pixels [mt?]
  # prop_resettle: Proportion that resettles
  # prop_labile: Proportion that is labile
  # deg_rate_constant: 
  # penetration_depth_f: Average penetration depth of gear in the fleet [m]
  # dist: Average distance traveled in one hour of fishing by vessels in the fleet [m/h]
  # W_f: average width of gear for vessels in the fleet [m]
  # A: area trawled in the fishery [km3]
  emissions_factor = 3.17,
  co2_conversion = 0.2725,
  cost_carbon_t = 190, # High end price
  carbon_stored = sum(md$carbon),
  prop_resettle = mean(md$avg_depletion_factor),
  prop_labile = mean(md$avg_p_labile), 
  deg_rate_constant = mean(md$avg_k_decay),
  penetration_depth_f = mean(md$avg_p_depth_m),
  dist_f = (sum(md$tot_distance_fished_nm)/sum(md$tot_fishing_hours))*1852, # Average distance trawled in an hour of fishing (m)
  W_f = mean(md$avg_gear_width),
  A_km3 = sum(md$area_km2)*0.001
                    
)

#Save outputs so we can read them in the next file
save(bio_input, fleet_input_low,
     file = file.path(here::here("gabon", "C-model", "model-inputs", "aggregate_model_input_low_g.Rdata")))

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
  p_exvessel_0 = sum(md$revenue_usd_high)/sum(md$catch_mt_high),
  q_f = catchability_high,
  E_f_0 = sum(md$tot_active_kwh),
  phi_f = 1, # All biomass is accessible
  subs_f = 0, # No subsidies for this version
  frac_fishing_f = mean(md$fishing_frac_of_active_kwh),
  
  ## Costs/Direct Employment
  # frac_total_costs_f: Fraction that fuel and labor make up of total costs (single value per fleet)
  # KW_f: Total engine power for the fleet (timeseries by vessel or by fleet) [kwH]
  # SFC_f: Average specific fuel consumption for all vessels in the fleet (single value per fleet) [g/kWh]
  # LF_fishing_f: Average loading factor when fishing for all vessels in the fleet (single value per fleet)
  # LF_cruising_f: Average loading factor when cruising for all vessels in the fleet (single value per fleet)
  # p_fuel_t: Price of fuel (single value or timeseries) [$/g] - check units
  # crew_size_f: Average crew size for all vessels in the fleet (single value per fleet) [# persons]
  # crew_wage_f: Average crew wage (per day) across all vessels in the fleet (single value per fleet) [$]
  frac_total_costs_f = mean(md$fuel_labor_frac_of_costs),
  KW_f = sum(md$tot_engine_kw),
  SFC_f = mean(md$avg_main_sfc_low), # High end estimate for this version
  LF_fishing_f = 0.7,
  LF_cruising_f = 0.1,
  p_fuel_t = 900/1000000, # convert to $/gram
  crew_size_f = mean(md$avg_crew_size),
  crew_wage_f = 9.67,
  
  ## Indirect Employment - not included for Gabon
  # frac_processing_f: Fraction of total harvest from the fleet that is processed domestically (single value per fleet)
  # kappa: Factor scaling harvest to number of people involved in processing
  # processing_wage: Average annual wage for a person employed in the processing sector
  frac_processing_f = 0,
  kappa = 0,
  processing_wage = 0,
  
  ## Food Provisioning
  # frac_consumption_f: Fraction of total harvest from the fleet that is consumed domestically (single value per fleet)
  # protein_content_f: Average protein content of fish harvested by the fleet that is consumed (single value per fleet) [g protein/mt catch]
  # p_protein_t: Average price of protein consumed domestically (single value or timeseries) [$/g]
  frac_consumption_f = sum(md$catch_mt_high_eat)/sum(md$catch_mt_high),
  protein_content_f = 205000,
  p_protein_t = 4.37/453.6,
  
  ## Carbon
  # emissions_factor: Emissions factor [constant]
  # co_conversion: CO2 conversion factor [constant]
  # cost_carbon_t: Social cost of carbon [$/mt]
  # carbon_stored: Total amount of carbon stored in the first meter of sediment in trawled pixels [mt?]
  # prop_resettle: Proportion that resettles
  # prop_labile: Proportion that is labile
  # deg_rate_constant: 
  # penetration_depth_f: Average penetration depth of gear in the fleet [m - equivalent to the fraction of the first 1m penetrated]
  # dist: Average distance traveled in one hour of fishing by vessels in the fleet [m/h]
  # W_f: average width of gear for vessels in the fleet [m]
  # A: area trawled in the fishery [km3]
  emissions_factor = 3.17,
  co2_conversion = 0.2725,
  cost_carbon_t = 51, # High end price
  carbon_stored = sum(md$carbon),
  prop_resettle = mean(md$avg_depletion_factor),
  prop_labile = mean(md$avg_p_labile), 
  deg_rate_constant = mean(md$avg_k_decay),
  penetration_depth_f = mean(md$avg_p_depth_m),
  dist_f = (sum(md$tot_distance_fished_nm)/sum(md$tot_fishing_hours))*1852, # Average distance trawled in an hour of fishing (m)
  W_f = mean(md$avg_gear_width),
  A_km3 = sum(md$area_km2)*0.001
  
)

#Save outputs so we can read them in the next file
save(bio_input, fleet_input_high,
     file = file.path(here::here("gabon", "C-model", "model-inputs", "aggregate_model_input_high_g.Rdata")))

