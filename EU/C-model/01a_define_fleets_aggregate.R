### ----------------------------------------------------------------------------
### Define Fleets and Prep Model Inputs
### Version 1: Aggregate Fleet + Aggregate Stock
### ----------------------------------------------------------------------------

## Profits
# p_ex_t: Ex-vessel price (single value or timeseries per fleet) [$]
# q: Catchability (single value per fleet) [kWh^-1]
# E_t: Total effort for the fleet (timeseries per fleet)
# B_t: Total biomass (timeseries)
# phi: Fraction of biomass accessible to the fleet (single value per fleet)
# subs_t: Total subsidies provided to the fleet (timseries per fleet)

## Costs/Direct Employment
# frac_total_costs_f: Fraction that fuel and labor make up of total costs (single value per fleet)
# KW_f: Total engine power for the fleet (timeseries by vessel or by fleet)
# SFC_f: Average specific fuel consumption for all vessels in the fleet (single value per fleet)
# LF_fishing_f: Average loading factor when fishing for all vessels in the fleet (single value per fleet)
# LF_cruising_f: Average loading factor when cruising for all vessels in the fleet (single value per fleet)
# p_fuel_t: Price of fuel (single value or timeseries)
# crew_size_f: Average crew size for all vessels in the fleet (single value per fleet)
# crew_wage_f: Average crew wage (per day) across all vessels in the fleet (single value per fleet)

## Indirect Employment
# frac_processing_f: Fraction of total harvest from the fleet that is processed domestically (single value per fleet)
# crew_wage_f: Average crew wage (per day) across all vessels in the fleet (single value per fleet)
# kappa: Factor scaling harvest to nubmer of people involved in processing
# processing_wage: Averae annual wage for a person employed in the processing sector

## Food Provisioning
# frac_consumption_f: Fraction of total harvest from the fleet that is consumed domestically (single value per fleet)
# protein_content_f: Average protein content of fish harvested by the fleet that is consumed (single value per fleet)
# p_protein_t: Average price of protein consumped domestically (single value or timeseries)

## Carbon
# emissions_factor: Emissions factor
# co_conversion: CO2 conversion factor
# cost_carbon_t: 

# Source helper script
source(here::here("common.R"))

# Source model functions
source(file.path(here::here("EU", "C-model", "00_model_functions.R")))

# Source model wrapper function
source(file.path(here::here("EU", "C-model", "00_model_wrapper.R")))


bio_input <- list(B_0 = 40000000,
                  r = 0.15,
                  K = 100000000)

fleet_input <- list(q_f = 1.5e-11,
                    E_f_0 = 6743000000/0.4, # Total fishing kWh for high seas fleet in 2016 from Sala et al. (2018), adjusted by hypothetical fraction of fishing of total active KWh
                    frac_fishing_f = 0.4, # Fraction of total kWh spent fishing in a year
                    phi_f = 1, # All biomass is accessible
                    subs_f = 0, # No subsidies for this version
                    p_exvessel_0 = 500000,
                    frac_total_costs_f = 0.45, # Median from Sala et al. (2018) across all size classes
                    KW_f = 900, # From Sala et al. (2018) for high seas fleet in 2016 - this doesn't seem right
                    SFC_f = 220, # Value from Sala et al. (2018) for vessels between 12-24 m
                    LF_fishing_f = 0.7, 
                    LF_cruising_f = 0.1,
                    p_fuel_t = 0.4,
                    crew_size_f = 3,
                    crew_wage_f = 500,
                    frac_processing_f = 0.6,
                    kappa = 0.01,
                    processing_wage = 80000,
                    frac_consumption_f = 0.9,
                    protein_content_f = 20000,
                    p_protein_t = 20,
                    emissions_factor = 3.17,
                    co2_conversion = 0.2725,
                    cost_carbon_t = 1,
                    carbon_stored = 9.1e3,
                    prop_resettle = 0.87, # From Sala et al. (2021)
                    prop_labile = 0.286, # Value for coarse sediments from Sala et al. (2021)
                    deg_rate_constant = 6.65, # Average of values for the Atlantic [1] and Mediterranean [12.3] from Sala et al. (2021)
                    penetration_depth_f = 0.001,
                    dist_f = 6, # Average distance trawled in an hour of fishing (km)
                    W_f = 10.6608*(900^(0.2921)), # Formula for otter trawls from Eigaard et al.. 
                    A = 6798454 # Area of EU EEZ in km2
                    )

# Save outputs so we can read them in the next file
# save(list(bio_input = bio_input,
#           fleet_input = fleet_input),
#      file = file.path(here::here("EU", "C-model", "model-inputs", "aggregate_model_input.Rdata")))

# Test run
results <- RunModel(effort_multiplier = 1, fleet_input = fleet_input, bio_input = bio_input, n_years = 100, return = "all")

# Loop over effort multiplier
effort_mult <- seq(0, 2, by = 0.01)
results_by_effort <- map_df(effort_mult, RunModel, fleet_input = fleet_input, bio_input = bio_input, n_years = 50)

## Plots
# Total Utility
utility_plot <- results_by_effort %>%
  ggplot()+
  aes(x = effort_mult, y = utility/1e9)+
  geom_line(color = "black")+
  theme_basic_html()+
  labs(x = "Effort", y = "Utility (billion USD)")

# Harvest
harvest_plot <- results_by_effort %>%
  ggplot()+
  aes(x = effort_mult, y = harvest/harvest[effort_multiplier == 1])+
  geom_line(color = "red")+
  theme_basic_html()+
  labs(x = "Effort", y = "Harvest (frac of reference case)")

# Revenue
revenue_plot <- results_by_effort %>%
  ggplot()+
  aes(x = effort_mult, y = revenue/1e9)+
  geom_line(color = "red")+
  theme_basic_html()+
  labs(x = "Effort", y = "Revenue (billion USD)")

# Costs
cost_plot <- results_by_effort %>%
  ggplot()+
  aes(x = effort_mult, y = costs/1e9)+
  geom_line(color = "blue")+
  theme_basic_html()+
  labs(x = "Effort", y = "Total Costs (billion USD)")

# Profits
profits_plot <- results_by_effort %>%
  ggplot()+
  aes(x = effort_mult, y = profit/1e9)+
  geom_line(color = "purple")+
  theme_basic_html()+
  labs(x = "Effort", y = "Profit (billion USD)")

# Direct employment plot
direct_value_plot <- results_by_effort %>%
  ggplot()+
  aes(x = effort_mult, y = direct_value/1e9)+
  geom_line(color = "green")+
  theme_basic_html()+
  labs(x = "Effort", y = "Direct Employment Value (billion USD)")

# Indirect employment plot
indirect_value_plot <- results_by_effort %>%
  ggplot()+
  aes(x = effort_mult, y = indirect_value/1e9)+
  geom_line(color = "darkgreen")+
  theme_basic_html()+
  labs(x = "Effort", y = "Indirect Employment Value (billion USD)")

# Food provisioning
food_value_plot <- results_by_effort %>%
  ggplot()+
  aes(x = effort_mult, y = protein_value/1e9)+
  geom_line(color = "aquamarine")+
  theme_basic_html()+
  labs(x = "Effort", y = "Value of Protein (billion USD)")

# Carbon value
carbon_value_plot <- results_by_effort %>%
  ggplot()+
  aes(x = effort_mult, y = carbon_value/1e9)+
  geom_line(color = "orange")+
  theme_basic_html()+
  labs(x = "Effort", y = "Cost of Carbon (billion USD)")

# Biomass
biomass_plot <- results_by_effort %>%
  ggplot()+
  aes(x = effort_mult, y = BvsK)+
  geom_line(color = "black")+
  theme_basic_html()+
  labs(x = "Effort", y = "Biomass (B/K)")

# combined plot
row1 <- cowplot::plot_grid(harvest_plot, revenue_plot, cost_plot, profits_plot, nrow = 1)
row2 <- cowplot::plot_grid(direct_value_plot, indirect_value_plot, food_value_plot, carbon_value_plot, nrow = 1)
top <- cowplot::plot_grid(utility_plot, biomass_plot, nrow = 1)

final_plot <- cowplot::plot_grid(top, row1, row2, rel_heights = c(2,1,1), nrow = 3)

final_plot

ggsave(file.path(eu_project_dir, "figures", "02-main", "aggregate-fleet-and-stock", "projection_figures.png"),
       final_plot,
       width = 10,
       height = 10,
       units = "in")






