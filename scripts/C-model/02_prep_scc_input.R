### ----------------------------------------------------------------------------
### Prep Social Cost of Carbon Inputs - Europe
### ----------------------------------------------------------------------------

# Source helper script
source(here::here("common.R"))

# Load Data --------------------------------------------------------------------
# Load social cost of carbon timeseries
social_cost_c_dat <- read_csv(file.path(eu_project_dir, "data", "01-raw", "SCC", "tsd_2021_annual_unrounded.csv")) %>%
  mutate(percent_change = `3.0%_CO2` / lag(`3.0%_CO2`)) %>%
  mutate(percent_change = ifelse(is.na(percent_change), 1, percent_change))

# Extract timeseries for lower SCC
scc_low <- social_cost_c_dat$`3.0%_CO2` * 0.85
names(scc_low) <- social_cost_c_dat$year

# Estimate timeseries for higher SCC
social_cost_c_est <- tibble(year = seq(2020, 2050), value = NA) %>% 
  left_join(social_cost_c_dat %>% dplyr::select(year, percent_change), by = "year")

social_cost_c_est$value[1] <- 190 * 0.85

for(i in 2:nrow(social_cost_c_est)){
  social_cost_c_est$value[i] <- social_cost_c_est$value[i-1]*social_cost_c_est$percent_change[i]
}

scc_high <- social_cost_c_est$value
names(scc_high) <- social_cost_c_est$year

scc_dat_out <- list(scc_low,
                    scc_high)

# Save
write_rds(scc_dat_out, file.path(eu_project_dir, "data", results_version, "02-processed", "scc_data_all_scenarios_eur.rds"))
