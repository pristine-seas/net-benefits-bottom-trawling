### ----------------------------------------------------------------------------
### Test Model
### Aggregate Fleet + Aggregate Stock
### ----------------------------------------------------------------------------

### ----------------------------------------------------------------------------
# Setup ------------------------------------------------------------------------
### ----------------------------------------------------------------------------

# Source helper script
source(here::here("common.R"))

# Source model functions
sapply(list.files(here::here("model-functions"), pattern = "*.R", full.names = T), source)

# Directory to save figures
fig_dir <- file.path(eu_project_dir, "figures", results_version, "05-projections")

### ----------------------------------------------------------------------------
# Step 1: Load inputs ----------------------------------------------------------
### ----------------------------------------------------------------------------

# Load model inputs
load(file.path(eu_project_dir, "data", "02-processed", results_version, "aggregate_model_input_best.Rdata"))

### ----------------------------------------------------------------------------
# Step 2: Model test runs (2021) -----------------------------------------------
### ----------------------------------------------------------------------------

# Before running our model for results, we first want to compare our projection outputs to our present-day calculations to get a sense of how much the model might over- or under-estimating values

# Load data used to create model inputs for comparison
model_data_raw <- read_rds(file.path(eu_project_dir, "data", results_version, "02-processed", "utility_by_year_for_model.rds"))

# For this run we used 2021 data only
md <- model_data_raw %>%
  dplyr::filter(year == 2021) %>%
  dplyr::select(year, 
                revenue = rev, 
                bad_subs,
                fuel_costs = fuel_cost, 
                labor_costs = labor_cost, 
                other_costs = other_cost, 
                direct_value = labor_cost, 
                discard_value = discards_value, 
                tot_subs = total_subs, 
                protein_value = protein_value, 
                fuel_c_value_low = c_value_fuel_low, 
                fuel_c_value_high = c_value_fuel_high, 
                sed_c_value_low = c_value_sediment_low, 
                sed_c_value_high = c_value_sediment_high) %>%
  mutate(total_costs = fuel_costs + labor_costs + other_costs,
         profits = (revenue + bad_subs) - (fuel_costs + labor_costs + other_costs)) %>%
  mutate(private_net_benefits = profits,
         public_net_benefits_low = (direct_value + protein_value) - (discard_value + tot_subs + fuel_c_value_high + sed_c_value_high),
         public_net_benefits_high = (direct_value + protein_value) - (discard_value + tot_subs + fuel_c_value_low + sed_c_value_low),
         net_benefits_low = (profits + direct_value + protein_value) - (discard_value + tot_subs + fuel_c_value_high + sed_c_value_high),
         net_benefits_high = (profits + direct_value + protein_value) - (discard_value + tot_subs + fuel_c_value_low + sed_c_value_low))

# Run Model
results <- RunModel(effort_multiplier = 1, fleet_input = fleet_input, bio_input = bio_input, start_year = 2021, end_year = 2050, return = "all", scc_low = scc_low, scc_high = scc_high)

# Extract variables to compare from the model
comp_vars <- c("fleet", "revenue", "bad_subs", "fuel_costs", "labor_costs", "total_costs", "direct_value", "protein_value", "discard_value", "tot_subs", "fuel_c_value", "sed_c_value", "private_net_benefits", "public_net_benefits", "net_benefits")

# Wrangle model data for comparison
utility_model <- results %>%
  dplyr::filter(t == 1) %>%
  dplyr::select(any_of(contains(comp_vars))) %>%
  pivot_longer(names_to = "SCC", cols = contains(c("low", "high"))) %>%
  mutate(var = case_when(grepl("_high", SCC) ~ str_replace(SCC, "_high", ""),
                         grepl("_low", SCC) ~ str_replace(SCC, "_low", "")),
         SCC = case_when(grepl("_high", SCC) ~ "high",
                         grepl("_low", SCC) ~ "low")) %>%
  pivot_wider(names_from = var, values_from = value) |>
  relocate(SCC, .before = 1) |>
  rename(level = SCC) |>
  mutate(type = "modeled") |>
  dplyr::select(-c(fleet_effort_multiplier, contains("credits"))) |>
  gather(group, value, -c(fleet, type, level)) %>%
  pivot_wider(id_cols = c(fleet, type, group), names_from = level)

# Wrangle 2021 calculated data for comparison
utility_est <- md %>%
  dplyr::select(any_of(contains(comp_vars))) %>%
  mutate(type = "calculated",
         fleet = "ALL") %>%
  gather(group, value, -c(fleet, type)) %>%
  mutate(level = ifelse(grepl("high", group), "high", "low"),
         group = case_when(grepl("low", group) ~ str_replace(group, "_low", ""),
                           grepl("high", group) ~ str_replace(group, "_high", ""),
                           T ~ group)) %>%
  pivot_wider(id_cols = c(fleet, type, group), names_from = level) %>%
  mutate(high = ifelse(is.na(high), low, high))

# Combine
utility_comp <- utility_model %>%
  bind_rows(utility_est) %>%
  mutate(group = factor(group, levels = comp_vars, ordered = T)) %>%
  mutate_at(vars(c("low", "high")), ~ifelse(group %in% c("fuel_costs", "labor_costs", "total_costs", "discard_value", "tot_subs", "fuel_c_value", "sed_c_value"), .*-1, .))

# Plot
utility_comp_plot <- utility_comp %>%
  ggplot()+
  geom_errorbar(aes(x = fct_rev(group), ymin = low/1e6, ymax = high/1e6, color = type), size = 1.5, alpha = 0.5)+
  geom_hline(yintercept = 0)+
  theme_basic_html()+
  labs(x = "", y = "Value (million EUR)")+
  coord_flip()

utility_comp_plot

# Save
save_plots(utility_comp_plot,
           file.path(fig_dir, "net_benefits_modeled_vs_calculated_comparison_2021.png"),
           width_in = 6.5,
           height_in = 5)
