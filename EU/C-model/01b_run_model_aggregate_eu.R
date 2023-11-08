### ----------------------------------------------------------------------------
### Run Model - Europe
### Version 1: Aggregate Fleet
### ----------------------------------------------------------------------------

### ----------------------------------------------------------------------------
# Setup ------------------------------------------------------------------------
### ----------------------------------------------------------------------------

# Source helper script
source(here::here("common.R"))

# Source model functions
sapply(list.files(here::here("model-functions"), pattern = "*.R", full.names = T), source)

# Directory to save figures
fig_dir <- file.path(eu_project_dir, "figures", "03-main", "aggregate-projections", "v1")

### ----------------------------------------------------------------------------
# Step 1: Load inputs ----------------------------------------------------------
### ----------------------------------------------------------------------------

# Load model inputs
load(file.path(eu_project_dir, "data", "02-processed", "model-inputs", "aggregate_model_input_best_eu.Rdata"))
# load(file.path(eu_project_dir, "data", "02-processed", "model-inputs", "aggregate_model_input_low_eu.Rdata"))
# load(file.path(eu_project_dir, "data", "02-processed", "model-inputs", "aggregate_model_input_high_eu.Rdata"))

# Load social cost of carbon timeseries
social_cost_c_dat <- read_csv(file.path(eu_project_dir, "data", "01-raw", "SCC", "tsd_2021_annual_unrounded.csv")) %>%
  mutate(percent_change = `3.0%_CO2` / lag(`3.0%_CO2`)) %>%
  mutate(percent_change = ifelse(is.na(percent_change), 1, percent_change))

scc_low <- social_cost_c_dat$`3.0%_CO2`
names(scc_low) <- social_cost_c_dat$year

# Estimate timeseries for higher data
social_cost_c_est <- tibble(year = seq(2020, 2050), value = NA) %>% 
  left_join(social_cost_c_dat %>% dplyr::select(year, percent_change), by = "year")

social_cost_c_est$value[1] <- 190

for(i in 2:nrow(social_cost_c_est)){
  social_cost_c_est$value[i] <- social_cost_c_est$value[i-1]*social_cost_c_est$percent_change[i]
}

scc_high <- social_cost_c_est$value
names(scc_high) <- social_cost_c_est$year

### ----------------------------------------------------------------------------
# Step 2: Model test runs (present day) ----------------------------------------
### ----------------------------------------------------------------------------
# We first want to compare the outputs of our projection model to our present-day calculations to get a sense of how much the model is over- or under-estimating values

# Load data used to create model inputs for comparison
model_data_raw <- read_rds(file.path(eu_project_dir, "data", "02-processed", "utility", "all_utility_by_year.rds"))

# For this run we used 2021 data only
md <- model_data_raw %>%
  dplyr::filter(year == 2021) %>%
  dplyr::select(year, revenue = rev_usd, bad_subs = bad_subs_usd, fuel_costs = total_fuel_cost_low, labor_costs = total_labor_cost, total_costs = total_cost_low, profits = profit_subs_high, direct_value = employment_value, discard_value = discards_value_usd, tot_subs = tot_subs_usd, protein_value = value_protein, fuel_c_value_low = c_value_low, fuel_c_value_high = c_value_low_infl, sed_c_value_low, sed_c_value_high) %>%
  mutate(local_utility = (direct_value + protein_value) - (discard_value + tot_subs),
         global_utility_low = -1*(fuel_c_value_high+sed_c_value_high),
         global_utility_high = -1*(fuel_c_value_low+sed_c_value_low),
         utility_low = (profits + direct_value + protein_value) - (discard_value + tot_subs + fuel_c_value_high + sed_c_value_high),
         utility_high = (profits + direct_value + protein_value) - (discard_value + tot_subs + fuel_c_value_low + sed_c_value_low))

# Test runs
results_low <- RunModel(effort_multiplier = 1, fleet_input = fleet_input, bio_input = bio_input, start_year = 2021, end_year = 2050, return = "all", scc = scc_high)
results_high <- RunModel(effort_multiplier = 1, fleet_input = fleet_input, bio_input = bio_input, start_year = 2021, end_year = 2050, return = "all", scc = scc_low)

# Extract variables to compare from the model
comp_vars <- c("fleet", "revenue", "bad_subs", "fuel_costs", "labor_costs", "total_costs", "direct_value", "protein_value", "discard_value", "tot_subs", "fuel_c_value", "sed_c_value", "profits", "local_utility", "global_utility", "utility")

# Wrangle model data for comparison
utility_model_low <- results_low %>%
  dplyr::filter(t == 1) %>%
  dplyr::select(any_of(comp_vars)) %>%
  mutate(level = "low")

utility_model_high <- results_high %>%
  dplyr::filter(t == 1) %>%
  dplyr::select(any_of(comp_vars)) %>%
  mutate(level = "high")

utility_model <- utility_model_low %>%
  bind_rows(utility_model_high) %>%
  mutate(type = "modeled") %>%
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
  labs(x = "", y = "Value (million US$)")+
  coord_flip()

utility_comp_plot

# Save
save_plots(utility_comp_plot,
           file.path(fig_dir, "utility_present_comparison_plot.png"),
           width_in = 6.5,
           height_in = 5)

### ----------------------------------------------------------------------------
# Step 3: Utility as a function of effort (equilibrium value) ------------------
### ----------------------------------------------------------------------------

# Get BAU sed carbon emissions
sed_co2_l_bau <- results_low$sed_co2_emitted
sed_co2_h_bau <- results_high$sed_co2_emitted

# Effort multiplier
effort_mult <- seq(0.01, 2, by = 0.01)

# Loop over effort multiplier
rbe_l <- map_df(effort_mult, RunModel, fleet_input = fleet_input, bio_input = bio_input, start_year = 2021, end_year = 2050, return = "last", bau_sed_co2_emitted = sed_co2_l_bau, scc = scc_high)
rbe_h <- map_df(effort_mult, RunModel, fleet_input = fleet_input, bio_input = bio_input, start_year = 30, end_year = 2050, return = "last", bau_sed_co2_emitted = sed_co2_h_bau, scc = scc_low)

# Plots -----
# All variables
all_plots_low <- ProjectionPlots(dat = rbe_l,
                                 x_var = "tot_effort_multiplier", x_lab = "Effort relative to BAU",
                                 y_lab = "Value (billion US$)", y_conversion = 1e9,
                                 subtitle = "Low", width_in = 7.5, height_in = 8.5, 
                                 save_path = file.path(fig_dir, "projection_plots_30_years_low_dis.png"))

all_plots_high <- ProjectionPlots(dat = rbe_h,
                                 x_var = "tot_effort_multiplier", x_lab = "Effort relative to BAU",
                                 y_lab = "Value (billion US$)", y_conversion = 1e9,
                                 subtitle = "High", width_in = 7.5, height_in = 8.5, 
                                 save_path = file.path(fig_dir, "projection_plots_30_years_high_dis.png"))


### Utility tradeoff (global vs. industry) ---
# Low estimate
y_lim_curr <- c(-10,3)
color_lim_curr <- c(-75,10)

utility_tradeoff_plot_g_v_i_low <- TradeoffPlot(dat = rbe_l, 
                                          x_var = "global_utility", x_lim = c(-77,0), x_lab = "Cost to society globally (billion US$)", 
                                          y_var = "industry_utility", y_lim = y_lim_curr, y_lab = "Industry benefit (billion US$)", 
                                          size_var = "tot_effort_multiplier", size_lim = c(0,2), size_lab = "Effort relative to BAU",
                                          color_var = "utility", color_lim = color_lim_curr, color_lab = "Net benefit (billion US$)", 
                                          subtitle = "Low SCC", width_in = 6, height_in = 5, show_best = T,
                                          save_path = file.path(fig_dir, "utility_tradeoff_plot_global_vs_industry_low_dis.png"))

utility_tradeoff_plot_g_v_i_low

# High estimate
utility_tradeoff_plot_g_v_i_high <- TradeoffPlot(dat = rbe_h, 
                                           x_var = "global_utility", x_lim = c(-12,0), x_lab = "Cost to society globally (billion US$)",
                                           y_var = "industry_utility", y_lim = y_lim_curr, y_lab = "Industry benefit (billion US$)", 
                                           size_var = "tot_effort_multiplier", size_lim = c(0,2), size_lab = "Effort relative to BAU", 
                                           color_var = "utility", color_lim = color_lim_curr, color_lab = "Net benefit (billion US$)",
                                           subtitle = "High SCC", width_in = 6, height_in = 5, show_best = T,
                                           save_path = file.path(fig_dir, "utility_tradeoff_plot_global_vs_industry_high_dis.png"))

utility_tradeoff_plot_g_v_i_high
  
# Combined
utility_tradeoff_g_v_i_plot <- cowplot::plot_grid(cowplot::plot_grid(utility_tradeoff_plot_g_v_i_low+theme(legend.position = "none"), 
                                                               utility_tradeoff_plot_g_v_i_high+theme(legend.position = "none"), ncol = 2),
                                           get_legend(utility_tradeoff_plot_g_v_i_low), ncol = 1, rel_heights = c(2,0.5))
  
save_plots(utility_tradeoff_g_v_i_plot,file.path(fig_dir, "utility_tradeoff_plot_global_vs_industry_combo_dis.png"), width_in = 8, height_in = 5)

utility_tradeoff_g_v_i_plot

### Utility tradeoff (local vs. industry) ---
# Low estimate
utility_tradeoff_plot_l_v_i_low <- TradeoffPlot(dat = rbe_l, 
                                                x_var = "local_utility", x_lim = c(0,5), x_lab = "Benefit to local society (billion US$)", 
                                                y_var = "industry_utility", y_lim = y_lim_curr, y_lab = "Industry benefit (billion US$)", 
                                                size_var = "tot_effort_multiplier", size_lim = c(0,2), size_lab = "Effort relative to BAU",
                                                color_var = "utility", color_lim = color_lim_curr, color_lab = "Net benefit (billion US$)", 
                                                subtitle = "Low SCC", width_in = 6, height_in = 5, show_best = T,
                                                save_path = file.path(fig_dir, "utility_tradeoff_plot_local_vs_industry_low_dis.png"))

utility_tradeoff_plot_l_v_i_low

# High estimate
utility_tradeoff_plot_l_v_i_high <- TradeoffPlot(dat = rbe_h, 
                                                 x_var = "local_utility", x_lim = c(0, 5), x_lab = "Benefit to local society (billion US$)",
                                                 y_var = "industry_utility", y_lim = y_lim_curr, y_lab = "Industry benefit (billion US$)", 
                                                 size_var = "tot_effort_multiplier", size_lim = c(0,2), size_lab = "Effort relative to BAU", 
                                                 color_var = "utility", color_lim = color_lim_curr, color_lab = "Net benefit (billion US$)",
                                                 subtitle = "High SCC", width_in = 6, height_in = 5, show_best = T,
                                                 save_path = file.path(fig_dir, "utility_tradeoff_plot_local_vs_industry_high_dis.png"))

utility_tradeoff_plot_l_v_i_high

# Combined
utility_tradeoff_l_v_i_plot <- cowplot::plot_grid(cowplot::plot_grid(utility_tradeoff_plot_l_v_i_low+theme(legend.position = "none"), 
                                                                     utility_tradeoff_plot_l_v_i_high+theme(legend.position = "none"), ncol = 2),
                                                  get_legend(utility_tradeoff_plot_l_v_i_low), ncol = 1, rel_heights = c(2,0.5))

save_plots(utility_tradeoff_l_v_i_plot, file.path(fig_dir, "utility_tradeoff_plot_local_vs_industry_combo_dis.png"), width_in = 8, height_in = 5)

utility_tradeoff_l_v_i_plot

### Utility tradeoff (society total vs. industry) ---
# Low estimate
utility_tradeoff_plot_s_v_i_low <- TradeoffPlot(dat = rbe_l, 
                                                x_var = "society_utility", x_lim = c(-70,0), x_lab = "Benefit to society (billion US$)", 
                                                y_var = "industry_utility", y_lim = y_lim_curr, y_lab = "Industry benefit (billion US$)", 
                                                size_var = "tot_effort_multiplier", size_lim = c(0,2), size_lab = "Effort relative to BAU",
                                                color_var = "utility", color_lim = color_lim_curr, color_lab = "Net benefit (billion US$)", 
                                                subtitle = "Low SCC", width_in = 6, height_in = 5, show_best = T,
                                                save_path = file.path(fig_dir, "utility_tradeoff_plot_society_vs_industry_low_dis.png"))

utility_tradeoff_plot_s_v_i_low

# High estimate
utility_tradeoff_plot_s_v_i_high <- TradeoffPlot(dat = rbe_h, 
                                                 x_var = "society_utility", x_lim = c(-30, 3), x_lab = "Benefit to society (billion US$)",
                                                 y_var = "industry_utility", y_lim = y_lim_curr, y_lab = "Industry benefit (billion US$)", 
                                                 size_var = "tot_effort_multiplier", size_lim = c(0,2), size_lab = "Effort relative to BAU", 
                                                 color_var = "utility", color_lim = color_lim_curr, color_lab = "Net benefit (billion US$)",
                                                 subtitle = "High", width_in = 6, height_in = 5, show_best = T,
                                                 save_path = file.path(fig_dir, "utility_tradeoff_plot_society_vs_industry_high_dis.png"))

utility_tradeoff_plot_s_v_i_high

# Combined
utility_tradeoff_s_v_i_plot <- cowplot::plot_grid(cowplot::plot_grid(utility_tradeoff_plot_s_v_i_low+theme(legend.position = "none"), 
                                                                     utility_tradeoff_plot_s_v_i_high+theme(legend.position = "none"), ncol = 2),
                                                  get_legend(utility_tradeoff_plot_s_v_i_low), ncol = 1, rel_heights = c(2,0.5))

save_plots(utility_tradeoff_s_v_i_plot, file.path(fig_dir, "utility_tradeoff_plot_society_vs_industry_combo_dis.png"), width_in = 8, height_in = 5)

utility_tradeoff_s_v_i_plot

### Utility tradeoff (society total vs. industry) --- WITH CREDITS
# Low estimate
utility_tradeoff_plot_s_v_i_low_credits <- TradeoffPlot(dat = rbe_l, 
                                                x_var = "society_utility_credits", x_lim = c(-16,40), x_lab = "Benefit to society (billion US$)", 
                                                y_var = "industry_utility", y_lim = y_lim_curr, y_lab = "Industry benefit (billion US$)", 
                                                size_var = "tot_effort_multiplier", size_lim = c(0,2), size_lab = "Effort relative to BAU",
                                                color_var = "utility_credits", color_lim = c(-20,40), color_lab = "Net benefit (billion US$)", 
                                                subtitle = "Low", width_in = 6, height_in = 5, show_best = T,
                                                save_path = file.path(fig_dir, "utility_tradeoff_plot_society_vs_industry_low_dis_CREDITS.png"))

utility_tradeoff_plot_s_v_i_low_credits

# High estimate
utility_tradeoff_plot_s_v_i_high_credits <- TradeoffPlot(dat = rbe_h, 
                                                 x_var = "society_utility_credits", x_lim = c(-2,12), x_lab = "Benefit to society (billion US$)",
                                                 y_var = "industry_utility", y_lim = y_lim_curr, y_lab = "Industry benefit (billion US$)", 
                                                 size_var = "tot_effort_multiplier", size_lim = c(0,2), size_lab = "Effort relative to BAU", 
                                                 color_var = "utility_credits", color_lim = c(-20,40), color_lab = "Net benefit (billion US$)",
                                                 subtitle = "High", width_in = 6, height_in = 5, show_best = T,
                                                 save_path = file.path(fig_dir, "utility_tradeoff_plot_society_vs_industry_high_dis_CREDITS.png"))

utility_tradeoff_plot_s_v_i_high_credits

# Combined
utility_tradeoff_s_v_i_plot_credits <- cowplot::plot_grid(cowplot::plot_grid(utility_tradeoff_plot_s_v_i_low_credits+theme(legend.position = "none"), 
                                                                     utility_tradeoff_plot_s_v_i_high_credits+theme(legend.position = "none"), ncol = 2),
                                                  get_legend(utility_tradeoff_plot_s_v_i_low_credits), ncol = 1, rel_heights = c(2,0.5))

save_plots(utility_tradeoff_s_v_i_plot_credits, file.path(fig_dir, "utility_tradeoff_plot_society_vs_industry_combo_dis_CREDITS.png"), width_in = 8, height_in = 5)

utility_tradeoff_s_v_i_plot_credits

### ----------------------------------------------------------------------------
# Step 4: Utility as a function of effort (NPV, 3 year) ------------------------
### ----------------------------------------------------------------------------

# Loop over effort multiplier
rbe_l_npv <- map_df(effort_mult, RunModel, fleet_input = fleet_input_low, bio_input = bio_input, n_years = 3, return = "npv")
rbe_h_npv <- map_df(effort_mult, RunModel, fleet_input = fleet_input_high, bio_input = bio_input, n_years = 3, return = "npv")

### Utility tradeoff (global vs. industry)
y_lim_npv <- c(-5,7)
color_lim_npv <- c(-300,20)

# Low estimate
utility_tradeoff_plot_g_v_i_npv_low <- TradeoffPlot(dat = rbe_l_npv, 
                                          x_var = "global_utility", x_lim = c(-220,0), x_lab = "Cost to society globally (billion US$)", 
                                          y_var = "industry_utility", y_lim = y_lim_npv, y_lab = "Industry benefit (billion US$)", 
                                          size_var = "tot_effort_multiplier", size_lim = c(0,2), size_lab = "Effort relative to BAU",
                                          color_var = "utility", color_lim = color_lim_npv, color_lab = "Net benefit (billion US$)", 
                                          subtitle = "Low", width_in = 6, height_in = 5, show_best = T,
                                          save_path = file.path(fig_dir, "utility_tradeoff_plot_global_vs_industry_npv_3year_low.png"))

utility_tradeoff_plot_g_v_i_npv_low

# Utility tradeoff (global vs. industry) - High estimate
utility_tradeoff_plot_g_v_i_npv_high <- TradeoffPlot(dat = rbe_h_npv, 
                                              x_var = "global_utility", x_lim = c(-75,0), x_lab = "Cost to society globally (billion US$)", 
                                              y_var = "industry_utility", y_lim = y_lim_npv, y_lab = "Industry benefit (billion US$)", 
                                              size_var = "tot_effort_multiplier", size_lim = c(0,2), size_lab = "Effort relative to BAU",
                                              color_var = "utility", color_lim = color_lim_npv, color_lab = "Net benefit (billion US$)", 
                                              subtitle = "High", width_in = 6, height_in = 5, show_best = T,
                                              save_path = file.path(fig_dir, "utility_tradeoff_plot_global_vs_industry_npv_3year_high.png"))

utility_tradeoff_plot_g_v_i_npv_high


# Utility tradeoff (global vs. industry) - Combined
utility_tradeoff_g_v_i_npv_plot <- plot_grid(plot_grid(utility_tradeoff_plot_g_v_i_npv_low+theme(legend.position = "none"), 
                                                       utility_tradeoff_plot_g_v_i_npv_high+theme(legend.position = "none"), ncol = 2),
                                            get_legend(utility_tradeoff_plot_g_v_i_npv_low), ncol = 1, rel_heights = c(2,0.5))

save_plots(utility_tradeoff_g_v_i_npv_plot, 
           file.path(fig_dir, "utility_tradeoff_plot_global_vs_industry_npv_3year_combo.png"), width_in = 8, height_in = 5)

utility_tradeoff_g_v_i_npv_plot

### Utility tradeoff (local vs. industry)
# Low estimate
utility_tradeoff_plot_l_v_i_npv_low <- TradeoffPlot(dat = rbe_l_npv, 
                                                    x_var = "local_utility", x_lim = c(0,15), x_lab = "Benefit to local society (billion US$)", 
                                                    y_var = "industry_utility", y_lim = y_lim_npv, y_lab = "Industry benefit (billion US$)", 
                                                    size_var = "tot_effort_multiplier", size_lim = c(0,2), size_lab = "Effort relative to BAU",
                                                    color_var = "utility", color_lim = color_lim_npv, color_lab = "Net benefit (billion US$)", 
                                                    subtitle = "Low", width_in = 6, height_in = 5, show_best = T,
                                                    save_path = file.path(fig_dir, "utility_tradeoff_plot_local_vs_industry_npv_3year_low.png"))

utility_tradeoff_plot_l_v_i_npv_low

# Utility tradeoff (local vs. industry) - High estimate
utility_tradeoff_plot_l_v_i_npv_high <- TradeoffPlot(dat = rbe_h_npv, 
                                                     x_var = "local_utility", x_lim = c(0, 26), x_lab = "Benefit to local society (billion US$)", 
                                                     y_var = "industry_utility", y_lim = y_lim_npv, y_lab = "Industry benefit (billion US$)", 
                                                     size_var = "tot_effort_multiplier", size_lim = c(0,2), size_lab = "Effort relative to BAU",
                                                     color_var = "utility", color_lim = color_lim_npv, color_lab = "Net benefit (billion US$)", 
                                                     subtitle = "High", width_in = 6, height_in = 5, show_best = T,
                                                     save_path = file.path(fig_dir, "utility_tradeoff_plot_local_vs_industry_npv_3year_high.png"))

utility_tradeoff_plot_l_v_i_npv_high


# Utility tradeoff (global vs. industry) - Combined
utility_tradeoff_l_v_i_npv_plot <- plot_grid(plot_grid(utility_tradeoff_plot_l_v_i_npv_low+theme(legend.position = "none"), 
                                                       utility_tradeoff_plot_l_v_i_npv_high+theme(legend.position = "none"), ncol = 2),
                                             get_legend(utility_tradeoff_plot_l_v_i_npv_low), ncol = 1, rel_heights = c(2,0.5))

save_plots(utility_tradeoff_l_v_i_npv_plot, 
           file.path(fig_dir, "utility_tradeoff_plot_local_vs_industry_npv_3year_combo.png"), width_in = 8, height_in = 5)

utility_tradeoff_l_v_i_npv_plot

# ### ----------------------------------------------------------------------------
# # Step 5: Utility as a function of effort (NPV, 5 year) ------------------------
# ### ----------------------------------------------------------------------------
# 
# # Loop over effort multiplier
# rbe_l_npv2 <- map_df(effort_mult, RunModel, fleet_input = fleet_input_low, bio_input = bio_input, n_years = 5, return = "npv")
# rbe_h_npv2 <- map_df(effort_mult, RunModel, fleet_input = fleet_input_high, bio_input = bio_input, n_years = 5, return = "npv")
# 
# # Plots -----
# # Utility tradeoff (global vs. industry) - Low estimate
# utility_tradeoff_plot_npv_low2 <- TradeoffPlot(dat = rbe_l_npv2, 
#                                               x_var = "global_utility", x_lim = c(-30,0), x_lab = "Cost to society globally (billion US$)", 
#                                               y_var = "industry_utility", y_lim = c(-6,6), y_lab = "Industry benefit (billion US$)", 
#                                               size_var = "tot_effort_multiplier", size_lim = c(0,2), size_lab = "Effort relative to BAU",
#                                               color_var = "utility", color_lim = c(-15, 25), color_lab = "Net benefit (billion US$)", 
#                                               subtitle = "Low", width_in = 6, height_in = 5, show_best = T,
#                                               save_path = file.path(fig_dir, "utility_tradeoff_plot_global_vs_industry_npv_5year_low.png"))
# 
# utility_tradeoff_plot_npv_low2
# 
# # Utility tradeoff (global vs. industry) - High estimate
# utility_tradeoff_plot_npv_high2 <- TradeoffPlot(dat = rbe_h_npv2, 
#                                                x_var = "global_utility", x_lim = c(-5,0), x_lab = "Cost to society globally (billion US$)", 
#                                                y_var = "industry_utility", y_lim = c(-6,6), y_lab = "Industry benefit (billion US$)", 
#                                                size_var = "tot_effort_multiplier", size_lim = c(0,2), size_lab = "Effort relative to BAU",
#                                                color_var = "utility", color_lim = c(-12, 25), color_lab = "Net benefit (billion US$)", 
#                                                subtitle = "High", width_in = 6, height_in = 5, show_best = T,
#                                                save_path = file.path(fig_dir, "utility_tradeoff_plot_global_vs_industry_npv_5year_high.png"))
# 
# utility_tradeoff_plot_npv_high2
# 
# 
# # Utility tradeoff (global vs. industry) - Combined
# utility_tradeoff_npv_plot2 <- cowplot::plot_grid(cowplot::plot_grid(utility_tradeoff_plot_npv_low2+theme(legend.position = "none"), 
#                                                                     utility_tradeoff_plot_npv_high2+theme(legend.position = "none"), ncol = 2),
#                                                 get_legend(utility_tradeoff_plot_npv_low2), ncol = 1, rel_heights = c(2,0.5))
# 
# save_plots(utility_tradeoff_npv_plot, file.path(fig_dir, "utility_tradeoff_plot_global_vs_industry_npv_5year_combo.png"), width_in = 8, height_in = 5)
# 
# utility_tradeoff_npv_plot2
# 
# 
