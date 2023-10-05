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
source(list.files(here::here("model-functions"), pattern = "*.R", full.names = T))

# Directory to save figures
fig_dir <- file.path(eu_project_dir, "figures", "03-main", "aggregate-projections")

### ----------------------------------------------------------------------------
# Step 1: Load fleet inputs ----------------------------------------------------
### ----------------------------------------------------------------------------

# Load model inputs
load(file.path(eu_project_dir, "data", "02-processed", "model-inputs", "aggregate_model_input_low_eu.Rdata"))
load(file.path(eu_project_dir, "data", "02-processed", "model-inputs", "aggregate_model_input_high_eu.Rdata"))

# Load data used to create model inputs for comparison
model_data_raw <- read_rds(file.path(eu_project_dir, "data", "02-processed", "utility", "all_utility_by_year.rds"))

# For this run we used 2021 data only
md <- model_data_raw %>%
  dplyr::filter(year == 2021) %>%
  mutate(industry_utility_low = profit_subs_low, 
         industry_utility_high = profit_subs_high, 
         global_utility_low = -1*(c_value_high_infl+sed_c_value_high),
         global_utility_high = -1*(c_value_low+sed_c_value_low),
         society_utility_low = (employment_value + value_protein_low) - (discards_value_usd + tot_subs_usd + c_value_high_infl + sed_c_value_high),
         society_utility_high = (employment_value + value_protein_high) - (discards_value_usd + tot_subs_usd + c_value_low + sed_c_value_low))

### ----------------------------------------------------------------------------
# Step 2: Model test runs (present day) ----------------------------------------
### ----------------------------------------------------------------------------
# We first want to compare the outputs of our projection model to our present-day calculations to get a sense of how much the model is over- or under-estimating values

# Test runs
results_low <- RunModel(effort_multiplier = 1, fleet_input = fleet_input_low, bio_input = bio_input, n_years = 20, return = "all")
results_high <- RunModel(effort_multiplier = 1, fleet_input = fleet_input_high, bio_input = bio_input, n_years = 20, return = "all")

# Extract starting utility from the model
utility_model_low <- results_low %>%
  dplyr::filter(t == 1) %>%
  dplyr::select(fleet, contains("utility")) %>%
  mutate(level = "low")

utility_model_high <- results_high %>%
  dplyr::filter(t == 1) %>%
  dplyr::select(fleet, contains("utility")) %>%
  mutate(level = "high")

utility_model <- utility_model_low %>%
  bind_rows(utility_model_high) %>%
  mutate(type = "modeled") %>%
  gather(group, value, contains("utility")) %>%
  mutate(group = case_when(group == "industry_utility" ~ "industry",
                           group == "local_utility" ~ "public (local)",
                           group == "global_utility" ~ "public (global)",
                           group == "society_utility" ~ "public (total)",
                           T ~ "net"))

# Extract current estimated utility
utility_est <- md %>%
  dplyr::select(contains("utility")) %>%
  mutate(type = "calculated",
         fleet = "ALL") %>%
  pivot_longer(cols = c(contains("low"), contains("high"))) %>%
  mutate(level = ifelse(grepl("low", name), "low", "high"),
         group = case_when(grepl("low", name) ~ str_replace(name, "_utility_low", ""),
                           grepl("high", name) ~ str_replace(name, "_utility_high", ""))) %>%
  mutate(group = case_when(group == "local" ~ "public (local)",
                           group == "global" ~ "public (global)",
                           group == "society" ~ "public (total)",
                           T ~ group)) %>%
  dplyr::select(-name)

# Combine
utility_comp <- utility_model %>%
  bind_rows(utility_est) %>%
  spread(level, value) %>%
  mutate(group = factor(group, levels = c("industry", "public (local)", "public (global)", "public (total)", "net"), ordered = T))

# Plot
utility_comp_plot <- utility_comp %>%
  ggplot()+
  geom_linerange(aes(x = type, ymin = low/1e6, ymax = high/1e6, color = type), size = 1.5)+
  geom_hline(yintercept = 0)+
  facet_grid(rows = vars(fleet), cols = vars(group), scales = "free_y")+
  theme_basic_html()+
  labs(x = "", y = "Utility (million US$)")

utility_comp_plot

# Save
save_plots(utility_comp_plot,
           file.path(fig_dir, "utility_present_comparison_plot.png"),
           width_in = 6.5,
           height_in = 4)

### ----------------------------------------------------------------------------
# Step 3: Utility as a function of effort (equilibrium value) ------------------
### ----------------------------------------------------------------------------

# Effort multiplier
effort_mult <- seq(0.01, 2, by = 0.01)

# Loop over effort multiplier
rbe_l <- map_df(effort_mult, RunModel, fleet_input = fleet_input_low, bio_input = bio_input, n_years = 30, return = "last")
rbe_h <- map_df(effort_mult, RunModel, fleet_input = fleet_input_high, bio_input = bio_input, n_years = 30, return = "last")

# Plots -----
# All variables
all_plots_low <- ProjectionPlots(dat = rbe_l,
                                 x_var = "tot_effort_multiplier", x_lab = "Effort relative to BAU",
                                 y_lab = "Value (billion US$)", y_conversion = 1e9,
                                 subtitle = "Low", width_in = 7.5, height_in = 8.5, 
                                 save_path = file.path(fig_dir, "projection_plots_30_years_low.png"))

all_plots_high <- ProjectionPlots(dat = rbe_h,
                                 x_var = "tot_effort_multiplier", x_lab = "Effort relative to BAU",
                                 y_lab = "Value (billion US$)", y_conversion = 1e9,
                                 subtitle = "High", width_in = 7.5, height_in = 8.5, 
                                 save_path = file.path(fig_dir, "projection_plots_30_years_high.png"))


# Utility tradeoff (global vs. industry) - Low estimate
utility_tradeoff_plot_low <- TradeoffPlot(dat = rbe_l, 
                                          x_var = "global_utility", x_lim = c(-6.5,0), x_lab = "Cost to society globally (billion US$)", 
                                          y_var = "industry_utility", y_lim = c(-6,2), y_lab = "Industry benefit (billion US$)", 
                                          size_var = "tot_effort_multiplier", size_lim = c(0,2), size_lab = "Effort relative to BAU",
                                          color_var = "utility", color_lim = c(-12, 6), color_lab = "Net benefit (billion US$)", 
                                          subtitle = "Low", width_in = 6, height_in = 5, show_best = T,
                                          save_path = file.path(fig_dir, "utility_tradeoff_plot_global_vs_industry_low.png"))

utility_tradeoff_plot_low

# Utility tradeoff (global vs. industry) - High estimate
utility_tradeoff_plot_high <- TradeoffPlot(dat = rbe_h, 
                                           x_var = "global_utility", x_lim = c(-2,0), x_lab = "Cost to society globally (billion US$)",
                                           y_var = "industry_utility", y_lim = c(-3,2), y_lab = "Industry benefit (billion US$)", 
                                           size_var = "tot_effort_multiplier", size_lim = c(0,2), size_lab = "Effort relative to BAU", 
                                           color_var = "utility", color_lim = c(-12, 6), color_lab = "Net benefit (billion US$)",
                                           subtitle = "High", width_in = 6, height_in = 5, show_best = T,
                                           save_path = file.path(fig_dir, "utility_tradeoff_plot_global_vs_industry_high.png"))

utility_tradeoff_plot_high
  
# Utility tradeoff (global vs. industry) - Combined
utility_tradeoff_plot <- cowplot::plot_grid(cowplot::plot_grid(utility_tradeoff_plot_low+theme(legend.position = "none"), 
                                                              utility_tradeoff_plot_high+theme(legend.position = "none"), ncol = 2),
                                           get_legend(utility_tradeoff_plot_low), ncol = 1, rel_heights = c(2,0.5))
  
save_plots(utility_tradeoff_plot,file.path(fig_dir, "utility_tradeoff_plot_global_vs_industry_combo.png"), width_in = 8, height_in = 5)

utility_tradeoff_plot

### ----------------------------------------------------------------------------
# Step 4: Utility as a function of effort (NPV) -------------------------------- 
### ----------------------------------------------------------------------------

# Loop over effort multiplier
rbe_l_npv <- map_df(effort_mult, RunModel, fleet_input = fleet_input_low, bio_input = bio_input, n_years = 5, return = "npv")
rbe_h_npv <- map_df(effort_mult, RunModel, fleet_input = fleet_input_high, bio_input = bio_input, n_years = 5, return = "npv")

# Plots -----
# Utility tradeoff (global vs. industry) - Low estimate
utility_tradeoff_plot_npv_low <- TradeoffPlot(dat = rbe_l_npv, 
                                              x_var = "global_utility", y_var = "industry_utility", size_var = "tot_effort_multiplier", color_var = "utility", 
                                              x_lim = c(-7,0), y_lim = c(-4,2), size_lim = c(0,2), color_lim = c(-10, 18), 
                                              x_lab = "Global benefit (NPV, billion US$)", y_lab = "Industry benefit (NPV, billion US$)", 
                                              size_lab = "Effort relative to BAU", 
                                              color_lab = "Net benefit (NPV, billion US$)", subtitle = "Low",
                                              save_path = file.path(eu_project_dir, "figures", "03-main", "aggregate-projections", "utility_tradeoff_plot_npv_low.png"), width_in = 6, height_in = 6)

utility_tradeoff_plot_npv_low

# Utility tradeoff (global vs. industry) - High estimate
utility_tradeoff_plot_npv_high <- TradeoffPlot(dat = rbe_h_npv, 
                                              x_var = "global_utility", y_var = "industry_utility", size_var = "tot_effort_multiplier", color_var = "utility", 
                                              x_lim = c(-7,0), y_lim = c(-4,20), size_lim = c(0,2), color_lim = c(-10, 30), 
                                              x_lab = "Global benefit (NPV, billion US$)", y_lab = "Industry benefit (NPV, billion US$)", 
                                              size_lab = "Effort relative to BAU", 
                                              color_lab = "Net benefit (NPV, billion US$)", subtitle = "High",
                                              save_path = file.path(eu_project_dir, "figures", "03-main", "aggregate-projections", "utility_tradeoff_plot_npv_high.png"), width_in = 6, height_in = 6)

utility_tradeoff_plot_npv_high

# Combine plots
utility_tradeoff_npv_plot <- cowplot::plot_grid(cowplot::plot_grid(utility_tradeoff_plot_npv_low+theme(legend.position = "none"), 
                                                                   utility_tradeoff_plot_npv_high+theme(legend.position = "none"), ncol = 2),
                                            get_legend(utility_tradeoff_plot_npv_low), ncol = 1, rel_heights = c(2,0.5))

utility_tradeoff_npv_plot

# Save
save_plots(utility_tradeoff_npv_plot,
           file.path(eu_project_dir, "figures", "03-main", "aggregate-projections", "npv_utility_tradeoff_plot.png"),
           width_in = 8,
           height_in = 6)
