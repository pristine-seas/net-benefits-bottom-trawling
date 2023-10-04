### ----------------------------------------------------------------------------
### Run Model - Europe
### Version 1: Aggregate Fleet + Aggregate Stock
### ----------------------------------------------------------------------------

# Setup ------------------------------------------------------------------------

# Source helper script
source(here::here("common.R"))

# Source model functions
source(file.path(here::here("model-functions", "00_model_functions.R")))

# Source model wrapper function
source(file.path(here::here("model-functions", "00_model_wrapper.R")))

# Step 1: Load fleet inputs ---------------------------------------

# Load model inputs
load(file.path(eu_project_dir, "data", "02-processed", "model-inputs", "aggregate_model_input_low_eu.Rdata"))
load(file.path(eu_project_dir, "data", "02-processed", "model-inputs", "aggregate_model_input_high_eu.Rdata"))

# Load data used to create model inputs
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

# Step 2: Model test runs (present day) ----------------------------------------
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
           file.path(eu_project_dir, "figures", "03-main", "aggregate-projections", "utility_present_comparison_plot.png"),
           width_in = 6.5,
           height_in = 4)

# Step 3: Utility as a function of effort (equilibrium value) ------------------

# Loop over effort multiplier
effort_mult <- seq(0.01, 2, by = 0.01)
rbe_l <- map_df(effort_mult, RunModel, fleet_input = fleet_input_low, bio_input = bio_input, n_years = 20) %>% 
  mutate_at(vars(contains("utility")), ~./1e9)
rbe_h <- map_df(effort_mult, RunModel, fleet_input = fleet_input_high, bio_input = bio_input, n_years = 20) %>% 
  mutate_at(vars(contains("utility")), ~./1e9)

### Plots -----

# Utility tradeoff (global vs. industry) - Low estimate
utility_tradeoff_plot_low <- TradeoffPlot(dat = rbe_l, 
                                          x_var = "global_utility", y_var = "industry_utility", size_var = "tot_effort_multiplier", color_var = "utility", 
                                          x_lim = c(-1.5,0), y_lim = c(-4,2), size_lim = c(0,2), color_lim = c(-2, 6), 
                                          x_lab = "Global benefit (billion US$)", y_lab = "Industry benefit (billion US$)", 
                                          size_lab = "Effort relative to BAU", 
                                          color_lab = "Net benefit (billion US$)", subtitle = "Low",
                                          save_path = file.path(eu_project_dir, "figures", "03-main", "aggregate-projections", "utility_tradeoff_plot_low.png"), width_in = 6, height_in = 6)

utility_tradeoff_plot_low

# Utility tradeoff (global vs. industry) - High estimate
utility_tradeoff_plot_high <- TradeoffPlot(dat = rbe_h, 
                                           x_var = "global_utility", y_var = "industry_utility", size_var = "tot_effort_multiplier", color_var = "utility", 
                                           x_lim = c(-0.3,0), y_lim = c(-4,2), size_lim = c(0,2), color_lim = c(-2, 6), 
                                           x_lab = "Global benefit (billion US$)", y_lab = "Industry benefit (billion US$)", 
                                           size_lab = "Effort relative to BAU", 
                                           color_lab = "Net benefit (billion US$)", subtitle = "High",
                                           save_path = file.path(eu_project_dir, "figures", "03-main", "aggregate-projections", "utility_tradeoff_plot_high.png"), width_in = 6, height_in = 6)

utility_tradeoff_plot_high
  
# Combine plots
utility_tradeoff_plot <- cowplot::plot_grid(cowplot::plot_grid(utility_tradeoff_plot_low+theme(legend.position = "none"), 
                                                              utility_tradeoff_plot_high+theme(legend.position = "none"), ncol = 2),
                                           get_legend(utility_tradeoff_plot_low), ncol = 1, rel_heights = c(2,0.5))
  
# Save
save_plots(utility_tradeoff_plot,
           file.path(eu_project_dir, "figures", "03-main", "aggregate-projections", "utility_tradeoff_plot.png"),
           width_in = 8,
           height_in = 5.5)

# Step 4: Utility as a function of effort (NPV) -------------------------------- 

# Loop over effort multiplier
rbe_l_npv <- map_df(effort_mult, RunModel, fleet_input = fleet_input_low, bio_input = bio_input, n_years = 5, return = "npv") %>% 
  mutate_at(vars(contains("utility")), ~./1e9)
rbe_h_npv <- map_df(effort_mult, RunModel, fleet_input = fleet_input_high, bio_input = bio_input, n_years = 5, return = "npv") %>% 
  mutate_at(vars(contains("utility")), ~./1e9)

### Plots -----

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

### OLD ------------------------------------------------------------------------

# ### Full set of plots
# 
# # Fishing
# projection_plots_fishing <- rbe_l %>%
#   dplyr::select(-t) %>%
#   mutate_at(vars("revenue", "costs", "profit"), ~./1e6) %>%
#   gather(parameter, value, -effort_multiplier) %>%
#   dplyr::filter(parameter %in% c("harvest", "revenue", "costs", "profit")) %>%
#   mutate(parameter = factor(parameter, levels = c("harvest", "revenue", "costs", "profit"), 
#                             labels = c("Harvest (mt)", "Revenue (million US$)", "Costs (million US$)", "Profits (million US$)"), ordered = T)) %>%
#   ggplot()+
#   geom_line(aes(x = effort_multiplier, y = value, group = parameter), color = "purple")+
#   theme_basic_html()+
#   labs(x = "Effort", y = "")+
#   facet_wrap(~parameter, ncol = 1, scales = "free_y")
# 
# # Direct employment
# projection_plots_de <- rbe_l %>%
#   dplyr::select(-t) %>%
#   mutate_at(vars("direct_value"), ~./1e6) %>%
#   gather(parameter, value, -effort_multiplier) %>%
#   dplyr::filter(parameter %in% c("direct_fte", "direct_value")) %>%
#   mutate(parameter = factor(parameter, levels = c("direct_fte", "direct_value"), labels = c("Direct FTE jobs", "Direct employment value (million US$)"), ordered = T)) %>%
#   ggplot()+
#   geom_line(aes(x = effort_multiplier, y = value, group = parameter), color = "darkgreen")+
#   theme_basic_html()+
#   labs(x = "Effort", y = "")+
#   facet_wrap(~parameter, ncol = 1, scales = "free_y")
# 
# # # Indirect employment
# # projection_plots_ide <- rbe_l %>%
# #   dplyr::select(-t) %>%
# #   mutate_at(vars("indirect_value"), ~./1e6) %>%
# #   gather(parameter, value, -effort_multiplier) %>%
# #   dplyr::filter(parameter %in% c("indirect_fte", "indirect_value")) %>%
# #   mutate(parameter = factor(parameter, levels = c("indirect_fte", "indirect_value"), labels = c("Indirect FTE jobs", "Indirect employment value (million US$)"), ordered = T)) %>%
# #   ggplot()+
# #   geom_line(aes(x = effort_multiplier, y = value, group = parameter), color = "aquamarine4")+
# #   theme_basic_html()+
# #   labs(x = "Effort", y = "")+
# #   facet_wrap(~parameter, ncol = 1, scales = "free_y")
# 
# # Protein
# projection_plots_protein <- rbe_l %>%
#   dplyr::select(-t) %>%
#   mutate_at(vars("protein_value"), ~./1e6) %>%
#   gather(parameter, value, -effort_multiplier) %>%
#   dplyr::filter(parameter %in% c("food_provided", "protein_value")) %>%
#   mutate(parameter = factor(parameter, levels = c("food_provided", "protein_value"), labels = c("Food provided (mt)", "Protein value (million US$)"), ordered = T)) %>%
#   ggplot()+
#   geom_line(aes(x = effort_multiplier, y = value, group = parameter), color = "cornflowerblue")+
#   theme_basic_html()+
#   labs(x = "Effort", y = "")+
#   facet_wrap(~parameter, ncol = 1, scales = "free_y")
# 
# # Carbon 
# projection_plots_carbon <- rbe_l %>%
#   dplyr::select(-t) %>%
#   mutate_at(vars("carbon_emitted", "carbon_disturbed"), ~./1e6) %>%
#   gather(parameter, value, -effort_multiplier) %>%
#   dplyr::filter(parameter %in% c("carbon_emitted", "carbon_disturbed")) %>%
#   mutate(parameter = factor(parameter, levels = c("carbon_emitted", "carbon_disturbed"), labels = c("Value of C emitted from fuel (million US$)", "Value of C emitted from sediment (million US$)"), ordered = T)) %>%
#   ggplot()+
#   geom_line(aes(x = effort_multiplier, y = value, group = parameter), color = "orange")+
#   theme_basic_html()+
#   labs(x = "Effort", y = "")+
#   facet_wrap(~parameter, ncol = 1, scales = "free_y")
# 
# # Discards
# # projection_plots_discards <- rbe_l %>%
# #   dplyr::select(-t) %>%
# #   mutate_at(vars("carbon_emitted", "carbon_disturbed"), ~./1e6) %>%
# #   gather(parameter, value, -effort_multiplier) %>%
# #   dplyr::filter(parameter %in% c("carbon_emitted", "carbon_disturbed")) %>%
# #   mutate(parameter = factor(parameter, levels = c("carbon_emitted", "carbon_disturbed"), labels = c("Value of C emitted from fuel (million US$)", "Value of carbon emitted from sediment (million US$)"), ordered = T)) %>%
# #   ggplot()+
# #   geom_line(aes(x = effort_multiplier, y = value, group = parameter), color = "orange")+
# #   theme_basic_html()+
# #   labs(x = "Effort", y = "")+
# #   facet_wrap(~parameter, ncol = 1, scales = "free_y")
# 
# # Utility
# projection_plots_utility <- rbe_l %>%
#   dplyr::select(-t) %>%
#   mutate_at(vars("industry_utility", "society_utility", "utility"), ~./1e6) %>%
#   gather(parameter, value, -effort_multiplier) %>%
#   dplyr::filter(parameter %in% c("BvsK", "industry_utility", "society_utility", "utility")) %>%
#   mutate(parameter = factor(parameter, levels = c("BvsK", "industry_utility", "society_utility", "utility"), labels = c("Stock size (B/K)", "Utility to industry (million US$)", "Utility to society (million US$", "Net utility (million US$)"), ordered = T)) %>%
#   ggplot()+
#   geom_line(aes(x = effort_multiplier, y = value, group = parameter), color = "black")+
#   theme_basic_html()+
#   labs(x = "Effort", y = "")+
#   facet_wrap(~parameter, ncol = 1, scales = "free_y")
# 
#  
# projection_plots_all <- cowplot::plot_grid(projection_plots_fishing, 
#                                            plot_grid(NULL,
#                                                      plot_grid(projection_plots_de,
#                                                                projection_plots_protein,
#                                                                projection_plots_carbon,
#                                                                nrow = 1),
#                                                      NULL,
#                                                      ncol = 1,
#                                                      rel_heights = c(1,2,1)),
#                                            projection_plots_utility,
#                                            nrow = 1,
#                                            align = "h",
#                                            rel_widths = c(1,3,1))
# 
# projection_plots_all
# 
# # Save
# save_plots(projection_plots_all,
#            file.path(gabon_project_dir, "figures", "02-main", "01-aggregate", "projection_plots_all.png"),
#            width_in = 12,
#            height_in = 6)