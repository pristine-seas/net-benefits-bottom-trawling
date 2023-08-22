### ----------------------------------------------------------------------------
### Run Model - Gabon
### Version 1: Aggregate Fleet + Aggregate Stock
### ----------------------------------------------------------------------------

# Setup ------------------------------------------------------------------------

# Source helper script
source(here::here("common.R"))

# Source model functions
source(file.path(here::here("gabon", "C-model", "00_model_functions_g.R")))

# Source model wrapper function
source(file.path(here::here("gabon", "C-model", "00_model_wrapper_g.R")))

# Step 1: Load fleet inputs ---------------------------------------

# Load model inputs
load(file.path(here::here("gabon", "C-model", "model-inputs", "by_fleet_model_input_low_g.Rdata")))
load(file.path(here::here("gabon", "C-model", "model-inputs", "by_fleet_model_input_high_g.Rdata")))

# Load data used to create model inputs
model_data_raw <- read_rds(file.path(gabon_project_dir, "data", "02-processed", "utility", "all_utility_by_fleet_year.rds"))

# For this run, aggregate, and use 2017 data only
md <- model_data_raw %>%
  dplyr::filter(year == 2017)

# Fleet names 
fleet_names <- md$company

# Step 2: Model test runs (present day) ----------------------------------------

# Test runs
results_low <- RunModel(effort_multiplier = 1, fleet_input = fleet_input_low, bio_input = bio_input, n_years = 100, return = "all", fleet_names = fleet_names)
results_high <- RunModel(effort_multiplier = 1, fleet_input = fleet_input_high, bio_input = bio_input, n_years = 100, return = "all", fleet_names = fleet_names)

# Extract starting utility from the model
utility_model_low <- results_low %>%
  dplyr::filter(t == 1) %>%
  dplyr::select(fleet, contains("utility")) %>%
  mutate(level = "low", type = "modeled") %>%
  gather(group, value, contains("utility")) %>%
  mutate(group = case_when(group == "industry_utility" ~ "industry",
                           group == "society_utility" ~ "society",
                           T ~ "net"))

utility_model_high <- results_high %>%
  dplyr::filter(t == 1) %>%
  dplyr::select(fleet, contains("utility")) %>%
  mutate(level = "high", type = "modeled") %>%
  gather(group, value, contains("utility")) %>%
  mutate(group = case_when(group == "industry_utility" ~ "industry",
                           group == "society_utility" ~ "society",
                           T ~ "net"))

utility_model <- utility_model_low %>%
  bind_rows(utility_model_high)

# Extract current estimated utility
utility_est <- md %>%
  ungroup() %>%
  dplyr::select(fleet = company, contains("utility")) %>%
  #summarize_at(vars(contains("utility")), sum) %>%
  mutate(type = "calculated") %>%
  pivot_longer(cols = c(contains("low"), contains("high"))) %>%
  mutate(level = ifelse(grepl("low", name), "low", "high"),
         group = case_when(grepl("low", name) ~ str_replace(name, "_utility_low", ""),
                           grepl("high", name) ~ str_replace(name, "_utility_high", ""))) %>%
  dplyr::select(-name)

# Combine
utility_comp <- utility_model %>%
  bind_rows(utility_est) %>%
  spread(level, value) %>%
  mutate(group = factor(group, levels = c("industry", "society", "net"), ordered = T))

# Plot
utility_comp_plot <- utility_comp %>%
  ggplot()+
  geom_linerange(aes(x = type, ymin = low/1e6, ymax = high/1e6, color = type), size = 1.5)+
  geom_hline(yintercept = 0)+
  facet_grid(rows = vars(fleet), cols = vars(group), scales = "free_y")+
  theme_basic_html()+
  labs(x = "", y = "Utility (US$)")

# Save
save_plots(utility_comp_plot,
           file.path(gabon_project_dir, "figures", "02-main", "02-by-fleet", "utility_present_comparison_plot.png"),
           width_in = 8,
           height_in = 4.5)

# Step 3: Utility as a function of effort (equilibrium value) ------------------

# Loop over effort multiplier
effort_mult <- seq(0.01, 2, by = 0.01)

# Make effort multiplier table with every combination of those efforts
effort_mult_df <- crossing(effort_mult, effort_mult, effort_mult)
effort_mult_list <- map(seq(1:nrow(effort_mult_df)), function(x) as.numeric(effort_mult_df[x,]))

# Now run - each of these take a stupidly long time because it's about 8 million runs each
rbe_l <- map_df(effort_mult_list, RunModel, fleet_input = fleet_input_low, bio_input = bio_input, n_years = 50, fleet_names = fleet_names)
write_rds(rbe_l, file.path(gabon_project_dir, "data", "03-output", "model", "equilibrium_by_fleet_low.Rds"))
# rbe_h <- map_df(effort_mult_list, RunModel, fleet_input = fleet_input_high, bio_input = bio_input, n_years = 50, fleet_names = fleet_names)
# write_rds(rbe_h, file.path(gabon_project_dir, "data", "03-output", "model", "equilibrium_by_fleet_high.Rds"))

# Get best outcomes for each total utility
rbe_l_best_net <- rbe_l %>%
  mutate(run_id = rep(seq(1:(nrow(rbe_l)/3)), each = 3)) %>%
  mutate(tot_effort_mult = factor(tot_effort_multiplier)) %>%
  group_by(run_id) %>%
  mutate(utility_fishery = sum(utility)) %>%
  ungroup() %>%
  group_by(tot_effort_mult) %>%
  mutate(utility_mult_max = max(utility_fishery)) %>%
  dplyr::filter(utility_fishery == utility_mult_max) %>%
  ungroup() %>%
  arrange(tot_effort_multiplier) %>%
  dplyr::filter(tot_effort_multiplier <= 2)
  

# Create a total version
rbe_l_best_net_tot <- rbe_l_best_net %>%
  group_by(run_id, tot_effort_multiplier) %>%
  summarize_at(vars(contains("utility")), sum) %>%
  ungroup() %>%
  arrange(tot_effort_multiplier) %>%
  mutate(fleet = "ALL")

# Step 4: Equilibrium plots ----------------------------------------------------

### Plot 1 - Tradeoff curves showing results yielding maximum net utility for each level of effort

utility_tradeoff_plot_low <- rbe_l_best_net %>%
  dplyr::select(fleet, fleet_effort_multiplier, tot_effort_multiplier, contains("utility")) %>%
  ggplot()+
  # Layout
  geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+
  geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
  geom_point(aes(x = society_utility/1e6, y = industry_utility/1e6, size = fleet_effort_multiplier, color = utility/1e6))+
  # Theme
  theme_basic_html()+
  scale_x_continuous(limits = c(-20, 0))+
  scale_y_continuous(limits = c(-10, 10))+
  scale_color_gradientn(colours = hcl.colors(10, "Blue-Red", rev = T), 
                        breaks =c(-5, -10, -15, -20), limits = c(-20, 0))+
  facet_wrap(~fleet)+
  # Labs
  labs(x = "Utility to society (million US$)", 
       y = "Utility to industry (million US$)", 
       size = "Effort relative to BAU", 
       color = "Net utility (million US$)",
       subtitle = "Low")

utility_tradeoff_plot_total_low <- rbe_l_best_net_tot %>%
  dplyr::select(fleet, tot_effort_multiplier, contains("utility")) %>%
  ggplot()+
  # Layout
  geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+
  geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
  geom_point(aes(x = society_utility/1e6, y = industry_utility/1e6, size = tot_effort_multiplier, color = utility/1e6))+
  # Theme
  theme_basic_html()+
  scale_x_continuous(limits = c(-20, 0))+
  scale_y_continuous(limits = c(-10, 10))+
  scale_color_gradientn(colours = hcl.colors(10, "Blue-Red", rev = T), 
                        breaks =c(-5, -10, -15, -20), limits = c(-20, 0))+
  facet_wrap(~fleet)+
  # Labs
  labs(x = "Utility to society (million US$)", 
       y = "Utility to industry (million US$)", 
       size = "Effort relative to BAU", 
       color = "Net utility (million US$)")

# Combine plots
utility_tradeoff_plot_low_out <- cowplot::plot_grid(cowplot::plot_grid(utility_tradeoff_plot_low+theme(legend.position = "none"), 
                                                                       utility_tradeoff_plot_total_low+theme(legend.position = "none"), 
                                                                       nrow = 1, rel_widths = c(3,1), align = "h"),
                                            get_legend(utility_tradeoff_plot_low), ncol = 1, rel_heights = c(2,0.5))

# Save
save_plots(utility_tradeoff_plot_low_out,
           file.path(gabon_project_dir, "figures", "02-main", "02-by-fleet", "max_net_utility_tradeoff_plot_low.png"),
           width_in = 12,
           height_in = 6)


### Plot 2 - Show all society vs industry possibilities
utility_possibilities_low_plot <- rbe_l %>%
  dplyr::select(fleet, contains("utility")) %>%
  ggplot()+
  aes(x = society_utility/1e6, y = industry_utility/1e6)+
  # Layout
  geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+
  geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
  geom_bin2d(na.rm = T)+
  facet_wrap(~ fleet)+
  theme_basic_html()+
  scale_x_continuous(limits = c(-40, 0))+
  scale_y_continuous(limits = c(-45, 10))+
  # Labs
  labs(x = "Utility to society (million US$)", 
       y = "Utility to industry (million US$)", 
       fill = "Number of outcomes")

utility_possibilities_low_plot_tot <- rbe_l %>%
  mutate(run_id = rep(seq(1:(nrow(rbe_l)/3)), each = 3)) %>%
  mutate(fleet = "ALL") %>%
  group_by(fleet, run_id) %>%
  summarize_at(vars(contains("utility")), sum) %>%
  dplyr::select(fleet, contains("utility")) %>%
  ggplot()+
  aes(x = society_utility/1e6, y = industry_utility/1e6)+
  # Layout
  geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+
  geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
  geom_bin2d()+
  facet_wrap(~ fleet)+
  theme_basic_html()+
  scale_x_continuous(limits = c(-80, 0))+
  scale_y_continuous(limits = c(-45, 10))+
  # Labs
  labs(x = "Utility to society (million US$)", 
       y = "Utility to industry (million US$)", 
       fill = "Number of outcomes")

# Combine plots
utility_possibilities_low_plot_out <- cowplot::plot_grid(
  utility_possibilities_low_plot+theme(legend.position = "none"), 
  utility_possibilities_low_plot_tot+theme(legend.position = "none"), 
  nrow = 1, rel_widths = c(3,1), align = "h")

# Save
save_plots(utility_possibilities_low_plot_out,
           file.path(gabon_project_dir, "figures", "02-main", "02-by-fleet", "utility_possibilities_tradeoff_plot_low.png"),
           width_in = 12,
           height_in = 6)

# ### Utlity tradeoff (society vs. industry) - High estimate
# utility_tradeoff_plot_high <- rbe_h %>%
#   dplyr::select(c(effort_multiplier), contains("utility")) %>%
#   ggplot()+
#   # Layout
#   geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+
#   geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
#   geom_point(aes(x = society_utility/1e6, y = industry_utility/1e6, size = effort_mult, color = utility/1e6))+
#   # Current effort
#   geom_hline(yintercept = rbe_h$industry_utility[rbe_h$effort_multiplier == 1]/1e6, linetype = "dashed", color = "purple")+
#   geom_vline(xintercept = rbe_h$society_utility[rbe_h$effort_multiplier == 1]/1e6, linetype = "dashed", color = "purple")+
#   # Optimal values
#   annotate("point", x = unlist(rbe_h[which(rbe_h$society_utility == max(rbe_h$society_utility)), "society_utility"]/1e6),
#            y = unlist(rbe_h[which(rbe_h$society_utility == max(rbe_h$society_utility)), "industry_utility"]/1e6), shape = 17, size = 4)+
#   annotate("point", x = unlist(rbe_h[which(rbe_h$industry_utility == max(rbe_h$industry_utility)), "society_utility"]/1e6), 
#            y = unlist(rbe_h[which(rbe_h$industry_utility == max(rbe_h$industry_utility)), "industry_utility"]/1e6), shape = 18, size = 4)+
#   # Theme
#   theme_basic_html()+
#   scale_x_continuous(limits = c(-53, 0))+
#   scale_y_continuous(limits = c(-60, 10))+
#   scale_color_gradientn(colours = hcl.colors(10, "Blue-Red", rev = T), 
#     breaks =c(-25, -50, -75, -100, -125), limits = c(-125, 0))+
#   labs(x = "Utility to society (million US$)", 
#        y = "Utility to industry (million US$)", 
#        size = "Effort relative to BAU", 
#        color = "Net utility (million US$)",
#        subtitle = "High")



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

# Step 4: Utility as a function of effort (NPV) -------------------------------- 









