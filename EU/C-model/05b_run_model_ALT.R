### ----------------------------------------------------------------------------
### Run Model - Alternative Case
### Aggregate Fleet + Aggregate Stock
### ----------------------------------------------------------------------------

### ----------------------------------------------------------------------------
# Setup ------------------------------------------------------------------------
### ----------------------------------------------------------------------------

# Source helper script
source(here::here("common.R"))

# Source model functions
sapply(list.files(here::here("model-functions"), pattern = "*.R", full.names = T), source)

# Which bio input to use
bio_version <- "ALT"

# Directory to save figures
fig_dir <- file.path(eu_project_dir, "figures", "03-main", "aggregate-projections", "AUG-24", bio_version)

### ----------------------------------------------------------------------------
# Step 1: Load inputs ----------------------------------------------------------
### ----------------------------------------------------------------------------

# Load model inputs
load(file.path(eu_project_dir, "data", "02-processed", "model-inputs", "aggregate_model_input_best_AUG2024.Rdata"))

### ----------------------------------------------------------------------------
# Step 2: Run Model (BAU)  -----------------------------------------------------
### ----------------------------------------------------------------------------

# Run
results <- RunModel(effort_multiplier = 1, 
                    fleet_input = fleet_input, 
                    bio_input = bio_input, bio_version = bio_version,
                    start_year = 2021, end_year = 2050, 
                    return = "all", 
                    scc_low = scc_low, scc_high = scc_high, )

### ----------------------------------------------------------------------------
# Step 3: Utility as a function of effort (2050 value) -------------------------
### ----------------------------------------------------------------------------

# Get BAU sed carbon emissions
sed_co2_bau <- results$sed_co2_emitted

# Effort multiplier
effort_mult <- seq(0.01, 1, by = 0.01)

# Loop over effort multiplier
rbe <- map_df(effort_mult, RunModel, 
              fleet_input = fleet_input, 
              bio_input = bio_input, bio_version = bio_version,
              start_year = 2021, end_year = 2050, 
              return = "last", bau_sed_co2_emitted = sed_co2_bau, 
              scc_low = scc_low, scc_high = scc_high)

### Projection plots (BAU) -----------------------------------------------------
# All variables as a function of effort
all_plots <- ProjectionPlots(dat = rbe,
                             x_var = "tot_effort_multiplier", 
                             x_lab = "Effort relative to BAU", 
                             y_lab = "Value (billion US$)", y_conversion = 1e9, 
                             width_in = 7.5, height_in = 8.5, 
                             save_path = file.path(fig_dir, "all_variables_as_function_of_effort_30_years.png"))

### Net benefit tradeoff plots (public vs. private) ----------------------------
# Plot data
p_dat <- rbe %>%
  dplyr::select(any_of(c("tot_effort_multiplier", "private_net_benefits", "public_net_benefits_low", "public_net_benefits_high",
                         "net_benefits_low", "net_benefits_high"))) |>
  mutate_at(vars(-tot_effort_multiplier), ~./1e9) |>
  gather("SCC", "value", c("public_net_benefits_low", "public_net_benefits_high", "net_benefits_low", "net_benefits_high")) |>
  mutate(variable = case_when(grepl("low", SCC) ~ str_replace(SCC, "_low", ""), 
                              grepl("high", SCC) ~ str_replace(SCC, "_high", "")),
         SCC = case_when(grepl("low", SCC) ~ "Low SCC", 
                         grepl("high", SCC) ~ "High SCC")) |>
  pivot_wider(names_from = variable, values_from = value) |>
  relocate(SCC, .after = tot_effort_multiplier) |>
  arrange(desc(tot_effort_multiplier), SCC)

# Where do the maximums occure? 
p_dat |> group_by(SCC) |> dplyr::filter(private_net_benefits == max(private_net_benefits)) # Current effort
p_dat |> group_by(SCC) |> dplyr::filter(public_net_benefits == max(public_net_benefits)) # 0.01 for both scenarios
p_dat |> group_by(SCC) |> dplyr::filter(net_benefits == max(net_benefits)) # 0.59 for high SCC, 0.01 for high SCC

# Plot - Public vs. Private benefits as a function of effort (absolute) --------
p_abs <- p_dat %>%
  ggplot()+
  geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+   
  geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
  scale_color_gradient2(mid = "grey", low = "red", high = "blue", midpoint = 0)+
  geom_point(aes_string(x = "public_net_benefits", y = "private_net_benefits", size = "tot_effort_multiplier", color = "net_benefits"))+
  theme_basic_html()+                                                          
  labs(x = "Public net benefits\n(billion USD)", 
       y = "Private net benefits\n(billion USD)",
       color = "Net benefits\n(billion USD)")+
  guides(size = "none")+
  facet_wrap(~SCC, ncol = 2, scales = "free_x")

ggsave(file.path(fig_dir, "private_vs_public_benefits_as_function_of_effort_2050_absolute.png"), 
       width = 8, height = 4.5)

# Plot - Public vs. Private benefits as a function of effort (rel BAU) ---------
p_rel <- p_dat %>%
  mutate_at(vars(public_net_benefits, private_net_benefits, net_benefits), 
            ~((. - .[tot_effort_multiplier == 1])/abs(.[tot_effort_multiplier == 1]))) |>
  ggplot()+
  geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+   
  geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
  geom_point(aes_string(x = "public_net_benefits", y = "private_net_benefits", size = "tot_effort_multiplier", color = "net_benefits"))+
  theme_basic_html()+                                                          
  scale_x_continuous(labels = scales::percent)+
  scale_y_continuous(labels = scales::percent)+
  scale_color_gradient2(mid = "grey", low = "red", high = "blue", midpoint = 0, labels = scales::percent)+
  labs(x = "Public net benefits\n(% change relative to BAU)", 
       y = "Private net benefits\n(% change relative to BAU)",
       color = "Net benefits\n(% change relative to BAU)")+
  guides(size = "none")+
  facet_wrap(~SCC, ncol = 2, scales = "free_x")

ggsave(file.path(fig_dir, "private_vs_public_benefits_as_function_of_effort_2050_percent_change.png"), 
       width = 8, height = 4.5) 

### Net benefits vs effort plots (public vs. private) --------------------------
p_simple <- p_dat %>%
  mutate_at(vars(public_net_benefits, private_net_benefits, net_benefits), 
            ~((. - .[tot_effort_multiplier == 1])/abs(.[tot_effort_multiplier == 1]))) |>
  gather("variable", "percent_change", c(public_net_benefits, private_net_benefits, net_benefits)) |>
  mutate(panel = case_when(variable == "public_net_benefits" ~ "Public", 
                           variable == "private_net_benefits" ~ "Private",
                           variable == "net_benefits" ~ "Net")) |>
  mutate(panel = factor(panel, levels = c("Private", "Public", "Net"))) |>
  mutate(SCC = ifelse(variable == "private_net_benefits", "Both", SCC)) |>
  ggplot()+
  geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+   
  geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1) +
  geom_line(aes(x = 1-tot_effort_multiplier, y = percent_change, color = panel, lty = SCC, group = SCC), size = 1)+ 
  theme_basic_html()+
  scale_y_continuous(labels = scales::percent)+
  scale_color_manual(values = c("Private" = "#643B9F", "Public" = "#09857A", "Net" = "black"))+
  facet_grid(~ panel, scales = "free_y")+
  labs(x = "Decrease in effort relative to BAU", 
       y = "Percent change",
       lty = "SCC")+
  guides(color = "none")

ggsave(file.path(fig_dir, "private_vs_public_benefits_as_function_of_effort_2050_percent_change_simple.png"), 
       width = 8, height = 4) 

### Absolute net benefits vs effort plots (public vs. private) --------------------------
p_simple_abs <- p_dat %>%
  gather("variable", "percent_change", c(public_net_benefits, private_net_benefits, net_benefits)) |>
  mutate(panel = case_when(variable == "public_net_benefits" ~ "Public", 
                           variable == "private_net_benefits" ~ "Private",
                           variable == "net_benefits" ~ "Net")) |>
  mutate(panel = factor(panel, levels = c("Private", "Public", "Net"))) |>
  mutate(SCC = ifelse(variable == "private_net_benefits", "Both", SCC)) |>
  ggplot()+
  geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+   
  geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1) +
  geom_line(aes(x = 1-tot_effort_multiplier, y = percent_change, color = panel, lty = SCC, group = SCC), size = 1)+ 
  theme_basic_html()+
  scale_color_manual(values = c("Private" = "#643B9F", "Public" = "#09857A", "Net" = "black"))+
  facet_grid(~ panel, scales = "free_y")+
  labs(x = "Decrease in effort relative to BAU", 
       y = "Net benefits (billion USD)",
       lty = "SCC")+
  guides(color = "none")

ggsave(file.path(fig_dir, "private_vs_public_benefits_as_function_of_effort_2050_absolute_simple.png"), 
       width = 8, height = 4) 

### ----------------------------------------------------------------------------
# Step 4: Utility as a function of effort (NPV, 10 year) ------------------------
### ----------------------------------------------------------------------------

# Loop over effort multiplier
rbe_npv <- map_df(effort_mult, RunModel, fleet_input = fleet_input, 
                  bio_input = bio_input, bio_version = bio_version,
                  start_year = 2021, end_year = 2030, return = "npv", 
                  bau_sed_co2_emitted = sed_co2_bau, 
                  scc_low = scc_low, scc_high = scc_high)

### Net benefit tradeoff plots (public vs. private) ----------------------------
# Plot data
p_dat_npv <- rbe_npv %>%
  dplyr::select(any_of(c("tot_effort_multiplier", "private_net_benefits", "public_net_benefits_low", "public_net_benefits_high",
                         "net_benefits_low", "net_benefits_high"))) |>
  mutate_at(vars(-tot_effort_multiplier), ~./1e9) |>
  gather("SCC", "value", c("public_net_benefits_low", "public_net_benefits_high", "net_benefits_low", "net_benefits_high")) |>
  mutate(variable = case_when(grepl("low", SCC) ~ str_replace(SCC, "_low", ""), 
                              grepl("high", SCC) ~ str_replace(SCC, "_high", "")),
         SCC = case_when(grepl("low", SCC) ~ "Low SCC", 
                         grepl("high", SCC) ~ "High SCC")) |>
  pivot_wider(names_from = variable, values_from = value) |>
  relocate(SCC, .after = tot_effort_multiplier) |>
  arrange(desc(tot_effort_multiplier), SCC)

# Where do the maximums occure? 
p_dat_npv |> group_by(SCC) |> dplyr::filter(private_net_benefits == max(private_net_benefits)) # Current effort
p_dat_npv |> group_by(SCC) |> dplyr::filter(public_net_benefits == max(public_net_benefits)) # 0.01 for both scenarios
p_dat_npv |> group_by(SCC) |> dplyr::filter(net_benefits == max(net_benefits)) # 0.05 for low SCC, 0.01 for high SCC

# Plot - Public vs. Private benefits as a function of effort (absolute) --------
p_abs_npv <- p_dat_npv %>%
  ggplot()+
  geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+   
  geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
  geom_point(aes_string(x = "public_net_benefits", y = "private_net_benefits", size = "tot_effort_multiplier", color = "net_benefits"))+
  scale_color_gradient2(mid = "grey", low = "red", high = "blue", midpoint = 0)+
  theme_basic_html()+                                                          
  labs(x = "Public net benefits\n(billion USD)", 
       y = "Private net benefits\n(billion USD)",
       color = "Net benefits\n(billion USD)")+
  guides(size = "none")+
  facet_wrap(~SCC, ncol = 2, scales = "free_x")

ggsave(file.path(fig_dir, "private_vs_public_benefits_as_function_of_effort_10_year_npv_absolute.png"), 
       width = 8, height = 4.5)

# Plot - Public vs. Private benefits as a function of effort (rel BAU) ---------
p_rel_npv <- p_dat_npv %>%
  mutate_at(vars(public_net_benefits, private_net_benefits, net_benefits), 
            ~((. - .[tot_effort_multiplier == 1])/abs(.[tot_effort_multiplier == 1]))) |>
  ggplot()+
  geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+   
  geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
  geom_point(aes_string(x = "public_net_benefits", y = "private_net_benefits", size = "tot_effort_multiplier", color = "net_benefits"))+
  theme_basic_html()+                                                          
  scale_x_continuous(labels = scales::percent)+
  scale_y_continuous(labels = scales::percent)+
  scale_color_gradient2(mid = "grey", low = "red", high = "blue", midpoint = 0, labels = scales::percent)+
  labs(x = "Public net benefits\n(% change relative to BAU)", 
       y = "Private net benefits\n(% change relative to BAU)",
       color = "Net benefits\n(% change relative to BAU)")+
  guides(size = "none")+
  facet_wrap(~SCC, ncol = 2, scales = "free_x")

ggsave(file.path(fig_dir, "private_vs_public_benefits_as_function_of_effort_10_year_npv_percent_change.png"), 
       width = 8, height = 4.5) 

### Net benefits vs effort plots (public vs. private) --------------------------
p_simple_npv <- p_dat_npv %>%
  mutate_at(vars(public_net_benefits, private_net_benefits, net_benefits), 
            ~((. - .[tot_effort_multiplier == 1])/abs(.[tot_effort_multiplier == 1]))) |>
  gather("variable", "percent_change", c(public_net_benefits, private_net_benefits, net_benefits)) |>
  mutate(panel = case_when(variable == "public_net_benefits" ~ "Public", 
                           variable == "private_net_benefits" ~ "Private",
                           variable == "net_benefits" ~ "Net")) |>
  mutate(panel = factor(panel, levels = c("Private", "Public", "Net"))) |>
  mutate(SCC = ifelse(variable == "private_net_benefits", "Both", SCC)) |>
  ggplot()+
  geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+   
  geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1) +
  geom_line(aes(x = 1- tot_effort_multiplier, y = percent_change, color = panel, lty = SCC, group = SCC), size = 1)+ 
  theme_basic_html()+
  scale_y_continuous(labels = scales::percent)+
  scale_x_continuous(labels = scales::percent)+
  scale_color_manual(values = c("Private" = "#643B9F", "Public" = "#09857A", "Net" = "black"))+
  facet_grid(~ panel, scales = "free_y")+
  labs(x = "Decrease in effort relative to BAU (%)", 
       y = "Percent change",
       lty = "SCC")+
  guides(color = "none")

ggsave(file.path(fig_dir, "private_vs_public_benefits_as_function_of_effort_10_year_npv_percent_change_simple.png"), 
       width = 8, height = 4) 

### Absolute net benefits vs effort plots (public vs. private) --------------------------
p_simple_abs <- p_dat_npv %>%
  gather("variable", "percent_change", c(public_net_benefits, private_net_benefits, net_benefits)) |>
  mutate(panel = case_when(variable == "public_net_benefits" ~ "Public", 
                           variable == "private_net_benefits" ~ "Private",
                           variable == "net_benefits" ~ "Net")) |>
  mutate(panel = factor(panel, levels = c("Private", "Public", "Net"))) |>
  mutate(SCC = ifelse(variable == "private_net_benefits", "Both", SCC)) |>
  ggplot()+
  geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+   
  geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1) +
  geom_line(aes(x = 1-tot_effort_multiplier, y = percent_change, color = panel, lty = SCC, group = SCC), size = 1)+ 
  theme_basic_html()+
  scale_color_manual(values = c("Private" = "#643B9F", "Public" = "#09857A", "Net" = "black"))+
  scale_x_continuous(labels = scales::percent)+
  facet_grid(~ panel, scales = "free_y")+
  labs(x = "Decrease in effort (%)", 
       y = "Net benefits (billion USD)",
       lty = "SCC")+
  guides(color = "none")

ggsave(file.path(fig_dir, "private_vs_public_benefits_as_function_of_effort_10_year_npv_absolute_simple.png"), 
       width = 8, height = 4) 
# 
# ### Plots ----------------------------------------------------------------------
# 
# ### Utility tradeoff (society total vs. industry) ---
# # Low estimate
# x_lim_s_v_i_low_npv <- c(floor(min(rbe_l_npv$public_net_benefits))/1e9, max(ceiling(max(rbe_l_npv$public_net_benefits))/1e9, 0))
# y_lim_s_v_i_low_npv <- c(min(floor(min(rbe_l_npv$private_net_benefits))/1e9, 0), ceiling(max(rbe_l_npv$private_net_benefits))/1e9)
# color_lim_s_v_i_low <- c(floor(min(rbe_l_npv$net_benefits))/1e9, ceiling(max(rbe_l_npv$net_benefits))/1e9)
# 
# utility_tradeoff_plot_s_v_i_low_npv <- TradeoffPlot(dat = rbe_l_npv, var_conversion = 1e9,
#                                                     x_var = "public_net_benefits", x_lim = x_lim_s_v_i_low_npv,
#                                                     x_lab = "Public net benefits (billion US$)",
#                                                     y_var = "private_net_benefits", y_lim = y_lim_s_v_i_low_npv,
#                                                     y_lab = "Private net benefits (billion US$)",
#                                                     size_var = "tot_effort_multiplier", size_lim = c(0, 2),
#                                                     size_lab = "Effort relative to BAU",
#                                                     color_var = "net_benefits", color_lim = color_lim_s_v_i_low,
#                                                     color_lab = "Net benefits (billion US$)",
#                                                     subtitle = "Low SCC (10 year NPV)", width_in = 6, height_in = 5, show_best = T,
#                                                     save_path = file.path(fig_dir, "net_benefits_tradeoff_plot_public_vs_private_low_npv.png"))
# 
# utility_tradeoff_plot_s_v_i_low_npv
