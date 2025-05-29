### ----------------------------------------------------------------------------
### Run Model - Reference Case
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
bio_version <- "REF"

# Directory to save figures
fig_dir <- file.path(eu_project_dir, "figures", results_version, "05-projections")

### ----------------------------------------------------------------------------
# Step 1: Load inputs ----------------------------------------------------------
### ----------------------------------------------------------------------------

# Load model inputs
load(file.path(eu_project_dir, "data", results_version, "aggregate_model_input_best.Rdata"))

### ----------------------------------------------------------------------------
# Step 2: Run Model (BAU)  -----------------------------------------------------
### ----------------------------------------------------------------------------

# Run
results <- RunModel(effort_multiplier = 1, 
                    fleet_input = fleet_input, 
                    bio_input = bio_input, bio_version = bio_version,
                    start_year = 2021, end_year = 2050, 
                    return = "all", 
                    scc_low = scc_low, scc_high = scc_high)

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
                             y_lab = "Value (billion EUR)", y_conversion = 1e9, 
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
p_dat |> group_by(SCC) |> dplyr::filter(private_net_benefits == max(private_net_benefits)) # Previously: 0.92; Then: 0.95; Now: 0.88
p_dat |> group_by(SCC) |> dplyr::filter(public_net_benefits == max(public_net_benefits)) # Previously: 0.28 low SCC, 0.01 high SCC; Then: 0.22 low SCC, 0.01 high SCC; Now: 0.01 for both
p_dat |> group_by(SCC) |> dplyr::filter(net_benefits == max(net_benefits)) # Previously: 0.65 low SCC, 0.01 for high SCC; Then: 0.66 low SCC, 0.01 high SCC; Now 0.35 low SCC, 0.01 high SCC. 

# Plot - Public vs. Private benefits as a function of effort (absolute) --------
p_abs <- p_dat %>%
  ggplot()+
  geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+   
  geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
  scale_color_gradient2(mid = "grey", low = "red", high = "blue", midpoint = 0)+
  geom_point(aes_string(x = "public_net_benefits", y = "private_net_benefits", size = "tot_effort_multiplier", color = "net_benefits"))+
  theme_basic_html()+                                                          
  labs(x = "Public net benefits\n(billion EUR)", 
       y = "Private net benefits\n(billion EUR)",
       color = "Net benefits\n(billion EUR)")+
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
  scale_x_continuous(labels = scales::percent)+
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
  scale_x_continuous(labels = scales::percent)+
  facet_grid(~ panel, scales = "free_y")+
  labs(x = "Decrease in effort relative to BAU", 
       y = "Net benefits (billion EUR)",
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
p_dat_npv |> group_by(SCC) |> dplyr::filter(private_net_benefits == max(private_net_benefits)) # Previously: Current effort; Now: 0.86
p_dat_npv |> group_by(SCC) |> dplyr::filter(public_net_benefits == max(public_net_benefits)) # Previously: 0.04 low, 0.01 high; Now: 0.01 for both
p_dat_npv |> group_by(SCC) |> dplyr::filter(net_benefits == max(net_benefits)) # Previously: 0.72 for low SCC, 0.01 for high SCC; Now: 0.45 for low SCC, 0.01 for high SCC

# Plot - Public vs. Private benefits as a function of effort (absolute) --------
p_abs_npv <- p_dat_npv %>%
  ggplot()+
  geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+   
  geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
  geom_point(aes_string(x = "public_net_benefits", y = "private_net_benefits", size = "tot_effort_multiplier", color = "net_benefits"))+
  scale_color_gradient2(mid = "grey", low = "red", high = "blue", midpoint = 0)+
  theme_basic_html()+                                                          
  labs(x = "Public net benefits\n(billion EUR)", 
       y = "Private net benefits\n(billion EUR)",
       color = "Net benefits\n(billion EUR)")+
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
  labs(x = "Decrease in effort relative to BAU", 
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
  labs(x = "Decrease in effort relative to BAU", 
       y = "Net benefits (billion EUR)",
       lty = "SCC")+
  guides(color = "none")

ggsave(file.path(fig_dir, "private_vs_public_benefits_as_function_of_effort_10_year_npv_absolute_simple.png"), 
       width = 8, height = 4) 

### ----------------------------------------------------------------------------
# Step 5: Main text plot ------------------------
### ----------------------------------------------------------------------------
# 
# load(file.path(eu_project_dir, "figures", "03-main", "utility", "final", "utility_combo_plot_avg_all_years.Rdata"))
# 
# fig1 <- cowplot::plot_grid(year_benefits_plot_v2,
#                            p_simple,
#                            ncol = 1,
#                            rel_heights = c(1, 0.6),
#                            labels = c("", "D"),
#                            label_fontface = "plain")
# 
# ggsave(file.path(eu_project_dir, "figures", "03-main", "paper", "fig1.png"), 
#        width = 9, height = 9) 
#   
  

