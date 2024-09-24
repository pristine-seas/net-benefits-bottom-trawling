### ----------------------------------------------------------------------------
### Parameter Sensitivity Analysis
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
# Step 2: Run results ----------------------------------------------------------
### ----------------------------------------------------------------------------

# Run
results <- RunModel(effort_multiplier = 1, 
                    fleet_input = fleet_input, 
                    bio_input = bio_input, bio_version = bio_version,
                    start_year = 2021, end_year = 2050, 
                    return = "last", 
                    scc_low = scc_low, scc_high = scc_high)

### ----------------------------------------------------------------------------
# Step 3: Define parameter sensitivity -----------------------------------------
### ----------------------------------------------------------------------------
set.seed(345)

# BvK
BvK_alt <- seq(0.05, 0.95, length.out = 100)

# r
r_min <- min(bio_input$r_ALT, bio_input$r)
r_max <- max(bio_input$r_ALT, bio_input$r)
r_alt = seq(0.1, 0.5, length.out = 100)

# # K
# K_min <- min(bio_input$K_ALT, bio_input$K)
# K_max <- max(bio_input$K_ALT, bio_input$K)
# K_alt = runif(50, K_min*0.75, K_max*1.25)

### ----------------------------------------------------------------------------
# Step 3: Look at effect of r and B/K  -----------------------------------------
### ----------------------------------------------------------------------------

# 10,000 combos
range_df <- expand.grid(effort_multiplier = 1,
                        r_alt = r_alt,
                        BvK_alt = BvK_alt)

# Get results
range <- pmap_df(list(effort_multiplier = range_df$effort_multiplier,
                      r_alt = range_df$r_alt,
                      BvK_alt = range_df$BvK_alt),
                   RunModel,
                   fleet_input = fleet_input, 
                   bio_input = bio_input, bio_version = bio_version,
                   start_year = 2021, end_year = 2050, 
                   return = "last", 
                   scc_low = scc_low, scc_high = scc_high, 
                   bio_param_sensitivity = T)

# Wrangle reference values
ref_values <- results |>
  dplyr::select(private_net_benefits, public_net_benefits_low, public_net_benefits_high, net_benefits_low, net_benefits_high) |>
  gather("variable", "value") |>
  mutate(SCC = case_when(grepl("low", variable) ~ "Low SCC",
                         grepl("high", variable) ~ "High SCC",
                         T ~ "Both"),
         variable = case_when(grepl("low", variable) ~ str_replace(variable, "_low", ""),
                              grepl("high", variable) ~ str_replace(variable, "_high", ""),
                              T ~ variable)) |>
  rename(ref = value)

# Join back to sensitivity results
range_p_dat <- range |>
  dplyr::select(tot_effort_multiplier, r, BvK_start, 
                private_net_benefits, public_net_benefits_low, public_net_benefits_high, net_benefits_low, net_benefits_high) |>
  gather("variable", "value", -c(tot_effort_multiplier, r, BvK_start)) |>
  mutate(SCC = case_when(grepl("low", variable) ~ "Low SCC",
                         grepl("high", variable) ~ "High SCC",
                         T ~ "Both"),
         variable = case_when(grepl("low", variable) ~ str_replace(variable, "_low", ""),
                              grepl("high", variable) ~ str_replace(variable, "_high", ""),
                              T ~ variable)) |>
  left_join(ref_values, by = c("SCC", "variable")) |>
  mutate(value_rel_diff = abs(value - ref)/max(abs(value), abs(ref)),
         value_p_change = (value - ref)/abs(ref)) |>
  mutate(panel = case_when(variable == "private_net_benefits" ~ "Private",
                           variable == "public_net_benefits" ~ "Public",
                           variable == "net_benefits" ~ "Net"),
         panel = factor(panel, levels = c("Private", "Public", "Net")))

best_outcomes <- range_p_dat |>
  group_by(variable, SCC) |>
  dplyr::filter(value == max(value))

### Plot #1 - Absolute values --------------------------------------------------
range_plot_low_SCC <- range_p_dat |>
  dplyr::filter(SCC %in% c("Both", "Low SCC")) |>
  ggplot()+
  geom_raster(aes(x = r, y = BvK_start, fill = value/1e9))+
  scale_x_continuous(limits = c(0.05, 0.58), expand = c(0,0))+
  scale_y_continuous(limits = c(0.04, 1), expand = c(0,0))+
  scale_fill_gradient2(mid = "grey", low="red", high="blue", limits = c(-35, 15)) +
  ggthemes::theme_fivethirtyeight()+
  annotate("point", x = bio_input$r, y = (bio_input$B0/bio_input$K), shape = 0, size= 3)+
  geom_point(data = best_outcomes |> dplyr::filter(SCC %in% c("Both", "Low SCC")), aes(x = r, y = BvK_start), color = "green4", shape = 1, size = 3)+
  labs(x = "Growth rate (r)", y = "B/K", subtitle = "Low SCC", fill = "Benefits (billion USD)")+
  facet_wrap(~panel)+
  theme(axis.title = element_text(),
        rect = element_rect(fill = NA))

range_plot_high_SCC <- range_p_dat |>
  dplyr::filter(SCC %in% c("Both", "High SCC")) |>
  ggplot()+
  geom_raster(aes(x = r, y = BvK_start, fill = value/1e9))+
  scale_x_continuous(limits = c(0.05, 0.58), expand = c(0,0))+
  scale_y_continuous(limits = c(0.04, 1), expand = c(0,0))+
  scale_fill_gradient2(mid = "grey", low="red", high="blue", limits = c(-35, 15)) +
  ggthemes::theme_fivethirtyeight()+
  annotate("point", x = bio_input$r, y = (bio_input$B0/bio_input$K), shape = 0, size= 3)+
  geom_point(data = best_outcomes |> dplyr::filter(SCC %in% c("Both", "High SCC")), aes(x = r, y = BvK_start), color = "green4", shape = 1, size = 3)+
  labs(x = "Growth rate (r)", y = "B/K", subtitle = "High SCC", fill = "Benefits (billion USD)")+
  facet_wrap(~panel)+
  theme(axis.title = element_text(),
        rect = element_rect(fill = NA))

range_plot <- (range_plot_low_SCC /
  range_plot_high_SCC) /
  guide_area() +
  plot_layout(guides = "collect", axes = "collect")

ggsave(file.path(fig_dir, "parameter_sensitivity_r_BvK_2050_absolute.png"), 
       width = 8, height = 8)

### Plot #2- Relative values --------------------------------------------------
range_plot_low_SCC_p <- range_p_dat |>
  dplyr::filter(SCC %in% c("Both", "Low SCC")) |>
  ggplot()+
  geom_raster(aes(x = r, y = BvK_start, fill = value_p_change))+
  scale_x_continuous(limits = c(0.05, 0.58), expand = c(0,0))+
  scale_y_continuous(limits = c(0.04, 1), expand = c(0,0))+
  scale_fill_gradient2(mid = "grey", low="red", high="blue", labels = percent, limits = c(-4.2, 4),
                       breaks = c(-4, 0, 4)) +
  ggthemes::theme_fivethirtyeight()+
  annotate("point", x = bio_input$r, y = (bio_input$B0/bio_input$K), shape = 0, size= 3)+
  # geom_point(data = best_outcomes |> dplyr::filter(SCC %in% c("Both", "Low SCC")), aes(x = r, y = BvK_start), color = "green4", shape = 1, size = 3)+
  labs(x = "Growth rate (r)", y = "B/K", subtitle = "Low SCC", fill = "Percent change in benefits")+
  facet_wrap(~panel)+
  theme(axis.title = element_text(),
        rect = element_rect(fill = NA))

range_plot_high_SCC_p <- range_p_dat |>
  dplyr::filter(SCC %in% c("Both", "High SCC")) |>
  ggplot()+
  geom_raster(aes(x = r, y = BvK_start, fill = value_p_change))+
  scale_x_continuous(limits = c(0.05, 0.58), expand = c(0,0))+
  scale_y_continuous(limits = c(0.04, 1), expand = c(0,0))+
  scale_fill_gradient2(mid = "grey", low="red", high="blue", labels = percent, limits = c(-4.2, 4),
                       breaks = c(-4, 0, 4)) +
  ggthemes::theme_fivethirtyeight()+
  annotate("point", x = bio_input$r, y = (bio_input$B0/bio_input$K), shape = 0, size= 3)+
  # geom_point(data = best_outcomes |> dplyr::filter(SCC %in% c("Both", "High SCC")), aes(x = r, y = BvK_start), color = "green4", shape = 1, size = 3)+
  labs(x = "Growth rate (r)", y = "B/K", subtitle = "High SCC", fill = "Percent change in benefits")+
  facet_wrap(~panel)+
  theme(axis.title = element_text(),
        rect = element_rect(fill = NA))

range_plot <- (range_plot_low_SCC_p /
                 range_plot_high_SCC_p) /
  guide_area() +
  plot_layout(guides = "collect", axes = "collect")

ggsave(file.path(fig_dir, "parameter_sensitivity_r_BvK_2050_percent.png"), 
       width = 8, height = 8)
