
### Tradeoff plot --------------------------------------------------------------
# This plot creaets the tradeoff curves between different model outputs
TradeoffPlot <- function(dat, var_conversion = 1e9, 
                         x_var = "public_net_benefits", y_var = "private_net_benefits", 
                         size_var = "tot_effort_multiplier", color_var = "net_benefits", 
                         x_lim = c(-2,0), y_lim = c(-4,1), size_lim = c(0,2), color_lim = c(-2,2), 
                         x_lab = "Public net benefit (billion US$)", 
                         y_lab = "Private net benefit (billion US$)", 
                         size_lab = "Effort relative to BAU", 
                         color_lab = "Net benefit (billion US$)", subtitle = "", width_in = 6, height_in = 6, 
                         show_best = T,
                         mult_SCC = T,
                         save_path){
  
  if(mult_SCC){
    
  # Plot data
  p_dat <- dat %>%
    dplyr::select(any_of(contains(c(size_var, x_var, y_var, color_var)))) |>
    dplyr::select(-contains("credits")) |>
    mutate_at(vars(-size_var), ~./var_conversion) |>
    gather("variable", "value", c(contains("low"), contains("high"))) |>
    mutate(SCC = case_when(grepl("low", variable) ~ "low", 
                           grepl("high", variable) ~ "high"),
           variable = case_when(grepl("low", variable) ~ str_replace(variable, "_low", ""), 
                                grepl("high", variable) ~ str_replace(variable, "_high", ""))) |>
    arrange(SCC, size_var)
  
  curr_x <- p_dat 
  # Get current values
  curr <- p_dat %>%
    dplyr::filter(get(size_var) == 1) %>%
    dplyr::select(x = any_of(contains(x_var)), y = any_of(contains(y_var)))
  
  browser()
  
  }
  
  if(show_best){ 
    # Get best values
    best_x <- p_dat %>%
      dplyr::filter(get(x_var) == max(get(x_var))) %>%
      dplyr::select(x = any_of(x_var), y = any_of(y_var))
  
    best_y <- p_dat %>%
      dplyr::filter(get(y_var) == max(get(y_var))) %>%
      dplyr::select(x = any_of(x_var), y = any_of(y_var))
  
    best_color <- p_dat %>%
      dplyr::filter(get(color_var) == max(get(color_var))) %>%
      dplyr::select(x = any_of(x_var), y = any_of(y_var))
  }
  
  # Plot
  p <- p_dat %>%
    dplyr::select(any_of(c(x_var, y_var, size_var, color_var))) %>%
    ggplot()+
    
    # 0 Lines
    geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+   
    geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
    
    # All values
    geom_point(aes_string(x = x_var, y = y_var, size = size_var, color = color_var))+  # All effort
    
    # # BAU values
    # geom_hline(yintercept = curr$y, linetype = "dashed", color = "cyan4")+
    # geom_vline(xintercept = curr$x, linetype = "dashed", color = "cyan4")+ 
    
    # Theme
    theme_basic_html()+                                                          
    scale_x_continuous(limits = x_lim)+
    scale_y_continuous(limits = y_lim)+
    scale_color_gradient2(limits = color_lim, mid = "grey", low = "red", high = "blue")+

    # Labs
    labs(x = x_lab, 
         y = y_lab, 
         color = color_lab,
         subtitle = subtitle)+
    guides(size = "none")
  
  if(show_best){
    p <- p + 
    # Optimal values (diamond is y best, triangle is x best, square is color best)
    annotate("point", x = best_x$x, y = best_x$y, shape = 17, size = 4)+ # triangle
      annotate("point", x = best_y$x, y = best_y$y, shape = 18, size = 4)+ # diamond
      annotate("point", x = best_color$x, y = best_color$y, shape = 0, size = 4) # square
  }
  
  
  # Save
  save_plots(p,
             save_path,
             width_in = width_in,
             height_in = height_in)
  
  return(p)
}

# This plot creaets the tradeoff curves between different model outputs
TradeoffPlotQuad <- function(dat, var_conversion = 1e9, vars_to_convert = c("global_utility", "industry_utility"), 
                             x_var = "global_utility", y_var = "industry_utility", 
                             size_var = "tot_effort_multiplier", color_var = "food_provided",
                             x_lim = c(-2, 0), y_lim = c(-4, 1), size_lim = c(0, 2), color_lim = c(-2, 2),
                             x_lab = "Public benefit (billion US$)", y_lab = "Industry benefit (billion US$)", size_lab = "Effort relative to BAU",
                             color_lab = "Net benefit (billion US$)", subtitle = "Low", width_in = 6, height_in = 6, show_best = T,
                             save_path){
  
  # Plot data
  p_dat <- dat %>%
    mutate_at(vars(any_of(c(x_var, y_var, color_var))), ~./var_conversion)
  
  # Get current values
  curr <- p_dat %>%
    dplyr::filter(get(size_var) == 1) %>%
    dplyr::select(x = any_of(x_var), y = any_of(y_var))
  
  if(show_best){ 
    # Get best values
    best_x <- p_dat %>%
      dplyr::filter(get(x_var) == max(get(x_var))) %>%
      dplyr::select(x = any_of(x_var), y = any_of(y_var))
    
    best_y <- p_dat %>%
      dplyr::filter(get(y_var) == max(get(y_var))) %>%
      dplyr::select(x = any_of(x_var), y = any_of(y_var))
    
    best_color <- p_dat %>%
      dplyr::filter(get(color_var) == max(get(color_var))) %>%
      dplyr::select(x = any_of(x_var), y = any_of(y_var))
  }
  
  # Plot
  p <- p_dat %>%
    dplyr::select(any_of(c(x_var, y_var, size_var, color_var))) %>%
    ggplot()+
    
    # 0 Lines
    geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+   
    geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
    
    # All values
    geom_point(aes_string(x = x_var, y = y_var, size = size_var, color = color_var))+  # All effort
    
    # BAU values
    #geom_hline(yintercept = curr$y, linetype = "dashed", color = "cyan4")+
    #geom_vline(xintercept = curr$x, linetype = "dashed", color = "cyan4")+ 
    
    # Theme
    theme_basic_html()+                                                          
    scale_x_continuous(limits = x_lim)+
    scale_y_continuous(limits = y_lim)+
    scale_color_gradient2(limits = color_lim, mid = "grey", low = "red", high = "blue")+
    
    # Labs
    labs(x = x_lab, 
         y = y_lab, 
         color = color_lab,
         subtitle = subtitle)+
    guides(size = "none")
  
  if(show_best){
    p <- p + 
      # Optimal values (diamond is y best, triangle is x best, square is color best)
      annotate("point", x = best_x$x, y = best_x$y, shape = 17, size = 4)+ # triangle
      annotate("point", x = best_y$x, y = best_y$y, shape = 18, size = 4)+ # diamond
      annotate("point", x = best_color$x, y = best_color$y, shape = 0, size = 4) # square
  }
  
  
  # Save
  save_plots(p,
             save_path,
             width_in = width_in,
             height_in = height_in)
  
  return(p)
}

### Relative plot --------------------------------------------------------------
# This plot creaets the tradeoff curves between different model outputs
RelativePlot <- function(dat, 
                         x_var = "effort", y_var = "percent_change", lty_var = "credits", vline_intercept = 0,
                         color_var = "panel", color_values = NA, group_var = "variable", facet_var = "panel", n_col = 1,
                         x_lab = "Effort relative to BAU", y_lab = "Percent change", lty_lab = "Credits?",
                         subtitle = "Low SCC", width_in = 6, height_in = 8, 
                         box_green_xmax = NA, box_yellow_xmax = NA, box_orange_xmax = NA,
                         save_path){
  
  # Plot data
  p_dat <- dat 
  
  # Plot
  p <- p_dat %>%
    ggplot()+
    
    # 0 Lines
    geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+   
    geom_vline(xintercept = vline_intercept, linetype = "solid", color = "grey", size = 1)
  
  if(!is.na(box_orange_xmax)){
    p <- p +
      annotate('rect', xmin=0, xmax=box_orange_xmax, ymin=min(p_dat[y_var], na.rm = T), ymax=max(p_dat[y_var], na.rm = T), 
               alpha=.2, fill='orange')
  }
  
  if(!is.na(box_yellow_xmax)){
    p <- p +
      annotate('rect', xmin=0, xmax=box_yellow_xmax, ymin=min(p_dat[y_var], na.rm = T), ymax=max(p_dat[y_var], na.rm = T), 
               alpha=.15, fill='yellow')
  }
  
  if(!is.na(box_green_xmax)){
    p <- p +
      annotate('rect', xmin=0, xmax=box_green_xmax, ymin=min(p_dat[y_var], na.rm = T), ymax=max(p_dat[y_var], na.rm = T), 
               alpha=.2, fill='lightgreen')
  }   
    
    p <- p + 
      
    # All values
    geom_line(aes_string(x = x_var, y = y_var, color = color_var, lty = lty_var, group = group_var), size = 1)+ 
    
    # Theme + other
    theme_basic_html()+
    scale_y_continuous(labels = percent)+
    scale_x_continuous(labels = percent)+
    scale_color_manual(values = color_values)+
    facet_wrap(as.formula(paste("~", facet_var)), ncol = n_col)+
    
    # Labs
    labs(x = x_lab, 
         y = y_lab,
         lty = lty_lab,
         subtitle = subtitle)+
    guides(color = "none")
  
  # Save
  save_plots(p,
             save_path,
             width_in = width_in,
             height_in = height_in)
  
  return(p)
}

### All function plots --------------------------------------------------------------
# This function creates plots of the full set of functions in our model (e.g., costs, revenues, profits, etc.)

ProjectionPlots <- function(dat,
                            x_var = "tot_effort_multiplier", x_lab = "Effort relative to BAU",
                            y_lab = "Value (billion US$)", 
                            y_conversion = 1e9, # Do you want your y value divided by any amount (input 1 if no)
                            subtitle = "", save_path = NULL, width_in = 6, height_in = 6,
                            
                            # Ideally, don't mess with the following parameters, but they're there if we need to change this later
                            fishing_vars = c("revenue", "bad_subs", "fuel_costs", "labor_costs", "other_costs"),
                            fishing_var_labels = c("Revenues", "Operating subsidies", "Fuel costs", "Labor costs", "Other costs"),
                            local_vars = c("direct_value", "protein_value", "discard_value", "tot_subs"),
                            local_var_labels = c("Employment", "Protein", "Discards", "All subsidies"),
                            global_vars = c("fuel_c_value_low", "fuel_c_value_high", "sed_c_value_low", "sed_c_value_high"),
                            global_var_labels = c("C emissions (fuel) - Low SCC", "C emissions (fuel) - High SCC", 
                                                  "C emissions (sediment) - Low SCC", "C emissions (sediment) - High SCC"),
                            net_vars = c("private_net_benefits", "public_net_benefits_low", "public_net_benefits_high"),
                            net_var_labels = c("Private net benefits", "Public net benefits - Low SCC", "Public net benefits - High SCC"),
                            tot_var = c("net_benefits_low", "net_benefits_high"),
                            tot_var_labels = c("Net benefits - Low SCC", "Net benefits - High SCC"),
                            color_pal = c("#643B9F", "#09857A"),
                            by_fleet = F # For multiple fleets, do you want plots faceted by fleet? 
                            ){

  
  if(!by_fleet){
    
    ### Data
    p_dat <- dat %>%
      mutate(other_costs = total_costs - (fuel_costs + labor_costs)) %>%
      mutate_at(vars(contains("costs"), "discard_value", "tot_subs", contains("c_value")), ~.*-1) %>%
      dplyr::select(-fleet, -t) %>%
      group_by_at(vars(all_of(x_var))) %>%
      summarize_if(is.numeric, ~ifelse(. == "BvK", mean(.), sum(.)/y_conversion)) %>%
      gather(parameter, value, -all_of(x_var))
  
    ### Private (benefits/costs)
    p_fi <- p_dat %>%
      dplyr::filter(parameter %in% fishing_vars) %>%
      mutate(parameter = factor(parameter, levels = fishing_vars, labels = fishing_var_labels, ordered = T)) %>%
      ggplot()+
    
      # Lines
      geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+   
      geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
      geom_vline(xintercept = 1, linetype = "dashed", color = "grey", size = 1)+
    
      # Values
      geom_line(aes_string(x = x_var, y = "value", group = "parameter"), color = color_pal[1], size = 1)+
    
      # Theme
      theme_basic_html()+
      labs(x = "", y = y_lab)+
      facet_wrap(~parameter, ncol = 1, scales = "free_y")
    
    ### Local Public (benefits/costs/externalities)
    p_local <- p_dat %>%
      dplyr::filter(parameter %in% local_vars) %>%
      mutate(parameter = factor(parameter, levels = local_vars, labels = local_var_labels, ordered = T)) %>%
      ggplot()+
      
      # 0 Lines
      geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+
      geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
      geom_vline(xintercept = 1, linetype = "dashed", color = "grey", size = 1)+
      
      # Values
      geom_line(aes_string(x = x_var, y = "value", group = "parameter"), color = color_pal[2], size = 1)+
      
      # Theme
      theme_basic_html()+
      labs(x = "", y = "")+
      facet_wrap(~parameter, ncol = 1, scales = "free_y")
    
    ### Global Public (externalities)
    p_global <- p_dat %>%
      dplyr::filter(parameter %in% global_vars) %>%
      mutate(parameter = factor(parameter, levels = global_vars, labels = global_var_labels, ordered = T)) %>%
      ggplot()+
      
      # 0 Lines
      geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+
      geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
      geom_vline(xintercept = 1, linetype = "dashed", color = "grey", size = 1)+
      
      # Values
      geom_line(aes_string(x = x_var, y = "value", group = "parameter"), color = color_pal[2], size = 1)+
      
      # Theme
      theme_basic_html()+
      labs(x = "", y = "")+
      facet_wrap(~parameter, ncol = 1, scales = "free_y")
    
    ### Net benefits
    p_net <- p_dat %>%
      dplyr::filter(parameter %in% net_vars) %>%
      mutate(parameter = factor(parameter, levels = net_vars, labels = net_var_labels, ordered = T)) %>%
      ggplot()+
      
      # 0 Lines
      geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+
      geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
      geom_vline(xintercept = 1, linetype = "dashed", color = "grey", size = 1)+
      
      # Values
      geom_line(aes_string(x = x_var, y = "value", group = "parameter", color = "parameter"), size = 1)+
      
      # Theme
      theme_basic_html()+
      scale_color_manual(values = c(color_pal, color_pal[2])) +
      labs(x = "", y = y_lab)+
      facet_wrap(~parameter, ncol = 3, scales = "free_y")+
      guides(color = "none")
    
    ### Overall net benefit
    p_tot <- p_dat %>%
      dplyr::filter(parameter %in% tot_var) %>%
      mutate(parameter = factor(parameter, levels = tot_var, labels = tot_var_labels, ordered = T)) %>%
      ggplot()+
      
      # 0 Lines
      geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+
      geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
      geom_vline(xintercept = 1, linetype = "dashed", color = "grey", size = 1)+
      
      # Values
      geom_line(aes_string(x = x_var, y = "value", group = "parameter"), size = 1, color = "grey6")+
      
      # Theme
      theme_basic_html()+
      labs(x = "", y = y_lab)+
      facet_wrap(~parameter, ncol = 2, scales = "free_y")
    
    ### Combine and arrange
    p_combined <- plot_grid(
      # Top plot
      plot_grid(NULL, p_tot, NULL, rel_widths = c(0.25,1,0.25), nrow = 1),
        
      # Second row
      p_net, 
      #+ theme(plot.background = element_rect(color = "black", size = 2)),
      
      # Third row
      plot_grid(p_fi,
                plot_grid(p_local, NULL, ncol = 1, rel_heights = c(4.1, 1)),
                plot_grid(p_global, NULL, ncol = 1, rel_heights = c(4.1, 1)),
                ncol = 3),
      
      # Overall
      rel_heights = c(1,0.75,3.25), nrow = 3, align = "hv")+
      annotate("segment", x = 0, xend = 1, y = 0.8, yend = 0.8, color = "#363c4c", size = 1) +
      annotate("segment", x = 0, xend = 1, y = 0.65, yend = 0.65, color = "#363c4c", size = 1)
    
    p_out <- add_sub(p_combined, label = x_lab, y  = 0, vjust = 0, size = 8, fontfamily = "Arial Bold", color = "#363c4c")

    # Save
    save_plots(p_out,
               save_path,
               width_in = width_in,
               height_in = height_in)
    
    return(p_out)
  }
}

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