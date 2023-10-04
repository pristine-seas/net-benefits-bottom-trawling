
TradeoffPlot <- function(dat, 
                         x_var = "global_utility", y_var = "industry_utility", size_var = "tot_effort_multiplier", color_var = "utility", 
                         x_lim = c(-2,0), y_lim = c(-4,1), size_lim = c(0,2), color_lim = c(-2,2), 
                         x_lab = "Public benefit (billion US$)", y_lab = "Industry benefit (billion US$)", size_lab = "Effort relative to BAU", 
                         color_lab = "Net benefit (billion US$)", subtitle = "Low", save_path, width_in = 6, height_in = 6){
  
  # Get current values
  curr <- dat %>%
    dplyr::filter(get(size_var) == 1) %>%
    dplyr::select(x = any_of(x_var), y = any_of(y_var))
  
  # Get best values
  best_x <- dat %>%
    dplyr::filter(get(x_var) == max(get(x_var))) %>%
    dplyr::select(x = any_of(x_var), y = any_of(y_var))
  
  best_y <- dat %>%
    dplyr::filter(get(y_var) == max(get(y_var))) %>%
    dplyr::select(x = any_of(x_var), y = any_of(y_var))
  
  best_color <- dat %>%
    dplyr::filter(get(color_var) == max(get(color_var))) %>%
    dplyr::select(x = any_of(x_var), y = any_of(y_var))
  
  # Plot
  p <- dat %>%
    dplyr::select(any_of(size_var), contains("utility")) %>%
    ggplot()+
    
    # 0 Lines
    geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+   
    geom_vline(xintercept = 0, linetype = "solid", color = "grey", size = 1)+
    
    # All values
    geom_point(aes_string(x = x_var, y = y_var, size = size_var, color = color_var))+  # All effort
    
    # BAU values
    geom_hline(yintercept = curr$y, linetype = "dashed", color = "purple")+
    geom_vline(xintercept = curr$x, linetype = "dashed", color = "purple")+ 
    
    # Optimal values (diamond is y best, triangle is x best, square is color best)
    annotate("point", x = best_x$x, y = best_x$y, shape = 17, size = 4)+
    annotate("point", x = best_y$x, y = best_y$y, shape = 18, size = 4)+
    annotate("point", x = best_color$x, y = best_color$y, shape = 15, size = 4)+
    
    # Theme
    theme_basic_html()+                                                          
    scale_x_continuous(limits = x_lim)+
    scale_y_continuous(limits = y_lim)+
    scale_color_gradient2(limits = color_lim)+
    
    # Labs
    labs(x = x_lab, 
         y = y_lab, 
         size = size_lab, 
         color = color_lab,
         subtitle = subtitle)
  
  
  # Save
  save_plots(p,
             save_path,
             width_in = width_in,
             height_in = height_in)
  
  return(p)
}