
DotRangePlot <- function(dat,
                         plot_year = 2021,
                         var_group = "flag",
                         var_low = "profit_subs_low",
                         var_high = "profit_subs_high",
                         y_conversion = 1e6,
                         x_lab = "Flag state",
                         y_lab = "Fishing industry value\n(million US$)",
                         facet_lab = "Fishing industry",
                         color_low = "darkorchid1", color_high = "darkorchid4",
                         save_path, width_in = 6, height_in = 4){
  
    p <- dat %>%
      dplyr::filter(year == plot_year) %>%
      dplyr::select(any_of(c(var_group, var_low, var_high))) %>%
      mutate_at(vars(any_of(c(var_low, var_high))), ~round(./y_conversion, 2)) %>%
      mutate(facet = facet_lab) %>%
      ggplot()+
      
      # 0 Line
      geom_hline(yintercept = 0, linetype = "solid", color = "grey", size = 1)+   

      # Data
      geom_segment(aes_string(x = var_group, xend = var_group, y = var_low, yend = var_high), color = "grey")+
      geom_point(aes_string(x = var_group, y = var_low), size = 2, color = color_low)+
      geom_point(aes_string(x = var_group, y = var_high), size = 2, color = color_high)+
      theme_basic_html()+
      labs(x = x_lab, y = y_lab)+
      facet_wrap(~facet)+
      coord_flip()
    
    save_plots(p,
               save_path,
               width_in = width_in,
               height_in = height_in)
    
    return(p)
  
}