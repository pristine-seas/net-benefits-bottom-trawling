# Set data directories

emLab_project_dir <- ifelse(Sys.info()["sysname"]=="Windows",
                            "G:/Shared\ drives/emLab/Projects/current-projects/bycatch-risk/data",
                            "/Volumes/GoogleDrive/Shared\ drives/emLab/Projects/current-projects/trawling-economics")

emLab_shrd_data_dir <- ifelse(Sys.info()["sysname"]=="Windows",
                              "G:/Shared\ drives/emLab/data",
                              "/Volumes/GoogleDrive/Shared\ drives/emLab/data")

# Basic mapping theme

my_theme_map <- function(base_size = 12, base_family = "") {
  
  theme_bw(base_size = base_size, base_family = base_family) %+replace% 
    theme(axis.line = element_blank(), 
          axis.text = element_blank(),
          axis.ticks = element_blank(), 
          axis.title = element_blank(),
          panel.background = element_blank(), 
          panel.border = element_blank(),
          panel.spacing = unit(0, "lines"), 
          panel.grid = element_line(color = "transparent"),
          plot.background = element_blank(),
          legend.position = 'bottom', 
          legend.text = element_text(size = 10),
          legend.text.align = 0,
          legend.key.height = unit(0.01, 'npc'),
          legend.key.width = unit(0.05, 'npc'),
          legend.background =  element_blank(),
          legend.title = element_text(hjust = 0.5),
          legend.margin = margin(t = 0, r = 0, b = 0, l = 0, unit ='cm'))
}
# Save high resolution plots

save_plots <- function(plot_name, file_name){ 
  
  ggsave(filename = file_name,
         plot = plot_name,
         bg = 'transparent',
         units = "in",
         width = 5,
         height = 4, 
         dpi = 300)
  
}
