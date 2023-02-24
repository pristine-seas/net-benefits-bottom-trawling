### Packages -------------------------------------------------------------------
# General packages used across nearly all scripts
library(DBI)
library(bigrquery)
library(sf)
library(tidyverse)

### BQ authentication ----------------------------------------------------------
# User 
#bq_auth_id <- bq_auth(email = "saraorofino@ucsb.edu")
bq_auth_id <- bq_auth(email = "kmillage@ucsb.edu")

# Bigquery project for billing
bq_project <-  "emlab-gcp"

# Solution to bigrquery error (August 5, 2020) - see https://github.com/r-dbi/bigrquery/issues/395 for details
options(scipen = 20)

### Set data directories -------------------------------------------------------
emLab_project_dir <- ifelse(Sys.info()["sysname"]=="Windows",
                            "G:/Shared\ drives/emLab/Projects/current-projects/bycatch-risk/data",
                            "/Volumes/GoogleDrive/Shared\ drives/emLab/Projects/current-projects/trawling-economics")

emLab_shrd_data_dir <- ifelse(Sys.info()["sysname"]=="Windows",
                              "G:/Shared\ drives/emLab/data",
                              "/Volumes/GoogleDrive/Shared\ drives/emLab/data")

# Temp project directories until I fix the GD path issue on my computer - Kat
gabon_project_dir <-"/Users/kat/Library/CloudStorage/GoogleDrive-millagek@gmail.com/.shortcut-targets-by-id/16vjFvzPNgx8MuRqNqZj-Uqc08bkAVKqX/Pristine\ Seas/SCIENCE/projects/prj-gabon-trawl"

eu_project_dir <-"/Users/kat/Library/CloudStorage/GoogleDrive-millagek@gmail.com/.shortcut-targets-by-id/16vjFvzPNgx8MuRqNqZj-Uqc08bkAVKqX/Pristine\ Seas/SCIENCE/projects/prj-EU-trawl"

### Analysis general settings --------------------------------------------------
year_min <- 2016
year_max <- 2021


### Maps -----------------------------------------------------------------------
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

# Save high resolution maps (larger size than plots)
save_maps <- function(plot_name, file_name){ 
  
  ggsave(filename = file_name,
         plot = plot_name,
         bg = 'transparent',
         units = "in",
         width = 7,
         height = 7, 
         dpi = 300)
  
}

### Plots ----------------------------------------------------------------------
# Basic plot theme 
theme_basic_html <- function(){
  
  graph_theme <- ggplot2::theme_minimal() + 
    ggplot2::theme(panel.border = element_blank(), 
                   #panel.background = element_rect(fill = "#f7f7f7", color = NA), 
                   panel.background = element_rect(fill = "transparent",colour = NA), 
                   plot.background = element_rect(fill = "transparent",colour = NA),
                   panel.grid.minor=element_blank(),
                   # panel.grid.major=element_blank(),
                   legend.position = "bottom", 
                   legend.box = "vertical", 
                   legend.key.height = unit(3, "mm"), 
                   legend.key.width = unit(20, "mm"),
                   legend.title.align = 0.5,
                   legend.text = element_text(family = "Roboto", color = "#848b9b", size = 8), 
                   legend.title = element_text(family = "Roboto Bold", color = "#363c4c", size = 8), 
                   plot.title = element_text(family = "Roboto Bold", color = "#363c4c", size = 10), 
                   plot.subtitle = element_text(family = "Roboto", color = "#363c4c", size = 10), 
                   axis.title = element_text(family = "Roboto Bold", color = "#363c4c", size = 8), 
                   axis.text = element_text(family = "Roboto", color = "#848b9b", size = 6),
                   strip.text = element_text(family = "Roboto Bold", color = "#363c4c", size = 8),
                   axis.title.y = element_text(angle=0, vjust = 0.5))
}

# Save high resolution plots
save_plots <- function(plot_name, file_name, width_in = 5, height_in = 4){ 
  
  ggsave(filename = file_name,
         plot = plot_name,
         bg = 'transparent',
         units = "in",
         width = width_in,
         height = height_in, 
         dpi = 300)
  
}

### Tables ---------------------------------------------------------------------
# Basic table theme
basic_table_html <- function(input_data, column_names, fig_caption, shrink=F, longtable=F, digits = 3){
  
  # Require/load packages to make the table
  require(kableExtra)
  library(tidyverse)
  
  # Defaults: shrink = F, longtable = F
  # Normal output
  if(shrink == FALSE & longtable == FALSE){
    
    output_table <- kableExtra::kable(input_data,
                                      col.names = column_names,
                                      caption = fig_caption,
                                      format = "html",
                                      digits = digits,
                                      align = "l") %>% 
      kableExtra::row_spec(0, bold = T) %>% 
      kableExtra::kable_styling(bootstrap_options = c("striped", "hover", "responsive"), 
                                full_width = F) %>% 
      kableExtra::kable_classic()
    
    return(output_table)
  }
  
  # If shrink = T, longtable = F (same output as shrink = F & longtable = T)
  if(shrink == TRUE & longtable == FALSE) {
    
    output_table <- kableExtra::kable(input_data,
                                      col.names = column_names,
                                      caption = fig_caption,
                                      format = "html",
                                      digits = digits) %>% 
      kableExtra::row_spec(0, bold = T) %>% 
      kableExtra::kable_styling(bootstrap_options = c("striped", "hover", "responsive"),
                                fixed_thead = T) %>% 
      kableExtra::scroll_box(width = "100%", height = "400px") %>% 
      kableExtra::kable_classic()
    
    return(output_table)
    
  }
  
  # If shrink = F, longtable = T (same output as shrink = T & longtable = F)
  if(shrink == FALSE & longtable == TRUE) {
    
    output_table <- kableExtra::kable(input_data,
                                      col.names = column_names,
                                      caption = fig_caption,
                                      format = "html",
                                      digits = digits) %>% 
      kableExtra::row_spec(0, bold = T) %>% 
      kableExtra::kable_styling(bootstrap_options = c("striped", "hover", "responsive"),
                                fixed_thead = T) %>% 
      kableExtra::scroll_box(width = "100%", height = "400px") %>% 
      kableExtra::kable_classic()
    
    return(output_table)
    
  }
  
  # Longtable = T, shrink = T
  if(shrink == TRUE & longtable == TRUE){
    
    print("Longtable and shrink output the same HTML table, try using just shrink = T or longtable = T to add a scroll box.")
    
  }
  
}

# Save high resolution table
save_table <- function(table_name, file_name){
  
  save_kable(x = table_name,
             file = file_name,
             density=300,
             zoom=4)
}