### Packages -------------------------------------------------------------------
# General packages used across nearly all scripts
library(DBI)
library(bigrquery)
library(sf)
library(tidyverse)
library(janitor)
library(readxl)
library(countrycode)
library(rnaturalearth)
library(rnaturalearthdata)
library(kableExtra)
library(lubridate)
library(cowplot)

### Misc. ----------------------------------------------------------------------

# And inflation information to adjust to 2021 USD
ref_cpi <- 271.0

# inflation rates 2010-2021
rates <- data.frame(year = c(2010:2021),
                    cpi = c(218.1, 224.9, 229.6, 233.0, 236.7, 237.0, 240.0, 245.1, 251.1, 255.7, 258.8, 271.0)) %>%
  mutate(infl_rate = ref_cpi/cpi)

# EU States: Austria, Belgium, Bulgaria, Croatia, Cyprus, Czech Republic, Denmark, Estonia, Finland, France, Germany, Greece, Hungary, Ireland, Italy, Latvia, Lithuania, Luxembourg, Malta, Netherlands, Poland, Portugal, Romania, Slovakia, Slovenia, Spain, Sweden  
eu_states_iso2 <- c("Austria" = "AU", "Belgium" = "BE", "Bulgaria" = "BG", "Croatia" = "HR", "Cyprus" = "CY", "Czech Republic" = "CZ", "Denmark" = "DK", "Estonia" = "EE", "Finland" = "FI", "France" = "FR", "Germany" = "DE", "Greece" = "EL", "Hungary" = "HU", "Ireland" = "IE", "Italy" = "IT", "Latvia" = "LV", "Lithuania" = "LT", "Luxembourg" = "LU", "Malta" = "MT", "Netherlands" = "NL", "Poland" = "PL", "Portugal" = "PT", "Romania" = "RO", "Slovakia" = "SK", "Slovenia" = "SI", "Spain" = "ES", "Sweden" = "SE")

eu_states_iso3 <- c("Austria" = "AUT", "Belgium" = "BEL", "Bulgaria" = "BGR", "Croatia" = "HRV", "Cyprus" = "CYP", "Czech Republic" = "CZE", "Denmark" = "DNK", "Estonia" = "EST", "Finland" = "FIN", "France" = "FRA", "Germany" = "DEU", "Greece" = "GRC", "Hungary" = "HUN", "Ireland" = "IRL", "Italy" = "ITA", "Latvia" = "LVA", "Lithuania" = "LTU", "Luxembourg" = "LUX", "Malta" = "MLT", "Netherlands" = "NLD", "Poland" = "POL", "Portugal" = "PRT", "Romania" = "ROU", "Slovakia" = "SVK", "Slovenia" = "SVN", "Spain" = "ESP", "Sweden" = "SWE")

# Other states of interest we're probably going to include: Iceland, Norway, United Kingdom
# Should we include Monaco - MCO?
other_states_iso2 <- c("Iceland" = "IS", "Norway" = "NO", "United Kingdom" = "UK")

other_states_iso3 <- c("Iceland" = "ISL", "Norway" = "NOR", "United Kingdom" = "GBR")

# EU Territories (for Marine Regions + SAU): Faroe Islands (Denmark), Greenland (Denmark)
eu_territories_iso3 <- c("Faroe Islands" = "FRO", "Greenland" = "GRL")

# Other Territories (for Marine Regions + SAU): Guernsey (UK), Jersey (UK), Svalbard and Jan Mayen (Norway)
other_territories_iso3 <- c("Guernsey" = "GGY", "Jersey" = "JEY", "Svalbard and Jan Mayen" = "SJM")

# And finally, we may choose to include some additional fishing areas where EU states fish - we likely would not include these as flag states however
other_fishing_areas_iso3 <- c("Albania" = "ALB", "Georgia" = "GEO", "Montenegro" = "MNE", "Russia" = "RUS", "Turkey" = "TUR", "Ukraine" = "UKR")

### BQ authentication ----------------------------------------------------------
# User 
#bq_auth_id <- bq_auth(email = "saraorofino@ucsb.edu")
bq_auth_id <- bq_auth(email = "kmillage@ucsb.edu")

# Bigquery project for billing
bq_project <-  "emlab-gcp"

# Solution to bigrquery error (August 5, 2020) - see https://github.com/r-dbi/bigrquery/issues/395 for details
options(scipen = 20)

### Set data directories -------------------------------------------------------
# emLab_project_dir <- ifelse(Sys.info()["sysname"]=="Windows",
#                             "G:/Shared\ drives/emLab/Projects/current-projects/bycatch-risk/data",
#                             "/Volumes/GoogleDrive/Shared\ drives/emLab/Projects/current-projects/trawling-economics")
# 
# emLab_shrd_data_dir <- ifelse(Sys.info()["sysname"]=="Windows",
#                               "G:/Shared\ drives/emLab/data",
#                               "/Volumes/GoogleDrive/Shared\ drives/emLab/data")

# Temp project directories until I fix the GD path issue on my computer - Kat
gabon_project_dir <-"/Users/kat/Library/CloudStorage/GoogleDrive-millagek@gmail.com/.shortcut-targets-by-id/16vjFvzPNgx8MuRqNqZj-Uqc08bkAVKqX/Pristine\ Seas/SCIENCE/projects/prj-gabon-trawl"

eu_project_dir <-"/Users/kat/Library/CloudStorage/GoogleDrive-millagek@gmail.com/.shortcut-targets-by-id/16vjFvzPNgx8MuRqNqZj-Uqc08bkAVKqX/Pristine\ Seas/SCIENCE/projects/prj-EU-trawl"

emLab_data_dir <- "/Users/kat/Library/CloudStorage/GoogleDrive-kmillage@ucsb.edu/Shared\ drives/emlab/data"

emLab_projects_dir <- "/Users/kat/Library/CloudStorage/GoogleDrive-kmillage@ucsb.edu/Shared\ drives/emlab/projects/current-projects"

### Analysis general settings --------------------------------------------------
year_min <- 2016
year_max <- 2021

### Color palettes
# 
# isscaap_div_pal <- "x"
# names(isscaap_div_pal) <- c("Abalones, winkles, conchs" = "" 
#                             "Brown seaweeds", "Carps, barbels and other cyprinids", "Clams, cockles, arkshells", "Cods, hakes, haddocks", "Corals", "Crabs, sea-spiders", "Eared seals, hair seals, walruses", "Flounders, halibuts, soles", "Freshwater crustaceans", "Freshwater molluscs", "Green seaweeds", "Herrings, sardines, anchovies", "King crabs, squat-lobsters", "Krill, planktonic crustaceans", "Lobsters, spiny-rock lobsters", "Marine fishes not identified", "Miscellaneous aquatic invertebrates", "Miscellaneous aquatic plants", "Miscellaneous coastal fishes", "Miscellaneous demersal fishes", "Miscellaneous diadromous fishes", "Miscellaneous freshwater fishes", "Miscellaneous marine crustaceans", "Miscellaneous marine molluscs", "Miscellaneous pelagic fishes", "Mussels", "Oysters", "Red seaweeds", "River eels", "Salmons, trouts, smelts", "Scallops, pectens", "Sea-squirts and other tunicates", "Sea-urchins and other echinoderms", "Shads", "Sharks, rays, chimaeras", "Shrimps, prawns", "Sperm-whales, pilot-whales", "Sponges", "Squids, cuttlefishes, octopuses", "Sturgeons, paddlefishes", "Tunas, bonitos, billfishes")

### Maps -----------------------------------------------------------------------
# Get country outlines from Natural Earth for plotting
world <- ne_countries(scale = "medium", returnclass = "sf")

# Basic map layer for plotting
map_layer <- geom_sf(data = world, aes(group = admin), color = "white", fill = "grey60", size = 0.1)

# Mollewide projection
prj_moll <- "+proj=moll +lon_0=0 +x_0=0 +y_0=0 +ellps=WGS84"

# Get natural earth data for countries
world_moll <- world %>%
  sf::st_transform(crs = st_crs(prj_moll))

map_layer_moll <- geom_sf(data = world_moll, aes(group = admin), color = NA, fill = "grey60", size = 0.1)

# Get EEZ data (Marine Regions v11)
eez_sf <- st_read(file.path(emLab_data_dir, "marine-regions-eez-v11", "World_EEZ_v11_20191118_gpkg", "eez_v11.gpkg")) %>%
  janitor::clean_names() %>%
  dplyr::select(mrgid,
                eez_name = geoname,
                eez_type = pol_type,
                eez_ter1_name = territory1,
                eez_ter1_iso3 = iso_ter1,
                eez_sov1_name = sovereign1,
                eez_ter2_name = territory2,
                eez_ter2_iso3 = iso_ter2,
                eez_sov2_name = sovereign2,
                eez_ter3_name = territory3,
                eez_ter3_iso3 = iso_ter3,
                eez_sov3_name = sovereign3,
                eez_area_km = area_km2)
  #sf::st_transform(crs = st_crs(prj_moll)) # convert to Mollewide

# Extract Gabon's EEZ boundaries
gabon_eez_sf <- eez_sf %>%
  dplyr::filter(eez_ter1_name == "Gabon")

gabon_eez_layer <- geom_sf(data = gabon_eez_sf, aes(group = mrgid), color = "black", fill = NA, size = 0.1)

# Extract European EEZ boundaries of interest
europe_eez_sf_moll <- eez_sf %>%
  dplyr::filter(eez_ter1_iso3 %in% c(eu_states_iso3, other_states_iso3, eu_territories_iso3, other_territories_iso3))

europe_eez_layer <- geom_sf(data = europe_eez_sf_moll, aes(group = mrgid), color = "black", fill = NA, size = 0.1)

# Basic mapping theme
theme_basic_map <- function(base_size = 12, base_family = "") {
  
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
          legend.title = element_text(hjust = 0.5))
          #legend.margin = margin(t = 0, r = 0, b = 0, l = 0, unit ='cm'))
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
                   axis.title.y = element_text(angle=90, vjust = 0.5))
}

# Basic plot theme for PDF - best to just let the system choose the appropriate font here because otherwise it breaks
theme_basic_pdf <- function(){
  
  graph_theme <- ggplot2::theme_minimal() + 
    ggplot2::theme(panel.border = element_blank(), 
                   panel.background = element_rect(fill = "transparent",colour = NA), 
                   plot.background = element_rect(fill = "transparent",colour = NA),
                   panel.grid.minor=element_blank(),
                   legend.position = "bottom", 
                   legend.box = "vertical", 
                   legend.key.height = unit(3, "mm"), 
                   legend.key.width = unit(20, "mm"),
                   legend.title.align = 0.5,
                   legend.text = element_text(color = "#848b9b", size = 8), 
                   legend.title = element_text(face = "bold", color = "#363c4c", size = 8), 
                   plot.title = element_text(face = "bold", color = "#363c4c", size = 10), 
                   plot.subtitle = element_text(color = "#363c4c", size = 10), 
                   axis.title = element_text(face = "bold", color = "#363c4c", size = 8), 
                   axis.text = element_text(color = "#848b9b", size = 6),
                   strip.text = element_text(face = "bold", color = "#363c4c", size = 8),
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
basic_table_html <- function(input_data, column_names, fig_caption, shrink=F, longtable=F, digits = 3, align = "l"){
  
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
                                      align = align) %>% 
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
                                      digits = digits,
                                      align = align) %>% 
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
                                      digits = digits,
                                      align = align) %>% 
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