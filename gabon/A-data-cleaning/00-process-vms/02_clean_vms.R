################################################################################
# Clean Gabon's VMS files
################################################################################

## SET UP ######################################################################

# Load packages ----------------------------------------------------------------
library(here)
library(janitor)
library(data.table)
library(furrr)
library(magrittr)
library(tidyverse)

source(here::here("common.R"))

# Define functions -------------------------------------------------------------

# Convert timestmaps to datetimes
to_datetime <- function(x){
  
  date <- str_extract(x, "[:digit:]+/[:digit:]+/[:digit:]+")
  nas <- is.na(date)
  time <- str_extract(x, "[:digit:]+:[:digit:]+")
  date <- lubridate::mdy(date)
  date <- str_replace_all(date, "/", "-")
  datetime <- paste0(date, " ", time, ":00")
  datetime[nas] <- NA
  return(datetime)
  
}

# Standardize column names
fix_colnames <- function(file){
  
  data <- file %>% 
    select(sort(names(.)))
  
  current_colnames <- colnames(data)
  
  fixed_colnames <- case_when(current_colnames %in% c("mmsi") ~ "mmsi",
                              current_colnames %in% c("mobile") ~ "name",
                              current_colnames %in% c("flag", "pavillon") ~ "flag",
                              current_colnames %in% c("class", "classe") ~ "class",
                              current_colnames %in% c("radio_call_sign") ~ "call_sign",
                              current_colnames %in% c("registry_number") ~ "registry_id",
                              current_colnames %in% c("external_identification") ~ "external_id",
                              current_colnames %in% c("imo") ~ "imo",
                              current_colnames %in% c("administrative_ref") ~ "admin_ref",
                              current_colnames %in% c("date") ~ "datetime",
                              current_colnames %in% c("lat", "latitude") ~ "lat",
                              current_colnames %in% c("lon", "longitude") ~ "lon",
                              current_colnames %in% c("speed", "vitesse") ~ "speed",
                              current_colnames %in% c("average_speed") ~ "speed_avg",
                              current_colnames %in% c("heading", "course", "cap") ~ "course",
                              current_colnames %in% c("average_heading") ~ "course_avg")
  
  colnames(data) <- fixed_colnames
  
  return(data)
}

# Cleaning function 
clean_vms <- function(data, year) {
  
  # Assign names to each path --------------------------------------------------
  names(data$path) <- data$src
  
  # Read in --------------------------------------------------------------------
  dt <- data %$%
    map(
      path,
      fread,
      colClasses = "character",
      na.strings = c("NULL", "NA"),
      blank.lines.skip = TRUE
    ) %>% 
    map(fix_colnames) %>% 
    bind_rows(.id = "src")
  
  setkey(dt, name)
  
  # Process the data -----------------------------------------------------------
  dt[, `:=` (
    datetime = to_datetime(datetime),
    lat = as.numeric(lat),
    lon = as.numeric(lon)
  )]
  dt$year <- year

  dt <- dt %>% 
    mutate(month = lubridate::month(datetime)) %>%
    dplyr::select(src, name, flag, class, datetime, lat, lon, speed, course, year, month)
  
  # Export the file ------------------------------------------------------------
  fwrite(
    x = dt,
    file = file.path(gabon_project_dir, "data", "02-processed", "vms-positions-2010-2019", paste0("gabon_vms_", year, ".csv"))
    )
}

## PROCESSING ##################################################################

# Identify files ---------------------------------------------------------------
paths <-
  list.files(
    path = file.path(gabon_project_dir, "data", "01-raw", "vms-positions-2010-2019", "dat-clean"),
    recursive = T,
    pattern = "*\\.csv",
    full.names = T
  )

# Assamble file info -----------------------------------------------------------
metadata <- tibble(path = paths) %>% 
  mutate(
    file = basename(path),
    year = as.numeric(str_extract(file, pattern = "[:digit:]{4}"))
  ) %>%
  mutate(
    src = str_remove(file, ".csv"),
    src = str_replace_all(src, " ", "-"),
    src = str_replace_all(src, "--", "-")
  )

# # # Testing
# test <- metadata %>%
#   select(year, path, src) %>%
#   nest(data = c(path, src)) %>%
#   mutate(test = pmap(.l = list(data = data, year = year),
#        .f = clean_vms))

# PROCESSING ###################################################################
# Define a cluster -------------------------------------------------------------
plan(multisession, workers = parallel::detectCores() - 2)

# Call cleaning function -------------------------------------------------------
metadata %>%
  select(year, path, src) %>%
  nest(data = c(path, src)) %$%
  future_pwalk(.l = list(data = data, year = year),
               .f = clean_vms)

plan(sequential)

## EXPORT ######################################################################
# system(paste0("date >> ", here::here("data", "mex_vms", "clean", "clean.log")))