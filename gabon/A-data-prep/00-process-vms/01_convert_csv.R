###############################################################################
# Convert Gabon's raw VMS data to the correct CSV format
################################################################################

## SET UP ######################################################################

# Load packages ----------------------------------------------------------------
library(here)
library(data.table)
library(readxl)
library(magrittr)
library(tidyverse)

source(here::here("common.R"))

# Load data --------------------------------------------------------------------

## PROCESSING ##################################################################
# Define read-write function ---------------------------------------------------
rw <- function(x) {
  
  new_file <- str_replace_all(x, "dat-raw", "dat-clean")
  
  # The raw .csv files we were provided with are ; delimited. 
  # We therefore need to read these in and clean them up a bit before we work with them. 
  
  data <- read_delim(
    file = x, 
    delim = ";") %>%
    janitor::clean_names()
  
  fwrite(x = data, file = new_file, na = "NULL")
  
  # log_path <- file.path(gabon_project_dir, "data", "diagnostics", "csv_to_csv_logs.log")
  # system(paste("date >>", log_path))
}

# Find all files that need to be converted -------------------------------------
paths <-
  list.files(
    path = file.path(gabon_project_dir, "data", "01-raw", "vms-positions-2010-2019", "dat-raw"),
    recursive = T,
    pattern = "*.csv",
    full.names = T
  )

# Execute
walk(paths, rw)