################################################################################
# Upload VMS files to Bigquery
################################################################################

## SET UP ######################################################################

# Load packages ----------------------------------------------------------------
library(googleCloudStorageR)
library(bigrquery)
library(tidyverse)

source(here::here("common.R"))

# Make Bigquery Table ----------------------------------------------------------

# Define table and fields
vms_table <- bq_table(project = bq_project,
                      table = "gabon_vms_v_20230619",
                      dataset = "trawling_economics_gabon")

table_fields <- as_bq_fields(list(bq_field("src", "string"),
                       bq_field("name", "string"),
                       bq_field("flag", "string"),
                       bq_field("class", "string"),
                       bq_field("datetime", "datetime"),
                       bq_field("lat", "float"), bq_field("lon", "float"), bq_field("speed", "float"), bq_field("course", "integer"),
                       bq_field("year", "string"), bq_field("month", "string")))



# Create
vms_table %>%
  bq_table_create(fields = table_fields, time_partitioning_field = "datetime", time_partioning_type = "YEAR")

# Get files to upload
paths <-
  list.files(
    path = file.path(gabon_project_dir, "data", "02-processed", "vms-positions-2010-2019"),
    recursive = T,
    pattern = "*\\.csv",
    full.names = T
  )

# Upload
vms_table %>%
  bq_table_upload(values = map_df(paths, fread))
  
