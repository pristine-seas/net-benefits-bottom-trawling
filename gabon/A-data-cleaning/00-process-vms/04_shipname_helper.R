# Script-specific packages
library(data.table)
#devtools::install_github("jcvdav/startR")
library(startR) # For shipname normalization

# Load helper script
source(here::here("common.R"))


# Create helper file to match shipnames in the raw VMS data to those in the VMS effort data
# Get files to upload
paths <-
  list.files(
    path = file.path(gabon_project_dir, "data", "02-processed", "vms-positions-2010-2019"),
    recursive = T,
    pattern = "*\\.csv",
    full.names = T
  )

# Function to extract unique shipnames and narmalize them from 
get_vessels_and_fix <- function(x){
  
  f <- fread(x) %>%
    distinct(name) %>%
    na.omit() %>%
    mutate(shipname_n = map_chr(name, normalize_shipname))
  
  return(f)
    
}

# Create lookup file - this takes about 5 minutes
vessel_helper <- map_df(paths, get_vessels_and_fix)

# Now get distinct values
vessel_helper_out <- vessel_helper %>%
  distinct(name, shipname_n)

# Upload to BigQuery
vessel_helper_table <- bq_table(project = bq_project,
                                table = "vms_shipname_lookup",
                                dataset = "trawling_economics_gabon")

vessel_helper_table %>%
  bq_table_upload(values = vessel_helper_out, fields = vessel_helper_out)