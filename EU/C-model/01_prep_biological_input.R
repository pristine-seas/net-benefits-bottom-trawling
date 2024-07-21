### ----------------------------------------------------------------------------
### Prep Biological Inputs - Europe
### ----------------------------------------------------------------------------

# For our simulation model, we need some basic stock parameters. 
# For Europe, we're going to pull these from the RAM stock assessment database since most relevant stocks are assessed. 
# As an alternative, we could use the stock database that combines both RAM and unassessed stocks created by Costello et al. (2016). 

# Version 1: Ram Legacy Stock Assessment Database ------------------------------

# #library(devtools)
# #install_github("ropensci/ramlegacy")
# library(ramlegacy)
# 
# # Load most recent version - 4.44
# download_ramlegacy()
# 
# # Load relevant tables to memory
# ram <- load_ramlegacy(tables = c("metadata", "bioparams_values_views", "bioparams", "tb.data"))
# # Metadata
# metadata <- ram$metadata
# # Biomass time series
# biomass <- ram$tb.data %>%
#   rownames_to_column(var = "year") %>%
#   gather("stockid", "TB", -year) %>%
#   dplyr::filter(!is.na(TB) & TB > 0)
# # All params
# bioparams <- ram$bioparams
# 
# # Get stocks of interest
# relevant_stocks <- metadata %>%
#   dplyr::filter(region %in% c("Mediterranean-Black Sea", "Europe non EU", "European Union")) %>%
#   dplyr::filter(FisheryType %in% c("Gadids", "Flatfish", "Rockfish","Invertebrate", "Sharks Rays and Skates", "Other Marine"))
# 
# # Manually refine species to include
# # trawl_possible_bycatch_species <- c("Black bellied angler", "Beryx spp", "Blue jack mackerel", "Blonde ray")
# # 
# # trawl_species <- c("Black scabbardfish", "Blue ling", "Blue whiting")
# 
# # Match to relevant bioparameters
# bio_data_raw <- relevant_stocks %>%
#   left_join(bioparams %>% dplyr::select(stockid, TB0, SSB0, TBmsybest, MSYbest, ERmsybest), by = "stockid")


# Version 2: Costello et al. (2016) "upsides" database ---------------------------------------
# Country lookup table
country_names <- countrycode::countrycode(c(eu_states_iso3, other_states_iso3, eu_territories_iso3, other_territories_iso3),
                                          "iso3c", "country.name")

# Load raw data and filter for relevant countries
bio_data_raw <- read_csv(file.path(eu_project_dir, "data", "01-raw", "stock", "upsides_unlumped_data.csv")) %>%
  janitor::clean_names() %>%
  dplyr::filter(country %in% country_names) %>%
  dplyr::filter(region_fao %in% c(27, 37))
  
# Remove certain types of species not relevant to bottom trawl fisheries
bio_data_filtered <- bio_data_raw  %>%
  dplyr::filter(species_cat_name %in% c("Cods, hakes, haddocks", 
                                        "Flounders, halibuts, soles", 
                                        "Clams, cockles, arkshells",
                                        "Shrimps, prawns",
                                        "Scallops, pectens",
                                        "Miscellaneous demersal fishes", "Miscellaneous coastal fishes", "Miscellaneous marine crustaceans"))

# We're going to create an aggregate "trawlfish" stock using this information
bio_data_out <- bio_data_filtered %>%
  dplyr::filter(scenario %in% c("Historic", "All Stocks")) %>% # We do have an "all stocks" projection, so we actually have this estimated through 2050. 
  group_by(year) %>%
  summarize(n_stocks = n_distinct(id_orig),
            biomass = sum(biomass, na.rm = T),
            bvbmsy_mean = mean(bv_bmsy, na.rm = T),
            bvbmsy_med = median(bv_bmsy, na.rm = T),
            msy = sum(msy, na.rm = T),
            fvfmsy_mean = mean(fv_fmsy, na.rm = T),
            fvfmsy_med = median(fv_fmsy, na.rm = T),
            g = mean(g, na.rm = T),
            K = sum(k, na.rm = T))

# Wrangling of bio
bio_input <- list(
  
  ## Biological
  B_0 = bio_data_out$biomass[bio_data_out$year == 2021],                        # B_0: biomass in base year (mt)
  r = bio_data_out$g[bio_data_out$year == 2021],                                # r: growth rate
  K = bio_data_out$K[bio_data_out$year == 2021]                                 # K: carrying capacity (mt)
)

write_rds(bio_input, file.path(eu_project_dir, "data", "02-processed", "stock", "bio_input_upsides.rds"))

