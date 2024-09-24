### ----------------------------------------------------------------------------
### Prep Biological Inputs - Europe
### ----------------------------------------------------------------------------

#library(devtools)
#install_github("ropensci/ramlegacy")
library(ramlegacy)
library(rfishbase)
library(worrms)

# Source helper script
source(here::here("common.R"))

# For our simulation model, we need some basic stock parameters. 
# For growth rate and carrying capacity, we're going to use estimates from the stock database created by Costello et al. (2016). 

# Species of Interest: SAU Catches ---------------------------------------------
# To identify the top 50 most abundant species caught in European bottom trawl fisheries, we use the SAU catch data from 2016 - 2019. 

# SAU catch data by year-flag
sau_catches <- read_csv(file.path(eu_project_dir, "data", "02-processed", "catch-revenue", "SAU_industrial_catches_area_of_interest_clean_2010_2019.csv"))

# Get top species by catch weight across all years 
sau_top_bt_species <- sau_catches |>
  dplyr::filter(is_bottom_trawl & year >= 2016) |>
  group_by(scientific_name, common_name, commercial_group) |>
  summarize_at(vars(c(tonnes, landed_value)), ~sum(., na.rm = T)) |>
  ungroup() |>
  mutate(rank_catch = dense_rank(desc(tonnes))) |>
  arrange(rank_catch) |>
  mutate(frac_tot_tonnes = tonnes/sum(tonnes, na.rm = T)) |>
  dplyr::filter(rank_catch <= 50)

round(sum(sau_top_bt_species$frac_tot_tonnes), 4)*100

# Stocks: Ram Legacy Stock Assessment Database ---------------------------------
# Let's get assessment information for assessed stocks from the RLSADB to extract estimates of stock biomass where they exist

# Load most recent version of the RLSADB - 4.44 - Rerun if never downloaded
# download_ramlegacy()

# Load relevant RLSADB tables to memory
ram <- load_ramlegacy(tables = c("metadata", "taxonomy", "tbbest.data", "bioparams_values_views", "divbpref.data", "divupref.data", "tcbest.data"))

# Taxonomy info to keep
tax <- ram$taxonomy %>% dplyr::select(scientificname, tax_group = taxGroup, worms_id = WoRMStaxonID)

# Create metadata table
metadata <- ram$metadata |>
  left_join(tax, by = "scientificname") |>
  mutate(commonname = case_when(commonname == "Megrim spp." ~ "Megrim spp",
                                commonname %in% c("Pollock or saithe", "Pollock") ~ "Pollock [Saithe]",
                                scientificname == "Mullus surmuletus" ~ "Striped red mullet [Surmullet]",
                                scientificname == "Sebastes mentella" ~ "Beaked redfish [Deepwater redfish]",
                                commonname == "Golden Redfish" ~ "Golden redfish",
                                commonname == "Atlantic Cod" ~ "Atlantic cod",
                                commonname %in% c("European pilchard", "Sardine") ~ "European pilchard [Sardine]",
                                T ~ commonname),
         scientificname = case_when(commonname == "Turbot" ~ "Scophthalmus maximus",
                                    T ~ scientificname), # fix some variable spelling issues
         worms_id = ifelse(scientificname == "Mullus barbatus", "126985", worms_id)) # fix missing ID

# Get stocks potentially relevant to this analysis
relevant_stocks <- metadata %>%
  dplyr::filter(region %in% c("Mediterranean-Black Sea", "Europe non EU", "European Union")) |>
  dplyr::filter(scientificname %in% sau_top_bt_species$scientific_name) # Filter to only include species in the top from SAU

# Biomass & LH: Ram Legacy Stock Assessment Database and Fishbase --------------------------------

# Most recent catch 
catch <- ram$tcbest.data |>
  rownames_to_column(var = "year") |>
  gather("stockid", "catch", -year) |>
  dplyr::filter(!is.na(catch) & catch > 0) |>
  group_by(stockid) |>
  dplyr::filter(year == max(year)) |>
  dplyr::select(-year)

# Most recent biomass (best - includes SSB if TB estimate not available)
biomass <- ram$tbbest.data |>
  rownames_to_column(var = "year") |>
  gather("stockid", "B", -year) |>
  dplyr::filter(!is.na(B) & B > 0) |>
  group_by(stockid) |>
  dplyr::filter(year == max(year)) |>
  dplyr::select(-year)

# B/Bmsy
b_v_bmsy <- ram$divbpref.data |>
  rownames_to_column(var = "year") |>
  gather("stockid", "BvBmsy", -year) |>
  dplyr::filter(!is.na(BvBmsy) & BvBmsy > 0) |>
  group_by(stockid) |>
  dplyr::filter(year == max(year)) |>
  dplyr::select(-year)

# MSY
msy <- ram$bioparams_values_views |>
  dplyr::filter(!is.na(MSYbest) & MSYbest > 0) |>
  dplyr::select(stockid, msy = MSYbest)

# F/Fmsy
f_v_fmsy <- ram$divupref.data |>
  rownames_to_column(var = "year") |>
  gather("stockid", "FvFmsy", -year) |>
  dplyr::filter(!is.na(FvFmsy) & FvFmsy > 0) |>
  group_by(stockid) |>
  dplyr::filter(year == max(year)) |>
  dplyr::select(-year)

# Get fishbase species codes for our species of interest
fb_species <- species(unique(relevant_stocks$scientificname)) |>
  janitor::clean_names() |>
  dplyr::select(sci_name = species, spec_code)

# Now let's get life history parameters for those species from FishBase - we want the "pop_r" table
fb_lh <- fb_tbl("pop_r") |>
  janitor::clean_names() |>
  group_by(spec_code) |>
  summarize(r = mean(r, na.rm = T),
            K = sum(k, na.rm = T)) |>
  ungroup() |>
  inner_join(fb_species, by = "spec_code") |>
  dplyr::select(-spec_code)

# Match back to relevant stocks
relevant_stocks_out <- relevant_stocks |>
  dplyr::select(stockid, sci_name = scientificname, name = commonname, region, tax_group, worms_id) |>
  left_join(catch, by = "stockid") |>
  left_join(biomass, by = "stockid") |>
  left_join(b_v_bmsy, by = "stockid") |>
  left_join(msy, by = "stockid") |>
  left_join(f_v_fmsy, by = "stockid") |>
  dplyr::filter(!is.na(catch)) # remove entries missing all values

## Make aggregate table by species ---
ram_species_table <- relevant_stocks_out |>
  mutate(c_BvBmsy = ifelse(!is.na(BvBmsy), catch, NA),
         c_FvFmsy = ifelse(!is.na(FvFmsy), catch, NA)) |>
  group_by(sci_name, name) |>
  summarize(med_black_sea = ifelse(any(region == "Mediterranean-Black Sea"), "✓", ""),
            ne_atlantic = ifelse(any(region %in% c("European Union", "Europe non EU")), "✓", ""),
            catch = sum(catch, na.rm = T),
            B = sum(B, na.rm = T),
            BvBmsy = weighted.mean(BvBmsy, c_BvBmsy, na.rm = T),
            FvFmsy = weighted.mean(FvFmsy, c_FvFmsy, na.rm = T),
            msy = sum(msy, na.rm = T)) |>
  ungroup() |>
  mutate_if(is.numeric, ~ifelse(is.nan(.), NA, .)) |>
  mutate_at(vars(c(B,msy)), ~ifelse(. == 0, NA, .)) |>
  arrange(sci_name) |>
  left_join(fb_lh, by = "sci_name")

# Save
write_csv(ram_species_table |>
            select(-catch) |>
            mutate_at(vars(c("B", "BvBmsy", "FvFmsy", "r", "K")), ~round(., 2)),
          file.path(eu_project_dir, "data", "02-processed", "stock", "species_list_RLSADB.csv"))

# Biomass: Costello et al. (2016) "upsides" database ---------------------------
# For species not assessed by RAM, we'll use estimates of biomass from the Costello et al. (2016) database

# Country lookup table
country_names <- countrycode::countrycode(c(eu_states_iso3, other_states_iso3, eu_territories_iso3, other_territories_iso3),
                                          "iso3c", "country.name")

# Load raw data and filter for relevant countries fishing in Europe
upsides_data_raw <- read_csv(file.path(eu_project_dir, "data", "01-raw", "stock", "upsides_unlumped_data.csv")) %>%
  janitor::clean_names() %>%
  dplyr::filter(country %in% country_names) %>%
  dplyr::filter(region_fao %in% c(27, 37))
  
# Remove certain types of species not relevant to bottom trawl fisheries
upsides_species_table <- upsides_data_raw  %>%
  dplyr::filter(year == 2012) |> # max historic year for this database
  dplyr::filter(sci_name %in% sau_top_bt_species$scientific_name) |>
  mutate(c_BvBmsy = ifelse(!is.na(bv_bmsy), catch, NA),
         c_FvFmsy = ifelse(!is.na(fv_fmsy), catch, NA),
         c_g = ifelse(!is.na(g), catch, NA)) |>
  group_by(sci_name) |>
  summarize(med_black_sea = ifelse(any(region_fao == 37), "✓", ""),
            ne_atlantic = ifelse(any(region_fao == 27), "✓", ""),
            catch = sum(catch, na.rm = T),
            B = sum(biomass, na.rm = T),
            BvBmsy = weighted.mean(bv_bmsy, c_BvBmsy, na.rm = T),
            FvFmsy = weighted.mean(fv_fmsy, c_FvFmsy, na.rm = T),
            msy = sum(msy, na.rm = T),
            r = weighted.mean(g, c_g, na.rm = T),
            K = sum(k, na.rm = T)) |>
  ungroup() |>
  arrange(sci_name)

write_csv(upsides_species_table |> 
            select(-catch) |>
            mutate_at(vars(c("B", "BvBmsy", "FvFmsy", "r", "K")), ~ round(., 2)), 
          file.path(eu_project_dir, "data", "02-processed", "stock", "species_list_Costello_et_al_2016.csv"))

# Combine ----------------------------------------------------------------------
species_list_out <- sau_top_bt_species |>
  distinct(sci_name = scientific_name, sau_name = common_name, group_commercial = commercial_group, catch = tonnes, rank_catch, frac_catch = frac_tot_tonnes) |>
  left_join(ram_species_table |> 
              dplyr::select(-catch, -ne_atlantic, -med_black_sea), by = "sci_name") |>
  PristineSeasR::coalesce_join(upsides_species_table |> 
                                 dplyr::select(-catch, -ne_atlantic, -med_black_sea), by = "sci_name", keep = T) |>
  left_join(upsides_species_table |> 
              rename_at(vars(c("B", "BvBmsy", "FvFmsy", "msy", "r", "K")), ~paste0(., "_alt")) |>
              dplyr::select(-catch, -ne_atlantic, -med_black_sea), by = "sci_name")

# How many species do we have biomass estimates for? - 35
length(species_list_out$sci_name[!is.na(species_list_out$B)])  

# How much of the total catch do those 35 make up - 71.07%
sum(species_list_out$frac_catch[!is.na(species_list_out$B)])*100  

# Aggregate Characteristics ----------------------------------------------------

# We're going to create an aggregate "trawlfish" stock using this information
# For the reference case scenario, use upsides 
bio_data_ref <- species_list_out %>%
  mutate(c_r = ifelse(!is.na(r_alt), catch, NA),
         c_BvBmsy = ifelse(!is.na(BvBmsy_alt), catch, NA),
         c_FvFmsy = ifelse(!is.na(FvFmsy_alt), catch, NA)) |>
  summarize(catch = sum(catch, na.rm = T)/0.7107,
            biomass = sum(B_alt, na.rm = T)/0.7107,
            BvBmsy = weighted.mean(BvBmsy_alt, c_BvBmsy, na.rm = T),
            FvFmsy = weighted.mean(FvFmsy_alt, c_FvFmsy, na.rm = T),
            r = weighted.mean(r_alt, c_r, na.rm = T),
            K = sum(K_alt, na.rm = T)/0.7107) |>
  mutate(BvK = biomass/K) |>
  mutate(scenario = "REF")

# For the alternative scenario, only use RAM 
bio_data_alt <- species_list_out %>%
  mutate(c_r = ifelse(!is.na(r), catch, NA),
         c_BvBmsy = ifelse(!is.na(BvBmsy), catch, NA),
         c_FvFmsy = ifelse(!is.na(FvFmsy), catch, NA)) |>
  summarize(catch = sum(catch, na.rm = T)/0.7107,
            biomass = sum(B, na.rm = T)/0.7107,
            BvBmsy = weighted.mean(BvBmsy, c_BvBmsy, na.rm = T),
            FvFmsy = weighted.mean(FvFmsy, c_FvFmsy, na.rm = T),
            r = weighted.mean(r, c_r, na.rm = T),
            K = sum(K, na.rm = T)/0.7107) |>
  mutate(BvK = biomass/K) |>
  mutate(scenario = "ALT")

bio_dat_out <- bind_rows(bio_data_ref, bio_data_alt) |>
  relocate(scenario, .before = 1) 

write_csv(bio_dat_out |>
            dplyr::select(-catch) |>
            mutate_at(vars(c(BvBmsy, FvFmsy, r, K, BvK)), ~round(., 2)) |>
            mutate_at(vars(c(biomass, K)), ~round(./1e6, 2)), 
          file.path(eu_project_dir, "data", "02-processed", "stock", "bio_data_by_scenario_summary.csv"))
write_rds(bio_dat_out, file.path(eu_project_dir, "data", "02-processed", "stock", "bio_data_all_scenarios.rds"))

# Summarize --------------------------------------------------------------------

# Kobe plots
kobe_plot_ref <- species_list_out |>
  ggplot()+
  annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1, fill = "yellow", alpha = 0.4)+
  annotate("rect", xmin = 1, xmax = 6, ymin = 0, ymax = 1, fill = "green", alpha = 0.4)+
  annotate("rect", xmin = 0, xmax = 1, ymin = 1, ymax = 6, fill = "red", alpha = 0.4)+
  annotate("rect", xmin = 1, xmax = 6, ymin = 1, ymax = 6, fill = "orange", alpha = 0.4)+
  geom_point(aes(x = BvBmsy, y = FvFmsy, size = catch/1e6, color = group_commercial), alpha = 0.6)+
  geom_point(data = bio_data_ref, aes(x = BvBmsy, y = FvFmsy, size = catch/1e6), fill = "grey3", alpha = 0.6)+
  ggthemes::theme_fivethirtyeight()+
  scale_x_continuous(breaks = seq(0,6, by = 1), limits = c(0,6), oob = scales::squish, expand = c(0,0))+
  scale_y_continuous(breaks = seq(0,6, by = 1), limits = c(0,6), expand = c(0,0))+
  scale_size(limits = c(0, 15))+
  labs(size = "Catch (million mt)", color = "", x = "BvBmsy", y = "UvUmsy")+
  theme(axis.title = element_text(),
        rect = element_rect(fill = "transparent"))

ggsave(file.path(eu_project_dir, "figures", "02-data-prep", "stock", "kobe_plot_species_REF.png"), 
       width = 7.5, height = 8)

kobe_plot_alt <- species_list_out |>
  ggplot()+
  annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1, fill = "yellow", alpha = 0.4)+
  annotate("rect", xmin = 1, xmax = 6, ymin = 0, ymax = 1, fill = "green", alpha = 0.4)+
  annotate("rect", xmin = 0, xmax = 1, ymin = 1, ymax = 6, fill = "red", alpha = 0.4)+
  annotate("rect", xmin = 1, xmax = 6, ymin = 1, ymax = 6, fill = "orange", alpha = 0.4)+
  geom_point(aes(x = BvBmsy_alt, y = FvFmsy_alt, size = catch/1e6, color = group_commercial), alpha = 0.6)+
  geom_point(data = bio_data_alt, aes(x = BvBmsy, y = FvFmsy, size = catch/1e6), fill = "grey3", alpha = 0.6)+
  ggthemes::theme_fivethirtyeight()+
  scale_x_continuous(breaks = seq(0,6, by = 1), limits = c(0,6), oob = scales::squish, expand = c(0,0))+
  scale_y_continuous(breaks = seq(0,6, by = 1), limits = c(0,6), expand = c(0,0))+
  scale_size(limits = c(0, 15))+
  labs(size = "Catch (million mt)", color = "", x = "BvBmsy", y = "UvUmsy")+
  theme(axis.title = element_text(),
        rect = element_rect(fill = "transparent"))

ggsave(file.path(eu_project_dir, "figures", "02-data-prep", "stock", "kobe_plot_species_ALT.png"), 
       width = 7.5, height = 8)

kobe_combined <- (kobe_plot_ref + kobe_plot_alt) /
  guide_area() +
  plot_layout(widths = c(1,1), heights = c(1, 0.3), guides = "collect", axes = "collect") +
  plot_annotation(tag_levels = "A")

ggsave(file.path(eu_project_dir, "figures", "02-data-prep", "stock", "kobe_plot_species_combined.png"), 
       width = 8, height = 5.5)
ggsave(file.path(eu_project_dir, "figures", "03-main", "paper", "figS16.png"), 
       width = 8, height = 5.5)
