### ----------------------------------------------------------------------------
### Define Fleets and Prep Model Inputs
### Version 1: Aggregate Fleet + Aggregate Stock
### ----------------------------------------------------------------------------

## Profits
# p_ex_t: Ex-vessel price (single value or timeseries per fleet) [$]
# q: Catchability (single value per fleet) [kWh^-1]
# E_t: Total effort for the fleet (timeseries per fleet)
# B_t: Total biomass (timeseries)
# phi: Fraction of biomass accessible to the fleet (single value per fleet)
# subs_t: Total subsidies provided to the fleet (timseries per fleet)

## Costs
# frac_total_costs: Fraction that fuel and labor make up of total costs (single value per fleet)
# T_t: Time spent at sea (Timeseries by position + vessel, by vessel, or by fleet)
# mu: Fuel consumption (Timeseries by postion + vessel, by vessel, or by fleet)
# p_fuel_t: Price of fuel (timeseries)
# KW: Total Engine power (timeseries by vessel or by fleet)
