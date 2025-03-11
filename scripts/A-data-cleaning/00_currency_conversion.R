# Script to prepare tables for converting between currencies historically (USD/EUR)
# Sys.setenv("EXCHANGERATEHOST_ACCESS_KEY"="01e4ae3eedad0f596ce820f3a83f4411")

# Historical exchange rates (USD to EUR)
usd_to_eur_daily <- historical_exchange_rates("USD", to = "EUR",
                                              start_date = "2016-01-01", end_date = "2021-12-31")

# Get annual average rates
usd_to_eur_annual <- usd_to_eur_daily