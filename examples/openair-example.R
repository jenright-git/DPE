# Quick example: DPIE Air Quality API -> openair, in a couple of lines.
# Requires network access (hits the live NSW Air Quality API).

# devtools::load_all(".")   # or: library(DPE)
library(openair)

# One call: download hourly PM2.5 + wind, already reshaped for openair.
# Columns come back openair-named and lower-cased: date, site, site_id, pm25, ws, wd.
aq <- get_openair(
  sites      = "Rozelle",
  parameters = c("PM2.5", "WSP", "WDR"),
  start_date = "2018-12-05",
  end_date   = "2018-12-12"
)

aq
attr(aq, "units")   # named units, keyed by the openair column names

# Drop straight into openair - no renaming, no reshaping needed.
polarPlot(aq, pollutant = "pm25")
pollutionRose(aq, pollutant = "pm25")
timeVariation(aq, pollutant = "pm25")


# --- Same thing in two steps, if you already have the long tibble ----------
obs <- get_observations(
  sites      = c("Rozelle", "Chullora"),
  parameters = c("PM2.5", "WSP", "WDR"),
  start_date = "2018-12-05",
  end_date   = "2018-12-12"
)
aq2 <- as_openair(obs)

# Two sites -> a `site` column, so openair can split by it.
timeVariation(aq2, pollutant = "pm25", type = "site")
