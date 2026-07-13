# DPE

An R client for the New South Wales **Department of Planning, Industry and
Environment (DPIE) Air Quality API**. It lets you download air quality and
meteorological observations by selecting monitoring stations (by ID **or**
name), pollutants and a date range, and returns an analysis-ready tibble.

The API is documented in the *Air Quality Application Programming Interface
(API) User Guide* and exposed at
<https://data.airquality.nsw.gov.au/docs/index.html>.

## Installation

```r
# install.packages("remotes")
remotes::install_github("jenright-git/DPE")
```

Requires R (>= 4.1) and depends on [httr2](https://httr2.r-lib.org),
[tibble](https://tibble.tidyverse.org) and [rlang](https://rlang.r-lib.org).

## Functions

All data-fetching functions use the `get_` prefix, mirroring the API's own
endpoint names.

| Function | API endpoint | Purpose |
|---|---|---|
| `get_sites()` | `get_SiteDetails` | List monitoring sites (id, name, coordinates, region) |
| `get_parameters()` | `get_ParameterDetails` | List parameters and their valid category/subcategory/frequency combinations |
| `get_observations()` | `get_Observations` | Download observations |

## Usage

```r
library(DPE)

# What sites and pollutants are available?
get_sites()
get_parameters()

# Historical hourly PM10 for two sites - one chosen by name, one by ID
obs <- get_observations(
  sites      = c("Rozelle", 336),
  parameters = "PM10",
  start_date = "2018-12-05",
  end_date   = "2018-12-06"
)

# Multiple pollutants over a date range
get_observations(
  sites      = "Rozelle",
  parameters = c("PM2.5", "OZONE"),
  start_date = as.Date("2023-01-01"),
  end_date   = as.Date("2023-01-31")
)

# Current real-time hourly data (dates are ignored)
get_observations(sites = "Rozelle", parameters = "PM2.5", current = TRUE)
```

### Choosing categories

By default `get_observations()` returns **hourly averages**. To request other
statistics - daily averages, daily maximums, site or regional Air Quality
Categories, etc. - override `categories`, `subcategories` and (optionally)
`frequency`. Use `get_parameters()` to find valid combinations.

```r
# Daily maximum values
get_observations(
  sites         = "Rozelle",
  parameters    = "OZONE",
  start_date    = "2023-01-01",
  end_date      = "2023-01-31",
  categories    = "Maximums",
  subcategories = "Daily"
)
```

## Output

`get_observations()` returns a tibble with one row per observation:

| Column | Description |
|---|---|
| `site_id`, `site_name` | Monitoring site |
| `date` | `POSIXct` at the **start** of the averaging hour, AEST (fixed UTC+10) |
| `hour`, `hour_description` | Raw hour fields from the API |
| `parameter_code`, `parameter_description`, `units` | The measured parameter |
| `category`, `subcategory`, `frequency` | Statistic descriptors |
| `value` | The recorded/calculated value |
| `air_quality_category` | Good / Fair / Poor / Very Poor / Extremely Poor |
| `determining_pollutant` | Pollutant that determined the AQC (where applicable) |

### Works with openair

The timestamp column is named `date` and stored as `POSIXct` in a single fixed
timezone (AEST, UTC+10, no daylight saving) - exactly the convention the
[openair](https://davidcarslaw.github.io/openair/) package expects. Results
drop straight into openair for analysis and plotting:

```r
obs <- get_observations(
  sites      = "Rozelle",
  parameters = c("PM2.5", "NO2"),
  start_date = "2023-01-01",
  end_date   = "2023-01-31"
)

library(openair)
timeVariation(obs, pollutant = "value")     # diurnal / weekly patterns
timeAverage(obs, avg.time = "day")          # daily means
selectByDate(obs, month = 1)                # date filtering
```

## Notes

- Site details are cached per R session; pass `refresh = TRUE` to `get_sites()`
  or `get_parameters()` to force a refresh.
- Unknown parameter codes produce a warning (not an error), so a transient
  reference-data mismatch never blocks a download.

## License

MIT. Air quality data is © State of NSW and the Department of Planning,
Industry and Environment, licensed under CC BY 4.0.
