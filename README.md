# DPE

Import NSW air quality and meteorological data straight into
[openair](https://openair-project.github.io/book/).

DPE is an R client for the **NSW Air Quality API**, run by the NSW Department of
Climate Change, Energy, the Environment and Water (DCCEEW; formerly DPE/DPIE).
Name a site and a period and you get hourly data with one column per pollutant
or met variable, laid out the way openair and
[worldmet](https://openair-project.github.io/worldmet/) expect.

## Installation

```r
# install.packages("remotes")
remotes::install_github("jenright-git/DPE")
```

## Quick start

```r
library(DPE)
library(openair)

# Everything Rozelle measures in 2018: pollutants and meteorology
aq <- import_dpe("Rozelle", year = 2018)

polarPlot(aq, pollutant = "pm10")
timeVariation(aq, pollutant = c("no2", "o3"))
windRose(aq)
```

The result looks like this:

```
# A tibble: 8,760 x 20
  date                site     code latitude longitude    ws    wd    sd air_temp    rh  rain solar  pm10  pm25 ...
  <dttm>              <chr>   <int>    <dbl>     <dbl> <dbl> <dbl> <dbl>    <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
1 2018-01-01 00:00:00 ROZELLE    39    -33.9      151.  ...
```

- `date` is a `POSIXct` marking the **start** of each hour, in AEST (fixed
  UTC+10, as NSW reports year-round; no daylight-saving gaps).
- `site` is the site name, `code` the numeric site ID; `latitude` / `longitude`
  locate it.
- Meteorology comes first (`ws`, `wd`, `sd`, `air_temp`, `rh`, `rain`,
  `solar`), then pollutants (`pm10`, `pm25`, `neph`, `o3`, `no`, `no2`, `co`,
  `so2`, ...). Parameters a site doesn't measure are absent.
- Units are kept in `attr(aq, "units")`.

## Choosing sites

```r
get_sites()                        # every site: ID, name, coordinates, region
nearest_sites(-32.93, 151.78)      # the 5 nearest a point (here Newcastle)

import_dpe(c("Rozelle", 336), year = 2018)   # names and IDs can be mixed
```

Names are matched case-insensitively. An exact name wins; otherwise a unique
part of a name is enough (`"Rozel"` finds `ROZELLE`), and an ambiguous one
lists the candidates.

### Maps

With the suggested packages [mapgl](https://walker-data.com/mapgl/) and
[sf](https://r-spatial.github.io/sf/) installed, the sites can be explored on
an interactive map:

```r
map_sites()                        # every site
map_nearest(-32.93, 151.78)        # the 5 nearest a point, numbered by rank
```

Click a station for its ID, region, coordinates and the parameters it is
measuring now. Stations with no current data (mostly closed sites) are grey.

## Choosing dates

Use `year` for whole years, or `start` / `end`. Both ends are **inclusive**, and
a bound can be as coarse or fine as you like:

| You write | You get |
|---|---|
| `year = 2018` | 1 Jan - 31 Dec 2018 |
| `year = 2015:2020` | six whole years |
| `start = "2018-06", end = "2018-08"` | 1 June - 31 August 2018 |
| `start = "15/06/2018", end = "2018-06-30"` | 15 - 30 June 2018 (dd/mm/yyyy or yyyy-mm-dd) |
| `start = "2024"` | 1 Jan 2024 to today |
| `start = as.Date(...)`, `as.POSIXct(...)` | as given |

Long periods are downloaded in chunks of up to a year, with a progress bar. If
one chunk fails, the rest are still returned with a warning.

## Choosing pollutants

`pollutant = "all"` (the default) downloads everything. Narrow it with the
groups `"met"` and `"aq"`, or name parameters the openair way or by API code:

```r
import_dpe("Rozelle", year = 2018, pollutant = "met")
import_dpe("Rozelle", year = 2018, pollutant = c("pm10", "pm25", "ws", "wd"))
import_dpe("Rozelle", year = 2018, pollutant = c("met", "PM2.5"))
```

| openair name | API code | Parameter |
|---|---|---|
| `ws`, `wd`, `sd` | `WSP`, `WDR`, `SD1` | Wind speed, direction, sigma-theta |
| `air_temp`, `rh` | `TEMP`, `HUMID` | Temperature, relative humidity |
| `rain`, `solar` | `RAIN`, `SOLAR` | Rainfall, solar radiation |
| `pm10`, `pm25` | `PM10`, `PM2.5` | Particulate matter |
| `pm10d`, `pm25d`, `tspd` | `PM10d`, `PM2.5d`, `TSPd` | Dustwatch particles |
| `neph` | `NEPH` | Nephelometer (visibility) |
| `o3`, `no`, `no2`, `co`, `so2`, `nh3` | `OZONE`, `NO`, `NO2`, `CO`, `SO2`, `NH3` | Gases |

## Averaging (by openair)

The API supplies hourly averages. Coarser averages are calculated by
`openair::timeAverage()`, so wind direction is vector-averaged and data-capture
thresholds are available:

```r
daily <- import_dpe("Rozelle", year = 2018, avg.time = "day", data.thresh = 75)
monthly_max <- import_dpe("Rozelle", year = 2018, pollutant = "pm10",
                          avg.time = "month", statistic = "max")
```

Any further `timeAverage()` argument can be passed the same way. Rainfall is
always **summed**, whatever `statistic` the other columns use, so daily `rain`
is the daily total alongside daily mean PM10 and wind. The same averaging is
available on data you already have via `time_average_rain_sum()`:

```r
aq <- import_dpe("Rozelle", year = 2018)
# Daily means; rain = daily totals
daily <- time_average_rain_sum(aq, "day", data.thresh = 75)
# Monthly maxima; rain = monthly totals
monthly <- time_average_rain_sum(aq, "month", statistic = "max")
# Plain openair behaviour: mean hourly rain
time_average_rain_sum(aq, "day", sum.vars = NULL)
```

`sum.vars` (default `"rain"`) names the columns that are always summed. A
period with no rain data is `NA`, not 0; with `data.thresh`, a period above the
threshold is the sum of the measured hours.

## Units

NSW reports gases in pphm. Convert on import or afterwards:

```r
aq <- import_dpe("Rozelle", year = 2018, units = c(o3 = "ppb", no2 = "ppb"))
aq <- convert_units(aq, co = "mg/m3", air_temp = "degF")
```

Mass <-> mixing-ratio conversions use each gas's molar mass at 25 degC and
101.325 kPa (configurable); impossible conversions, such as PM2.5 to ppb, are
errors.

## gRs

`as_grs()` reshapes the data into the long layout used by the gRs package:

```r
daily <- import_dpe("Rozelle", year = 2015:2020, pollutant = "aq", avg.time = "day")
gRs::summary_stats(as_grs(daily))
```

## Lower-level functions

| Function | Purpose |
|---|---|
| `get_observations()` | Long-format download using the API's own codes; also the API's official statistics (daily maximums, rolling averages, exceedance counts, Air Quality Categories) and current real-time data (`current = TRUE`) |
| `as_openair()` | Reshape `get_observations()` output to the wide openair layout |
| `get_parameters()` | Every parameter and its valid category / subcategory / frequency |
| `get_sites()` | Every monitoring site |

```r
# Official ozone daily maximums for 2018
get_observations("Chullora", "OZONE", year = 2018,
                 categories = "Maximums", subcategories = "Daily")
```

Site and parameter lists are cached for the R session; pass `refresh = TRUE` to
refetch.

## Notes

- Requests to the API carry a large fixed cost, mostly for the pollutant
  parameters: a year of everything for one site takes about a minute and a
  half, and meteorology alone is much faster.
- The API documentation is at <https://data.airquality.nsw.gov.au/docs/index.html>.

## License

MIT. Air quality data is (c) State of NSW, licensed under CC BY 4.0.
