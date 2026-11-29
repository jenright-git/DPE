# The main, openair-ready download: `import_dpe()`.

# Meteorological parameter codes; everything else with hourly averages is
# treated as an air pollutant.
.met_codes <- c("WSP", "WDR", "SD1", "TEMP", "HUMID", "RAIN", "SOLAR")

# The codes with an hourly-average series (get_ParameterDetails: Averages /
# Hourly / Hourly average), in the column order used for wide output:
# meteorology first, as in worldmet, then particles and gases. Used when the
# live parameter list can't be fetched, and by `.sort_params()`.
.hourly_params <- c(
  "WSP", "WDR", "SD1", "TEMP", "HUMID", "RAIN", "SOLAR",
  "PM10", "PM2.5", "PM10d", "PM2.5d", "TSPd", "NEPH",
  "OZONE", "NO", "NO2", "CO", "SO2", "NH3"
)

# Every parameter code the API publishes as an hourly average.
.hourly_codes <- function() {
  p <- tryCatch(get_parameters(), error = function(e) NULL)
  needed <- c("parameter_code", "category", "subcategory", "frequency")
  if (is.null(p) || !all(needed %in% names(p))) {
    return(.hourly_params)
  }
  hourly <- p$category == "Averages" & p$subcategory == "Hourly" &
    p$frequency == "Hourly average"
  codes <- unique(p$parameter_code[hourly & !is.na(hourly)])
  if (length(codes) == 0L) .hourly_params else codes
}

# Resolve `pollutant` to API parameter codes. Accepts the groups "all", "met"
# and "aq", API codes ("PM2.5", "WSP") and openair names ("pm25", "ws"), all
# case-insensitively. Returns the codes plus those named explicitly (not via a
# group), so missing data can be reported for just those.
.resolve_pollutants <- function(pollutant) {
  if (!is.character(pollutant) || length(pollutant) == 0L || anyNA(pollutant)) {
    rlang::abort('`pollutant` must be a character vector, e.g. "all", "met" or c("pm25", "ws").')
  }
  available <- .hourly_codes()
  oa_names <- .openair_colname(available)

  codes <- character(0)
  explicit <- character(0)
  for (p in pollutant) {
    key <- tolower(trimws(p))
    if (key == "all") {
      codes <- c(codes, available)
    } else if (key == "met") {
      codes <- c(codes, intersect(.met_codes, available))
    } else if (key == "aq") {
      codes <- c(codes, setdiff(available, .met_codes))
    } else {
      hit <- available[tolower(available) == key]
      if (length(hit) == 0L) hit <- available[oa_names == .clean_name(key)]
      if (length(hit) == 0L) {
        rlang::abort(sprintf(
          'Unknown pollutant "%s". Use "all", "met", "aq" or any of: %s.',
          p, paste(sprintf("%s (%s)", oa_names, available), collapse = ", ")
        ))
      }
      codes <- c(codes, hit)
      explicit <- c(explicit, hit)
    }
  }
  list(codes = unique(codes), explicit = unique(explicit))
}

#' Import NSW air quality and meteorological data, ready for openair
#'
#' The main download function. Give it one or more monitoring sites and a
#' period, and it returns hourly data with one column per pollutant or
#' meteorological variable, named and laid out the way \pkg{openair} and
#' \pkg{worldmet} expect, so the result goes straight into
#' `openair::polarPlot()`, `openair::timeVariation()`, `openair::windRose()`
#' and friends.
#'
#' By default everything the site measures is downloaded: air pollutants (PM10,
#' PM2.5, ozone, NO2, ...) and meteorology (wind, temperature, humidity, rain,
#' solar radiation). Parameters a site does not measure are simply absent.
#'
#' The API supplies hourly averages; any coarser averaging is done by
#' [time_average_rain_sum()] (set `avg.time`), which uses `openair::timeAverage()` so
#' wind direction is averaged as a vector and data-capture thresholds work via
#' `data.thresh`. Rainfall is always summed, so daily `rain` is the daily total
#' while the other columns use `statistic` (mean by default).
#'
#' @param site Sites to download, as numeric site IDs and/or site names (mixed
#'   freely; names are matched case-insensitively). See [get_sites()] and
#'   [nearest_sites()].
#' @param year One or more whole calendar years, e.g. `2018` or `2015:2020`.
#'   Use either `year` or `start` / `end`.
#' @param start,end Start and end of the period. Each may be a year (`2018`),
#'   a month (`"2018-06"` or `"06/2018"`), a day (`"2018-06-15"` or
#'   `"15/06/2018"`), a `Date` or a `POSIXct`. A start means the first day of
#'   the period it names and an end the last day, so
#'   `start = "2018-06", end = "2018-08"` covers June to August inclusive.
#'   `end` defaults to today.
#' @param pollutant What to download: `"all"` (default) for every pollutant
#'   and meteorological variable, `"met"` for meteorology only, `"aq"` for air
#'   pollutants only, or a vector of individual parameters named either the
#'   openair way (`"pm25"`, `"o3"`, `"ws"`, `"air_temp"`) or by API code
#'   (`"PM2.5"`, `"OZONE"`, `"WSP"`, `"TEMP"`). Groups and names can be mixed,
#'   e.g. `c("met", "pm10")`.
#' @param avg.time Optional averaging period passed to [time_average_rain_sum()], e.g.
#'   `"day"`, `"month"`, `"year"`. `NULL` (default) returns the hourly data.
#' @param units Optional named vector of target units, passed to
#'   [convert_units()], e.g. `c(o3 = "ppb", no2 = "ppb")`. Columns that were
#'   not downloaded are skipped with a warning.
#' @param progress Logical. Show a progress bar when downloading several
#'   years? Defaults to `TRUE` in interactive sessions.
#' @param ... Further arguments to [time_average_rain_sum()] when `avg.time` is set,
#'   e.g. `data.thresh = 75`, `statistic = "max"` or `sum.vars = NULL`.
#'
#' @return A [tibble][tibble::tibble] with columns `date` (a `POSIXct` marking
#'   the start of each period, in AEST, fixed UTC+10), `site` (site name),
#'   `code` (numeric site ID), `latitude`, `longitude`, then one column per
#'   parameter, e.g. `ws`, `wd`, `sd`, `air_temp`, `rh`, `rain`, `solar`,
#'   `pm10`, `pm25`, `o3`, `no`, `no2`, `co`, `so2`, `nh3`, `neph`. The units
#'   of each parameter column are stored in `attr(x, "units")`.
#'
#' @seealso [get_observations()] for the long-format download and the API's
#'   own statistics (daily maximums, exceedances, Air Quality Categories);
#'   [time_average_rain_sum()]; [convert_units()]; [as_grs()].
#'
#' @examples
#' \dontrun{
#' # A year of everything Rozelle measures
#' aq <- import_dpe("Rozelle", year = 2018)
#' openair::polarPlot(aq, pollutant = "pm10")
#'
#' # Meteorology only, two sites, June to August
#' met <- import_dpe(c("Rozelle", "Chullora"), start = "2018-06", end = "2018-08",
#'                   pollutant = "met")
#' openair::windRose(met, type = "site")
#'
#' # Daily means (rain as daily totals) with at least 75% data capture, ozone in ppb
#' daily <- import_dpe("Rozelle", year = 2018, pollutant = c("o3", "pm25", "ws", "wd"),
#'                     avg.time = "day", data.thresh = 75, units = c(o3 = "ppb"))
#' }
#' @export
import_dpe <- function(site,
                       year = NULL,
                       start = NULL,
                       end = NULL,
                       pollutant = "all",
                       avg.time = NULL,
                       units = NULL,
                       progress = rlang::is_interactive(),
                       ...) {
  # Validate the period here so errors name this function's arguments.
  chunks <- .date_chunks(year, start, end)
  pols <- .resolve_pollutants(pollutant)

  obs <- if (!is.null(year)) {
    get_observations(site, pols$codes, year = year, progress = progress)
  } else {
    get_observations(site, pols$codes,
                     start_date = chunks$start[1],
                     end_date = chunks$end[nrow(chunks)],
                     progress = progress)
  }

  aq <- as_openair(obs)

  missing <- setdiff(.openair_colname(pols$explicit), names(aq))
  if (nrow(aq) > 0L && length(missing) > 0L) {
    rlang::warn(sprintf(
      "No data was returned for: %s. The site(s) may not measure it in this period.",
      paste(missing, collapse = ", ")
    ))
  }

  if (!is.null(units)) {
    aq <- .convert_present(aq, units)
  }
  if (!is.null(avg.time) && nrow(aq) > 0L) {
    aq <- time_average_rain_sum(aq, avg.time, ...)
  }
  aq
}

# Apply convert_units() to the requested columns that exist, warning about the
# ones that weren't downloaded rather than failing the whole import.
.convert_present <- function(aq, units) {
  units <- unlist(units)
  if (!is.character(units) || is.null(names(units))) {
    rlang::abort('`units` must be a named vector, e.g. c(o3 = "ppb").')
  }
  absent <- setdiff(names(units), names(aq))
  if (length(absent) > 0L) {
    rlang::warn(sprintf(
      "Skipping unit conversion for column(s) not in the data: %s.",
      paste(absent, collapse = ", ")
    ))
  }
  present <- units[names(units) %in% names(aq)]
  if (length(present) == 0L) {
    return(aq)
  }
  convert_units(aq, present)
}
