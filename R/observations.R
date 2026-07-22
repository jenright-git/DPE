#' Download air quality observations
#'
#' Downloads air quality and meteorological observations from the DPIE Air
#' Quality API (`get_Observations` endpoint). Stations may be selected by numeric
#' site ID or by site name (see [get_sites()]), and pollutants by their parameter
#' code (see [get_parameters()]).
#'
#' By default the function requests hourly averages (`categories = "Averages"`,
#' `subcategories = "Hourly"`). Other combinations - daily averages, maximums,
#' site/regional Air Quality Categories, and so on - can be requested by
#' overriding `categories`, `subcategories` and `frequency`; consult
#' [get_parameters()] for the valid combinations.
#'
#' @param sites Sites to download, as a vector of numeric site IDs and/or
#'   character site names (the two may be mixed). Names are matched
#'   case-insensitively against [get_sites()].
#' @param parameters Character vector of pollutant / parameter codes, e.g.
#'   `"PM10"` or `c("PM2.5", "OZONE")`. Valid codes include `CO`, `NEPH`, `NH3`,
#'   `NO`, `NO2`, `OZONE`, `SO2`, `PM10`, `PM10d`, `PM2.5`, `PM2.5d`, `TSPd`,
#'   `HUMID`, `RAIN`, `SOLAR`, `TEMP`, `SD1`, `WDR`, `WSP`.
#' @param start_date,end_date Start and end of the query period, as `Date`
#'   objects or `"YYYY-MM-DD"` strings. Required unless `current = TRUE`.
#' @param categories,subcategories Character vectors selecting the statistical
#'   category and time period. Defaults give hourly averages.
#' @param frequency Optional character vector further restricting the frequency
#'   (e.g. `"Hourly average"`). When `NULL` (default) it is omitted from the
#'   query, returning all frequencies for the chosen category/subcategory.
#' @param current Logical. If `TRUE`, ignore the dates and return the current
#'   real-time hourly observations for the selected sites and parameters.
#'
#' @return A [tibble][tibble::tibble] with one row per observation and columns:
#'   `site_id`, `site_name`, `latitude`, `longitude`, `date`, `hour`,
#'   `hour_description`, `parameter_code`, `parameter_description`, `units`,
#'   `category`, `subcategory`, `frequency`, `value`, `air_quality_category` and
#'   `determining_pollutant`. `latitude` and `longitude` are the site's
#'   coordinates (looked up from [get_sites()]), so the result carries the
#'   spatial reference needed by openair mapping functions. `date` is a
#'   `POSIXct` naming the **start** of the
#'   averaging hour in Australian Eastern Standard Time (fixed UTC+10, no
#'   daylight saving) - the column name and convention expected by the
#'   \pkg{openair} package, so the result can be passed straight to
#'   `openair::timeVariation()`, `openair::timeAverage()`, and similar.
#'
#' @examples
#' \dontrun{
#' # Historical PM10 for two sites, selecting one by name and one by ID
#' get_observations(
#'   sites      = c("Rozelle", 336),
#'   parameters = "PM10",
#'   start_date = "2018-12-05",
#'   end_date   = "2018-12-06"
#' )
#'
#' # Current real-time PM2.5
#' get_observations(sites = "Rozelle", parameters = "PM2.5", current = TRUE)
#' }
#' @export
get_observations <- function(sites,
                             parameters,
                             start_date = NULL,
                             end_date = NULL,
                             categories = "Averages",
                             subcategories = "Hourly",
                             frequency = NULL,
                             current = FALSE) {
  site_ids <- .resolve_sites(sites)

  if (missing(parameters) || length(parameters) == 0L) {
    rlang::abort("`parameters` must contain at least one parameter code.")
  }
  parameters <- as.character(parameters)
  .validate_parameters(parameters)

  if (isTRUE(current)) {
    records <- .aq_post("get_Observations", "")
  } else {
    if (is.null(start_date) || is.null(end_date)) {
      rlang::abort("`start_date` and `end_date` are required unless `current = TRUE`.")
    }
    body <- list(
      Parameters    = as.list(parameters),
      Sites         = as.list(as.integer(site_ids)),
      StartDate     = .coerce_date(start_date, "start_date"),
      EndDate       = .coerce_date(end_date, "end_date"),
      Categories    = as.list(as.character(categories)),
      Subcategories = as.list(as.character(subcategories))
    )
    if (!is.null(frequency)) {
      body$Frequency <- as.list(as.character(frequency))
    }
    records <- .aq_post("get_Observations", body)
  }

  obs <- .flatten_observations(records)

  if (isTRUE(current)) {
    # The empty-body request returns current observations for every site and
    # parameter, so honour the caller's selection by filtering client-side.
    obs <- obs[obs$site_id %in% site_ids & obs$parameter_code %in% parameters, ,
               drop = FALSE]
  }

  obs
}

# Warn (but don't fail) when a requested parameter code is not recognised, so a
# transient API/reference mismatch never blocks a download.
.validate_parameters <- function(parameters) {
  known <- tryCatch(get_parameters()$parameter_code, error = function(e) NULL)
  if (is.null(known)) {
    return(invisible())
  }
  unknown <- setdiff(parameters, known)
  if (length(unknown) > 0L) {
    rlang::warn(sprintf(
      "Unknown parameter code(s): %s. See `get_parameters()` for valid codes.",
      paste(unknown, collapse = ", ")
    ))
  }
  invisible()
}

# Build the observations tibble column layout, used for both populated and
# empty responses so the shape is stable. The timestamp column is named `date`
# (a POSIXct) to match the openair convention, so results drop straight into
# openair functions such as timeAverage(), timeVariation() and selectByDate().
.observation_cols <- c(
  "site_id", "site_name", "latitude", "longitude", "date", "hour",
  "hour_description", "parameter_code", "parameter_description", "units",
  "category", "subcategory", "frequency", "value", "air_quality_category",
  "determining_pollutant"
)

# Flatten the parsed JSON array of observation records into a tidy tibble.
.flatten_observations <- function(records) {
  if (length(records) == 0L) {
    empty <- tibble::tibble(
      site_id = integer(), site_name = character(),
      latitude = numeric(), longitude = numeric(),
      date = .aq_posixct(character(), integer()),
      hour = integer(), hour_description = character(),
      parameter_code = character(), parameter_description = character(),
      units = character(), category = character(), subcategory = character(),
      frequency = character(), value = numeric(),
      air_quality_category = character(), determining_pollutant = character()
    )
    return(empty)
  }

  param_field <- function(name) {
    vapply(
      records,
      function(r) {
        v <- r$Parameter[[name]]
        if (is.null(v)) NA_character_ else as.character(v)
      },
      character(1)
    )
  }

  site_id  <- as.integer(.pluck_col(records, "Site_Id", NA_integer_))
  date_str <- as.character(.pluck_col(records, "Date", NA_character_))
  hour     <- as.integer(.pluck_col(records, "Hour", NA_integer_))

  site_meta <- .site_meta_for(site_id)

  out <- tibble::tibble(
    site_id               = site_id,
    site_name             = site_meta$site_name,
    latitude              = site_meta$latitude,
    longitude             = site_meta$longitude,
    date                  = .aq_posixct(date_str, hour),
    hour                  = hour,
    hour_description      = as.character(.pluck_col(records, "HourDescription", NA_character_)),
    parameter_code        = param_field("ParameterCode"),
    parameter_description = param_field("ParameterDescription"),
    units                 = param_field("Units"),
    category              = param_field("Category"),
    subcategory           = param_field("SubCategory"),
    frequency             = param_field("Frequency"),
    value                 = as.numeric(.pluck_col(records, "Value", NA_real_)),
    air_quality_category  = as.character(.pluck_col(records, "AirQualityCategory", NA_character_)),
    determining_pollutant = as.character(.pluck_col(records, "DeterminingPollutant", NA_character_))
  )

  out[.observation_cols]
}

# Look up site metadata (name and coordinates) for a vector of site IDs,
# tolerating a failed/absent site fetch by returning NA fields rather than
# erroring. Returns a list of parallel vectors so name, latitude and longitude
# are resolved from a single get_sites() match.
.site_meta_for <- function(site_id) {
  site_tbl <- tryCatch(get_sites(), error = function(e) NULL)
  n <- length(site_id)
  if (is.null(site_tbl)) {
    return(list(
      site_name = rep(NA_character_, n),
      latitude  = rep(NA_real_, n),
      longitude = rep(NA_real_, n)
    ))
  }
  idx <- match(site_id, site_tbl$site_id)
  list(
    site_name = site_tbl$site_name[idx],
    latitude  = site_tbl$latitude[idx],
    longitude = site_tbl$longitude[idx]
  )
}

# Construct an openair-style POSIXct timestamp from Date + Hour.
#
# openair marks each averaging period by its START, so the "7am - 8am"
# observation (Hour = 8) is stamped 07:00. `Hour` runs 1..24, so the start hour
# is `Hour - 1` (Hour = 1 -> 00:00, Hour = 24 -> 23:00).
#
# NSW air quality data is reported in Australian Eastern Standard Time (UTC+10)
# year-round with no daylight saving, so a fixed offset ("Etc/GMT-10", which is
# UTC+10 - the Etc/ sign is inverted) is used. This keeps a constant offset and
# avoids the DST gaps/overlaps that "Australia/Sydney" would introduce, matching
# openair's recommendation to hold air quality time series in a single timezone.
.aq_posixct <- function(date_str, hour) {
  if (length(date_str) == 0L) {
    return(as.POSIXct(character(), tz = "Etc/GMT-10"))
  }
  midnight <- as.POSIXct(paste0(date_str, " 00:00:00"), tz = "Etc/GMT-10")
  midnight + (hour - 1L) * 3600
}
