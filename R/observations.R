#' Download air quality observations (long format)
#'
#' The low-level download: observations from the NSW Air Quality API
#' (`get_Observations` endpoint), one row per site, hour and parameter, using
#' the API's own parameter codes and statistic categories. For an
#' openair-ready, one-column-per-pollutant data frame use [import_dpe()].
#'
#' Stations may be selected by numeric site ID or by site name (see
#' [get_sites()]), and pollutants by their parameter code (see
#' [get_parameters()]). By default the function requests hourly averages
#' (`categories = "Averages"`, `subcategories = "Hourly"`). The API's other
#' official statistics - daily averages, maximums, exceedance counts, site and
#' regional Air Quality Categories - can be requested by overriding
#' `categories`, `subcategories` and `frequency`; consult [get_parameters()]
#' for the valid combinations. To average hourly data yourself, use
#' `openair::timeAverage()` (or `import_dpe(avg.time = ...)`).
#'
#' Long periods are downloaded in chunks of at most a year, with a progress
#' bar. If one chunk fails among several, it is skipped with a warning and the
#' rest are returned.
#'
#' @param sites Sites to download, as a vector of numeric site IDs and/or
#'   character site names (the two may be mixed). Names are matched
#'   case-insensitively against [get_sites()].
#' @param parameters Character vector of pollutant / parameter codes, e.g.
#'   `"PM10"` or `c("PM2.5", "OZONE")`. Valid codes include `CO`, `NEPH`, `NH3`,
#'   `NO`, `NO2`, `OZONE`, `SO2`, `PM10`, `PM10d`, `PM2.5`, `PM2.5d`, `TSPd`,
#'   `HUMID`, `RAIN`, `SOLAR`, `TEMP`, `SD1`, `WDR`, `WSP`.
#' @param start_date,end_date Start and end of the query period. Each may be a
#'   year (`2018`), a month (`"2018-06"` or `"06/2018"`), a day (`"2018-06-15"`
#'   or `"15/06/2018"`), a `Date` or a `POSIXct`. A start means the first day
#'   of the period it names and an end the last day, so
#'   `start_date = "2018-06", end_date = "2018-08"` covers June to August
#'   inclusive. `end_date` defaults to today.
#' @param year Alternative to `start_date` / `end_date`: one or more whole
#'   calendar years, e.g. `2018` or `2015:2020`.
#' @param categories,subcategories Character vectors selecting the statistical
#'   category and time period. Defaults give hourly averages. Values are
#'   matched case-insensitively against [get_parameters()], and the API's
#'   spelling of the exceedance category, `"Exceedences"`, may also be written
#'   `"Exceedances"`. Unrecognised values trigger a warning, because the API
#'   returns no data for them rather than an error.
#' @param frequency Character vector further restricting the frequency (e.g.
#'   `"Hourly average"`). The default, `"auto"`, requests `"Hourly average"`
#'   for the default hourly averages - so PM10 and PM2.5 don't also return
#'   their 24-hour rolling averages - and every frequency for any other
#'   category / subcategory. `NULL` always returns every frequency.
#' @param current Logical. If `TRUE`, ignore the dates and return the current
#'   real-time hourly observations for the selected sites and parameters.
#' @param progress Logical. Show a progress bar when downloading several
#'   years? Defaults to `TRUE` in interactive sessions.
#'
#' @return A [tibble][tibble::tibble] with one row per observation and columns:
#'   `site_id`, `site_name`, `latitude`, `longitude`, `date`, `hour`,
#'   `hour_description`, `parameter_code`, `parameter_description`, `units`,
#'   `category`, `subcategory`, `frequency`, `value`, `air_quality_category` and
#'   `determining_pollutant`. `latitude` and `longitude` are the site's
#'   coordinates (looked up from [get_sites()]). `date` is a `POSIXct` naming
#'   the **start** of the averaging hour in Australian Eastern Standard Time
#'   (fixed UTC+10, no daylight saving) - the column name and convention
#'   expected by the \pkg{openair} package.
#'
#' @seealso [import_dpe()] for the openair-ready download.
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
#' # A whole year of ozone daily maximums (an official API statistic)
#' get_observations("Chullora", "OZONE", year = 2018,
#'                  categories = "Maximums", subcategories = "Daily")
#'
#' # Current real-time PM2.5
#' get_observations(sites = "Rozelle", parameters = "PM2.5", current = TRUE)
#' }
#' @export
get_observations <- function(sites,
                             parameters,
                             start_date = NULL,
                             end_date = NULL,
                             year = NULL,
                             categories = "Averages",
                             subcategories = "Hourly",
                             frequency = "auto",
                             current = FALSE,
                             progress = rlang::is_interactive()) {
  site_ids <- .resolve_sites(sites)
  .check_site_ids(site_ids)

  if (missing(parameters) || length(parameters) == 0L) {
    rlang::abort("`parameters` must contain at least one parameter code.")
  }
  parameters <- as.character(parameters)
  .validate_parameters(parameters)
  categories <- .resolve_stat_names(categories, "category", "categories",
                                    aliases = .category_aliases)
  subcategories <- .resolve_stat_names(subcategories, "subcategory",
                                       "subcategories")
  frequency <- .resolve_frequency(frequency, categories, subcategories)

  if (isTRUE(current)) {
    records <- .aq_post("get_Observations", "")
  } else {
    chunks <- .date_chunks(year, start_date, end_date,
                           start_arg = "start_date", end_arg = "end_date")
    make_body <- function(first, last) {
      body <- list(
        Parameters    = as.list(parameters),
        Sites         = as.list(as.integer(site_ids)),
        StartDate     = format(first, "%Y-%m-%d"),
        # The API's EndDate is exclusive; send the day after so the last day
        # is included in the result.
        EndDate       = format(last + 1L, "%Y-%m-%d"),
        Categories    = as.list(as.character(categories)),
        Subcategories = as.list(as.character(subcategories))
      )
      if (!is.null(frequency)) {
        body$Frequency <- as.list(as.character(frequency))
      }
      body
    }
    records <- .fetch_chunks(chunks, make_body, progress)
  }

  obs <- .flatten_observations(records)

  if (isTRUE(current)) {
    # The empty-body request returns current observations for every site and
    # parameter, so honour the caller's selection by filtering client-side.
    obs <- obs[obs$site_id %in% site_ids & obs$parameter_code %in% parameters, ,
               drop = FALSE]
  }

  if (nrow(obs) == 0L) {
    rlang::warn(paste0(
      "The API returned no observations for this request. Check the sites, ",
      "parameters and dates (see `get_sites()` and `get_parameters()`)."
    ))
  }

  obs
}

# Download each date chunk (one request per year or less) and combine the
# parsed records. A single chunk's error propagates as-is; with several, a
# failed chunk is skipped with a warning, and only all failing is an error.
.fetch_chunks <- function(chunks, make_body, progress = FALSE) {
  n <- nrow(chunks)
  if (n == 1L) {
    return(.aq_post("get_Observations", make_body(chunks$start, chunks$end)))
  }

  if (isTRUE(progress)) {
    cli::cli_progress_bar("Downloading", total = n)
  }
  out <- vector("list", n)
  errors <- character(0)
  for (i in seq_len(n)) {
    label <- sprintf("%s to %s", chunks$start[i], chunks$end[i])
    out[[i]] <- tryCatch(
      .aq_post("get_Observations", make_body(chunks$start[i], chunks$end[i])),
      error = function(e) {
        errors[[label]] <<- conditionMessage(e)
        NULL
      }
    )
    if (isTRUE(progress)) cli::cli_progress_update()
  }

  if (length(errors) == n) {
    rlang::abort(c(
      "Every download request failed. The first error was:",
      x = errors[[1]]
    ))
  }
  if (length(errors) > 0L) {
    rlang::warn(c(
      sprintf("%d of %d requests failed and were skipped:", length(errors), n),
      stats::setNames(sprintf("%s: %s", names(errors), errors),
                      rep("x", length(errors)))
    ))
  }
  do.call(c, out)
}

# Resolve the `frequency` argument. "auto" means "Hourly average" for the
# default hourly-average request (otherwise PM10 / PM2.5 also return their 24h
# rolling averages, doubling the series), and every frequency for any other
# category / subcategory. NULL always means every frequency.
.resolve_frequency <- function(frequency, categories, subcategories) {
  if (!identical(frequency, "auto")) {
    return(frequency)
  }
  hourly_avg <- identical(as.character(categories), "Averages") &&
    identical(as.character(subcategories), "Hourly")
  if (hourly_avg) "Hourly average" else NULL
}

# Warn (but don't fail) about numeric site IDs that are not in the site list -
# the API silently returns nothing for them. Skipped if the list is unavailable.
.check_site_ids <- function(site_ids) {
  site_tbl <- tryCatch(get_sites(), error = function(e) NULL)
  if (is.null(site_tbl)) {
    return(invisible())
  }
  unknown <- setdiff(site_ids, site_tbl$site_id)
  if (length(unknown) > 0L) {
    rlang::warn(sprintf(
      "Unknown site ID(s): %s. See `get_sites()` for valid IDs.",
      paste(unknown, collapse = ", ")
    ))
  }
  invisible()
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

# Common spellings of API category names, keyed in lower case, mapped to the
# API's own spelling. The API spells the exceedance category "Exceedences", and
# a request using the dictionary spelling silently returns nothing.
.category_aliases <- c(
  exceedances = "Exceedences",
  exceedance  = "Exceedences",
  exceedence  = "Exceedences"
)

# Normalise `categories` / `subcategories` to the API's spelling: apply any
# aliases, then match case-insensitively against the values published by
# get_parameters() (`field` names its column). Unknown values are kept but
# warned about, since the API returns no data for them rather than an error.
# The check is skipped if the parameter list is unavailable.
.resolve_stat_names <- function(x, field, arg, aliases = character(0)) {
  x <- as.character(x)
  key <- tolower(trimws(x))
  aliased <- key %in% names(aliases)
  x[aliased] <- aliases[key[aliased]]

  p <- tryCatch(get_parameters(), error = function(e) NULL)
  if (is.null(p) || !field %in% names(p)) {
    return(x)
  }
  known <- unique(stats::na.omit(p[[field]]))
  idx <- match(tolower(trimws(x)), tolower(known))
  x[!is.na(idx)] <- known[idx[!is.na(idx)]]

  unknown <- unique(x[is.na(idx)])
  if (length(unknown) > 0L) {
    rlang::warn(sprintf(
      "Unknown %s: %s. Valid values are: %s. See `get_parameters()`.",
      arg,
      paste0('"', unknown, '"', collapse = ", "),
      paste(sort(known), collapse = ", ")
    ))
  }
  x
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
        if (is.null(v)) NA_character_ else trimws(as.character(v))
      },
      character(1)
    )
  }

  site_id  <- as.integer(.pluck_col(records, "Site_Id", NA_integer_))
  date_str <- .pluck_chr(records, "Date")
  hour     <- as.integer(.pluck_col(records, "Hour", NA_integer_))

  site_meta <- .site_meta_for(site_id)

  out <- tibble::tibble(
    site_id               = site_id,
    site_name             = site_meta$site_name,
    latitude              = site_meta$latitude,
    longitude             = site_meta$longitude,
    date                  = .aq_posixct(date_str, hour),
    hour                  = hour,
    hour_description      = .pluck_chr(records, "HourDescription"),
    parameter_code        = param_field("ParameterCode"),
    parameter_description = param_field("ParameterDescription"),
    units                 = param_field("Units"),
    category              = param_field("Category"),
    subcategory           = param_field("SubCategory"),
    frequency             = param_field("Frequency"),
    value                 = as.numeric(.pluck_col(records, "Value", NA_real_)),
    air_quality_category  = .pluck_chr(records, "AirQualityCategory"),
    determining_pollutant = .pluck_chr(records, "DeterminingPollutant")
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
