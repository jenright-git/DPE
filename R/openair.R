# Reshape the long observations tibble into the wide, one-column-per-pollutant
# layout that openair expects, and provide a one-call fetch-and-reshape wrapper.

# Map DPIE parameter codes to openair's conventional column names. Only codes
# with an established openair convention are listed; anything absent falls back
# to a cleaned version of its code (see `.openair_colname()`), which keeps
# distinct codes distinct (e.g. "PM10d" -> "pm10d", not colliding with "pm10").
.openair_names <- c(
  WSP = "ws", # wind speed
  WDR = "wd", # wind direction
  SD1 = "sd", # sigma-theta (wind direction std. dev.)
  OZONE = "o3",
  NO2 = "no2",
  NO = "no",
  CO = "co",
  SO2 = "so2",
  NH3 = "nh3",
  NEPH = "neph", # nephelometer (visibility)
  PM10 = "pm10",
  PM2.5 = "pm25",
  TEMP = "air_temp",
  HUMID = "rh", # relative humidity
  RAIN = "rain",
  SOLAR = "solar"
)

# Normalise a column name to lower case containing only [a-z0-9_], so e.g.
# "PM2.5" becomes "pm25" and "WSP" becomes "wsp". Underscores are kept (so
# "air_temp" survives) but dots and other punctuation are dropped.
.clean_name <- function(x) {
  gsub("[^a-z0-9_]+", "", tolower(x))
}

# Translate a vector of parameter codes to clean openair column names.
.openair_colname <- function(code) {
  mapped <- unname(.openair_names[code])
  .clean_name(ifelse(is.na(mapped), code, mapped))
}

#' Reshape observations into an openair-ready data frame
#'
#' Converts the long (one-row-per-observation) tibble returned by
#' [get_observations()] into the wide layout expected by the \pkg{openair}
#' package: one row per site and timestamp, with each measured parameter in its
#' own column. Column names are lower-cased and stripped of punctuation (so
#' `PM2.5` becomes `pm25`), and with `rename = TRUE` (the default) parameter
#' codes are also mapped to openair's conventions - notably `WSP` -> `ws`,
#' `WDR` -> `wd`, `OZONE` -> `o3`, `PM2.5` -> `pm25` - so the
#' result can be passed straight to `openair::polarPlot()`,
#' `openair::timeVariation()`, `openair::timeAverage()` and friends.
#'
#' The `date` column (an openair-style start-of-hour AEST `POSIXct`) is carried
#' through unchanged, and a `site` column (the site name) is added so that
#' multiple sites can be separated with openair's `type = "site"`. When `obs`
#' carries `latitude` / `longitude` columns (as [get_observations()] now
#' supplies), they are passed through under the same names so the frame can be
#' handed straight to openair's mapping helpers. The original units are
#' preserved on the result as a named `"units"` attribute (`attr(x, "units")`),
#' keyed by the openair column names.
#'
#' A single openair data frame must share one time base, so hourly and daily
#' data cannot be mixed in the same frame. If `obs` contains more than one
#' combination of `category` / `subcategory` / `frequency`, it is split and a
#' **named list** of openair data frames is returned, one per combination (the
#' names are the combination, e.g. `"Averages | Hourly | Hourly average"`).
#' A single combination (the usual case) returns a single tibble.
#'
#' @param obs A tibble from [get_observations()] (or any data frame with at
#'   least the columns `site_id`, `site_name`, `date`, `parameter_code` and
#'   `value`).
#' @param rename Logical. If `TRUE` (default), map parameter columns to openair
#'   conventions (e.g. `WSP` -> `ws`, `OZONE` -> `o3`). If `FALSE`, keep the
#'   original parameter codes. Either way column names are cleaned to lower case
#'   (e.g. `PM2.5` -> `pm25`).
#'
#' @return A [tibble][tibble::tibble] with one row per site and timestamp and
#'   columns `date`, `site`, `site_id` (and `latitude` / `longitude` when the
#'   input carries them), followed by one column per parameter;
#'   each carries a named `"units"` attribute mapping each parameter column to
#'   its measurement units. If `obs` mixes several category / subcategory /
#'   frequency combinations, a **named list** of such tibbles is returned
#'   instead (see Details).
#'
#' @seealso [get_openair()] to download and reshape in a single call.
#'
#' @examples
#' \dontrun{
#' obs <- get_observations(
#'   sites      = "Rozelle",
#'   parameters = c("PM2.5", "WSP", "WDR"),
#'   start_date = "2018-12-05",
#'   end_date   = "2018-12-06"
#' )
#' aq <- as_openair(obs)
#' openair::polarPlot(aq, pollutant = "pm25")
#' }
#' @export
as_openair <- function(obs, rename = TRUE) {
  if (!is.data.frame(obs)) {
    rlang::abort("`obs` must be a data frame from `get_observations()`.")
  }
  needed <- c("site_id", "site_name", "date", "parameter_code", "value")
  missing_cols <- setdiff(needed, names(obs))
  if (length(missing_cols) > 0L) {
    rlang::abort(sprintf(
      "`obs` is missing column(s): %s. Pass the tibble returned by `get_observations()`.",
      paste(missing_cols, collapse = ", ")
    ))
  }

  # A single openair frame is one time base. When several category /
  # subcategory / frequency combinations are present (e.g. hourly averages and
  # daily maximums together), reshape each separately and return a named list
  # rather than forcing incompatible series into one sparse frame.
  combo <- .obs_combo(obs)
  if (length(unique(combo)) > 1L) {
    groups <- split(seq_len(nrow(obs)), combo)
    rlang::inform(sprintf(
      "`obs` spans %d category/subcategory/frequency combinations; returning a named list of openair frames.",
      length(groups)
    ))
    out <- lapply(groups, function(idx) {
      .pivot_openair(obs[idx, , drop = FALSE], rename)
    })
    return(out)
  }

  .pivot_openair(obs, rename)
}

# Build a per-row label from whichever of category / subcategory / frequency are
# present, identifying the time base a row belongs to.
.obs_combo <- function(obs) {
  meta <- intersect(c("category", "subcategory", "frequency"), names(obs))
  if (length(meta) == 0L) {
    return(rep("", nrow(obs)))
  }
  parts <- lapply(meta, function(m) as.character(obs[[m]]))
  do.call(paste, c(parts, sep = " | "))
}

# Reshape a single-time-base observations frame into wide openair layout.
.pivot_openair <- function(obs, rename = TRUE) {
  # A stable key per (site, timestamp); `unclass()` turns the POSIXct into its
  # numeric seconds so the paste is exact and timezone-independent.
  id_key <- paste(obs$site_id, unclass(obs$date), sep = "\r")

  # Within one time base, a repeated (site, time, parameter) still can't collapse
  # into a single cell - guard against it rather than silently dropping.
  row_key <- paste(id_key, obs$parameter_code, sep = "\r")
  if (anyDuplicated(row_key)) {
    rlang::abort(paste0(
      "Multiple values found for the same site, time and parameter within one ",
      "category/subcategory/frequency. Cannot reshape to a single openair frame."
    ))
  }

  # One base row per unique (site, timestamp), ordered by site then time.
  first <- !duplicated(id_key)
  ord <- order(obs$site_id[first], obs$date[first])
  base_key <- id_key[first][ord]
  site_id <- obs$site_id[first][ord]
  site_name <- obs$site_name[first][ord]

  out <- tibble::tibble(
    date = obs$date[first][ord],
    # `site` is what openair keys on for `type = "site"`; fall back to the ID
    # when the name is unknown so every row is still identifiable.
    site = ifelse(is.na(site_name), as.character(site_id), site_name),
    site_id = site_id
  )

  # Carry the site coordinates through when present. They are constant per site,
  # so the value from the first row of each (site, timestamp) group is exact.
  # openair's mapping helpers key on the `latitude` / `longitude` names.
  for (coord in intersect(c("latitude", "longitude"), names(obs))) {
    out[[coord]] <- obs[[coord]][first][ord]
  }

  # Spread each parameter into its own column, aligning values to the base rows.
  # Column names are always cleaned to lower case; `rename` additionally maps
  # codes to openair's conventions (WSP -> ws, OZONE -> o3, ...).
  params <- unique(obs$parameter_code)
  col_names <- if (isTRUE(rename)) {
    .openair_colname(params)
  } else {
    .clean_name(params)
  }
  if (anyDuplicated(col_names)) {
    dup <- unique(col_names[duplicated(col_names)])
    rlang::abort(sprintf(
      "Column names collided after cleaning: %s. Rename the offending parameter(s) upstream before reshaping.",
      paste(dup, collapse = ", ")
    ))
  }

  units <- character(0)
  for (i in seq_along(params)) {
    sel <- obs$parameter_code == params[i]
    vals <- obs$value[sel][match(base_key, id_key[sel])]
    out[[col_names[i]]] <- vals

    if ("units" %in% names(obs)) {
      u <- unique(obs$units[sel])
      u <- u[!is.na(u)]
      units[col_names[i]] <- if (length(u) > 0L) u[1] else NA_character_
    }
  }

  attr(out, "units") <- units
  out
}

#' Download observations as an openair-ready data frame
#'
#' A convenience wrapper that calls [get_observations()] and pipes the result
#' through [as_openair()], so a single call goes straight from the API to a data
#' frame ready for the \pkg{openair} package.
#'
#' @inheritParams get_observations
#' @param rename Logical. Passed to [as_openair()]; if `TRUE` (default),
#'   parameter columns are renamed to openair conventions.
#'
#' @return A wide, openair-ready [tibble][tibble::tibble], or a named list of
#'   them if the download mixes several time bases; see [as_openair()].
#'
#' @seealso [get_observations()] for the long-format download and the full
#'   argument documentation, and [as_openair()] for the reshaping details.
#'
#' @examples
#' \dontrun{
#' aq <- get_openair(
#'   sites      = "Rozelle",
#'   parameters = c("PM2.5", "WSP", "WDR"),
#'   start_date = "2018-12-05",
#'   end_date   = "2018-12-06"
#' )
#' openair::pollutionRose(aq, pollutant = "pm25")
#' }
#' @export
get_openair <- function(
  sites,
  parameters,
  start_date = NULL,
  end_date = NULL,
  categories = "Averages",
  subcategories = "Hourly",
  frequency = NULL,
  current = FALSE,
  rename = TRUE
) {
  obs <- get_observations(
    sites = sites,
    parameters = parameters,
    start_date = start_date,
    end_date = end_date,
    categories = categories,
    subcategories = subcategories,
    frequency = frequency,
    current = current
  )
  as_openair(obs, rename = rename)
}
