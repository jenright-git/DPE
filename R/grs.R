# Bridge to the gRs package, which works on long data with EQuIS-style column
# names (location_code, chem_name, concentration, output_unit, detect_flag...).

#' Convert air quality data to the gRs layout
#'
#' Reshapes data from [import_dpe()] / [as_openair()] (wide, one column per
#' parameter) or [get_observations()] (long) into the long layout used by the
#' \pkg{gRs} package, so `gRs::summary_stats()`, `gRs::timeseries_plot()`,
#' `gRs::mk_analysis()` and friends work on NSW monitoring data. Averaging is
#' best done first, with openair (e.g. `import_dpe(avg.time = "day")`), then
#' converted.
#'
#' Every monitored value is a measurement rather than a laboratory result, so
#' `detect_flag` is `"Y"` and `prefix` is `NA` throughout. Missing values are
#' dropped.
#'
#' @param x A wide frame from [import_dpe()] / [as_openair()] (with its
#'   `"units"` attribute) or a long tibble from [get_observations()].
#' @param site_id Value for gRs's `site_id` (facility) column. Defaults to
#'   `"NSW DCCEEW"`, the monitoring network.
#'
#' @return A [tibble][tibble::tibble] with columns `site_id`, `location_code`
#'   (site name), `sampled_date_time` (the `POSIXct` timestamp), `date` (its
#'   calendar date), `chem_name` (parameter description, e.g. `"PM2.5"`,
#'   `"Wind Speed (10m)"`), `chem_code` (API parameter code), `concentration`,
#'   `output_unit`, `prefix`, `detect_flag`, and `latitude` / `longitude` when
#'   the input has them.
#'
#' @examples
#' \dontrun{
#' daily <- import_dpe("Rozelle", year = 2015:2020, pollutant = "aq",
#'                     avg.time = "day")
#' grs <- as_grs(daily)
#' gRs::summary_stats(grs)
#' }
#' @export
as_grs <- function(x, site_id = "NSW DCCEEW") {
  if (!is.data.frame(x)) {
    rlang::abort("`x` must be a data frame from `import_dpe()`, `as_openair()` or `get_observations()`.")
  }
  long <- if (.is_long_obs(x)) .grs_from_long(x) else .grs_from_wide(x)

  n <- length(long$value)
  out <- tibble::tibble(
    site_id           = rep(as.character(site_id), n),
    location_code     = long$location,
    sampled_date_time = long$date,
    # The calendar date in the timestamp's own (AEST) time zone.
    date              = as.Date(format(long$date, "%Y-%m-%d")),
    chem_name         = long$name,
    chem_code         = long$code,
    concentration     = long$value,
    output_unit       = long$unit,
    prefix            = rep(NA_character_, n),
    detect_flag       = rep("Y", n)
  )
  for (coord in intersect(c("latitude", "longitude"), names(long))) {
    out[[coord]] <- long[[coord]]
  }
  out <- out[!is.na(out$concentration), , drop = FALSE]
  out[order(out$location_code, out$chem_name, out$sampled_date_time), , drop = FALSE]
}

# Long observations -> the common intermediate list of columns.
.grs_from_long <- function(x) {
  col <- function(nm) if (nm %in% names(x)) x[[nm]] else rep(NA, nrow(x))
  location <- if ("site_name" %in% names(x)) x$site_name else as.character(col("site_id"))
  location <- ifelse(is.na(location), as.character(col("site_id")), location)
  desc <- col("parameter_description")
  out <- list(
    location = location,
    date     = x$date,
    name     = ifelse(is.na(desc), x$parameter_code, desc),
    code     = x$parameter_code,
    value    = x$value,
    unit     = as.character(col("units"))
  )
  for (coord in intersect(c("latitude", "longitude"), names(x))) {
    out[[coord]] <- x[[coord]]
  }
  out
}

# Wide openair frame -> the common intermediate list, stacking the parameter
# columns. Parameter columns are those named in the "units" attribute, or
# failing that every numeric column other than the site metadata.
.grs_from_wide <- function(x) {
  needed <- c("date", "site")
  if (!all(needed %in% names(x))) {
    rlang::abort("`x` must have `date` and `site` columns (as from `import_dpe()` or `as_openair()`).")
  }
  units <- attr(x, "units")
  meta <- c("date", "site", "code", "site_id", "latitude", "longitude")
  params <- intersect(names(units), names(x))
  if (length(params) == 0L) {
    params <- setdiff(names(x)[vapply(x, is.numeric, logical(1))], meta)
  }
  if (length(params) == 0L) {
    rlang::abort("`x` has no parameter columns to convert.")
  }
  labels <- .grs_labels(params)

  n <- nrow(x)
  k <- length(params)
  param_units <- if (is.null(units)) rep(NA_character_, k) else unname(units[params])
  out <- list(
    location = rep(as.character(x$site), k),
    date     = rep(x$date, k),
    name     = rep(labels$name, each = n),
    code     = rep(labels$code, each = n),
    value    = unlist(lapply(params, function(p) as.numeric(x[[p]])), use.names = FALSE),
    unit     = rep(param_units, each = n)
  )
  for (coord in intersect(c("latitude", "longitude"), names(x))) {
    out[[coord]] <- rep(x[[coord]], k)
  }
  out
}

# API code and description for each openair column name, falling back to the
# column name itself when it has no known parameter.
.grs_labels <- function(cols) {
  p <- tryCatch(get_parameters(), error = function(e) NULL)
  codes <- unique(c(.hourly_params, if (!is.null(p)) p$parameter_code))
  code_for <- codes[match(cols, .openair_colname(codes))]
  desc <- rep(NA_character_, length(cols))
  if (!is.null(p) && "parameter_description" %in% names(p)) {
    desc <- p$parameter_description[match(code_for, p$parameter_code)]
  }
  list(
    code = ifelse(is.na(code_for), cols, code_for),
    name = ifelse(is.na(desc), cols, desc)
  )
}
