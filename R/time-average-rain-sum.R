#' Time-average data with openair, summing rainfall
#'
#' A wrapper around `openair::timeAverage()` for data from [import_dpe()] (or
#' any openair-style frame). Rainfall is accumulated, so it is **summed** over
#' each period whatever `statistic` is chosen for the other columns: with
#' `avg.time = "day"` you get daily mean PM10, vector-averaged wind direction
#' and the daily rainfall total, in one frame.
#'
#' Each site is averaged separately, and the `date` / `site` / `code` /
#' `latitude` / `longitude` layout and the `"units"` attribute are kept.
#'
#' Internally the columns in `sum.vars` go through `openair::timeAverage()`
#' with `statistic = "sum"` and the rest with `statistic`; both use the same
#' `avg.time`, `data.thresh` and other arguments, and the results are joined
#' by site and date. Two things follow from using openair's sum:
#'
#' * A period with no rain data at all is `NA`, not 0.
#' * With `data.thresh`, a period below the capture threshold is `NA`. One
#'   above it is the sum of the hours that *were* measured, so it can
#'   understate the true total when some hours are missing.
#'
#' The exceptions are `statistic = "frequency"` and `"data.cap"`, which
#' describe data availability rather than values; they are applied to every
#' column, rainfall included.
#'
#' @param mydata A data frame with a `date` column, typically from
#'   [import_dpe()]. A `site` column, if present, is averaged site by site.
#' @param avg.time The averaging period, as for `openair::timeAverage()`, e.g.
#'   `"day"`, `"week"`, `"month"`, `"year"`, `"8 hour"`.
#' @param statistic The statistic for every column not in `sum.vars`: `"mean"`
#'   (default), `"max"`, `"min"`, `"median"`, `"sd"`, `"percentile"` and the
#'   other options of `openair::timeAverage()`.
#' @param sum.vars Columns always summed. Defaults to `"rain"`; columns that
#'   are not in the data are ignored. Use `NULL` to apply `statistic` to
#'   everything, exactly like `openair::timeAverage()`.
#' @param data.thresh Data capture threshold in percent (0-100), passed to
#'   `openair::timeAverage()` for all columns.
#' @param ... Further arguments to `openair::timeAverage()`, e.g.
#'   `percentile = 95` or `vector.ws = TRUE`.
#'
#' @return A [tibble][tibble::tibble] in the same layout as `mydata`, with one
#'   row per site and period; `date` marks the start of each period.
#'
#' @seealso [import_dpe()], whose `avg.time` argument calls this function.
#'
#' @examples
#' \dontrun{
#' aq <- import_dpe("Rozelle", year = 2018, pollutant = c("met", "pm10"))
#'
#' # Daily means, with daily rainfall totals
#' daily <- time_average_rain_sum(aq, "day", data.thresh = 75)
#'
#' # Monthly maximums of hourly values; rain is still the monthly total
#' monthly_max <- time_average_rain_sum(aq, "month", statistic = "max")
#'
#' # Plain openair behaviour: mean hourly rainfall
#' time_average_rain_sum(aq, "day", sum.vars = NULL)
#' }
#' @export
time_average_rain_sum <- function(mydata,
                                  avg.time = "day",
                                  statistic = "mean",
                                  sum.vars = "rain",
                                  data.thresh = 0,
                                  ...) {
  if (!is.data.frame(mydata) || !"date" %in% names(mydata)) {
    rlang::abort("`mydata` must be a data frame with a `date` column.")
  }
  if (!rlang::is_string(statistic)) {
    rlang::abort('`statistic` must be a single string, e.g. "mean" or "max".')
  }
  if (!is.null(sum.vars) && !is.character(sum.vars)) {
    rlang::abort('`sum.vars` must be a character vector of column names, or NULL.')
  }
  if (nrow(mydata) == 0L) {
    return(mydata)
  }

  units <- attr(mydata, "units")
  by_site <- "site" %in% names(mydata)
  keys <- c("date", if (by_site) "site")

  # Site metadata is constant per site: set it aside so timeAverage only
  # averages measurements, and put it back afterwards.
  meta_cols <- if (by_site) {
    intersect(c("code", "latitude", "longitude"), names(mydata))
  } else {
    character(0)
  }
  vals <- as.data.frame(mydata[setdiff(names(mydata), meta_cols)])
  measures <- setdiff(names(vals), keys)

  summed <- if (statistic %in% c("frequency", "data.cap")) {
    character(0)
  } else {
    intersect(sum.vars, measures)
  }
  rest <- setdiff(measures, summed)

  average <- function(cols, stat) {
    avg <- openair::timeAverage(
      vals[c(keys, cols)], avg.time = avg.time, statistic = stat,
      data.thresh = data.thresh, type = if (by_site) "site" else "default",
      progress = FALSE, ...
    )
    if (by_site) avg$site <- as.character(avg$site)
    as.data.frame(avg)
  }

  parts <- list()
  if (length(rest) > 0L || length(summed) == 0L) {
    parts$rest <- average(rest, statistic)
  }
  if (length(summed) > 0L) {
    parts$summed <- average(summed, "sum")
  }
  avg <- Reduce(function(a, b) merge(a, b, by = keys, all = TRUE), parts)
  avg <- if (by_site) avg[order(avg$site, avg$date), , drop = FALSE] else avg[order(avg$date), , drop = FALSE]

  out <- tibble::tibble(date = avg$date)
  if (by_site) {
    out$site <- avg$site
    meta <- mydata[!duplicated(mydata$site), c("site", meta_cols)]
    idx <- match(out$site, meta$site)
    for (m in meta_cols) {
      out[[m]] <- meta[[m]][idx]
    }
  }
  # Original column order; timeAverage drops non-numeric columns.
  for (p in intersect(measures, names(avg))) {
    out[[p]] <- avg[[p]]
  }

  # Counts and data capture are not in the measurement's units; sums of rain
  # (mm) keep theirs.
  if (!is.null(units) && !statistic %in% c("frequency", "data.cap")) {
    attr(out, "units") <- units[intersect(names(units), names(out))]
  }
  out
}
