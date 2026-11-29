# Date handling for downloads.
#
# Users can give a period as whole years (`year = 2018` or `2015:2020`) or as
# `start` / `end` bounds written as a year ("2018"), a month ("2018-06",
# "06/2018"), a day ("2018-06-15", "15/06/2018"), a Date or a POSIXct. A bound
# names a whole period: as a start it means the first day of that period and
# as an end the last day, so `end = "2018-08"` runs to 31 August. Both ends are
# inclusive. The resolved period is split into chunks of at most a year, which
# are downloaded one request at a time.

# Today's date in AEST (UTC+10), the time base the API reports in.
.aq_today <- function() {
  as.Date(format(Sys.time(), "%Y-%m-%d", tz = "Etc/GMT-10"))
}

# Build a Date from year / month / day parts, NA if the parts are not a real
# date (e.g. month 13 or 30 February).
.make_date <- function(y, m, d = 1L) {
  as.Date(
    sprintf("%04d-%02d-%02d", as.integer(y), as.integer(m), as.integer(d)),
    format = "%Y-%m-%d"
  )
}

# Parse one user-supplied date bound to a Date. `side = "start"` gives the first
# day of the period the value names, `side = "end"` the last day. `arg` names
# the argument in error messages.
.parse_date_bound <- function(x, side = c("start", "end"), arg = side) {
  side <- match.arg(side)
  bad <- function() {
    rlang::abort(sprintf(
      paste0(
        "`%s` must be a single date: a year (2018), a month (\"2018-06\" or ",
        "\"06/2018\"), a day (\"2018-06-15\" or \"15/06/2018\"), a Date or a ",
        "POSIXct."
      ),
      arg
    ))
  }
  if (length(x) != 1L || is.na(x)) bad()

  # Date-times give their calendar date in their own time zone.
  if (inherits(x, "POSIXt")) {
    return(as.Date(format(x, "%Y-%m-%d")))
  }
  if (inherits(x, "Date")) {
    return(x)
  }
  if (is.numeric(x)) {
    if (x != round(x) || x < 1000 || x > 9999) bad()
    x <- as.character(as.integer(x))
  }
  if (!is.character(x)) bad()

  s <- trimws(x)
  parts <- suppressWarnings(as.integer(strsplit(s, "[-/]")[[1]]))
  if (grepl("^[0-9]{4}$", s)) {
    first <- .make_date(parts[1], 1L)
    unit <- "year"
  } else if (grepl("^[0-9]{4}[-/][0-9]{1,2}$", s)) {          # 2018-06
    first <- .make_date(parts[1], parts[2])
    unit <- "month"
  } else if (grepl("^[0-9]{1,2}[-/][0-9]{4}$", s)) {          # 06/2018
    first <- .make_date(parts[2], parts[1])
    unit <- "month"
  } else if (grepl("^[0-9]{4}[-/][0-9]{1,2}[-/][0-9]{1,2}$", s)) {  # 2018-06-15
    first <- .make_date(parts[1], parts[2], parts[3])
    unit <- "day"
  } else if (grepl("^[0-9]{1,2}[-/][0-9]{1,2}[-/][0-9]{4}$", s)) {  # 15/06/2018
    first <- .make_date(parts[3], parts[2], parts[1])
    unit <- "day"
  } else {
    bad()
  }
  if (is.na(first)) bad()

  if (side == "start" || unit == "day") {
    return(first)
  }
  # Last day of the year / month: the day before the next one starts.
  seq(first, by = unit, length.out = 2L)[2L] - 1L
}

# Resolve `year` or `start` / `end` to a data frame of chunks of at most a year
# with Date columns `start` and `end` (both inclusive), in order: one per
# calendar year for `year`, consecutive one-year windows for `start` / `end`.
# `end` defaults to today. Argument names are passed through for error messages.
.date_chunks <- function(year = NULL, start = NULL, end = NULL,
                         start_arg = "start", end_arg = "end") {
  if (!is.null(year)) {
    if (!is.null(start) || !is.null(end)) {
      rlang::abort(sprintf(
        "Supply either `year` or `%s` / `%s`, not both.", start_arg, end_arg
      ))
    }
    if (!is.numeric(year) || anyNA(year) || any(year != round(year)) ||
        any(year < 1000 | year > 9999)) {
      rlang::abort("`year` must be one or more whole years, e.g. 2018 or 2015:2020.")
    }
    years <- sort(unique(as.integer(year)))
    return(data.frame(
      start = .make_date(years, 1L, 1L),
      end   = .make_date(years, 12L, 31L)
    ))
  }

  if (is.null(start)) {
    rlang::abort(sprintf(
      "Supply a period: `year` (e.g. 2018 or 2015:2020) or `%s` (and optionally `%s`).",
      start_arg, end_arg
    ))
  }
  first <- .parse_date_bound(start, "start", start_arg)
  last <- if (is.null(end)) .aq_today() else .parse_date_bound(end, "end", end_arg)
  if (last < first) {
    rlang::abort(sprintf(
      "`%s` (%s) is before `%s` (%s).", end_arg, last, start_arg, first
    ))
  }

  # One-year windows from `first`. The API has a large fixed cost per request,
  # so a short period spanning New Year stays a single request.
  starts <- seq(first, last, by = "year")
  ends <- c(starts[-1L] - 1L, last)
  data.frame(start = starts, end = ends)
}
