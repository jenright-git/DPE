# Shared fixtures for the offline tests.

# A small stand-in for the get_SiteDetails response.
make_sites <- function() {
  tibble::tibble(
    site_id   = c(39L, 336L, 2330L),
    site_name = c("Rozelle", "Aberdeen", "Camberwell"),
    longitude = c(151.16, 150.89, 151.08),
    latitude  = c(-33.86, -32.16, -32.55),
    region    = c("Sydney central-east", "Upper Hunter", "Upper Hunter")
  )
}

# Seed the session cache with fixture sites for the duration of a test, so that
# .resolve_sites() and .site_meta_for() work without hitting the network.
seed_sites <- function(env = parent.frame()) {
  cache <- DPE:::.aq_cache
  old <- cache$sites
  cache$sites <- make_sites()
  withr::defer(cache$sites <- old, envir = env)
  invisible(cache)
}

# A minimal get_Observations response (parsed-JSON shape: a list of records with
# a nested Parameter object). Value/AirQualityCategory nulls exercise NA handling.
sample_records <- function() {
  param <- list(
    ParameterCode        = "PM10",
    ParameterDescription = "Particulate Matter < 10 micrometres",
    Units                = "ug/m3",
    UnitsDescription     = "micrograms per cubic metre",
    Frequency            = "Hourly average",
    Category             = "Averages",
    SubCategory          = "Hourly"
  )
  list(
    list(
      Site_Id = 336, Parameter = param,
      Date = "2018-12-05", Hour = 8, HourDescription = "7am - 8am",
      Value = 12.3, AirQualityCategory = "Good", DeterminingPollutant = NULL
    ),
    list(
      Site_Id = 336, Parameter = param,
      Date = "2018-12-05", Hour = 9, HourDescription = "8am - 9am",
      Value = NULL, AirQualityCategory = NULL, DeterminingPollutant = NULL
    )
  )
}

# Seed the parameter cache so .validate_parameters() needs no network.
seed_params <- function(env = parent.frame()) {
  cache <- DPE:::.aq_cache
  old <- cache$parameters
  cache$parameters <- tibble::tibble(
    parameter_code = DPE:::.hourly_params
  )
  withr::defer(cache$parameters <- old, envir = env)
  invisible(cache)
}

# Replace the HTTP layer for the rest of the test: every request is answered
# with `records` (as JSON) and its JSON body is recorded. `respond` may instead
# be a function(body) returning the records for that request (or an
# httr2::response(), e.g. to simulate a failure). Returns an
# environment whose `bodies` list holds each request body, in order.
mock_api <- function(records = list(), respond = NULL, env = parent.frame()) {
  seen <- new.env()
  seen$bodies <- list()
  httr2::local_mocked_responses(function(req) {
    body <- req$body$data
    seen$bodies[[length(seen$bodies) + 1L]] <- body
    out <- if (is.function(respond)) respond(body) else records
    if (inherits(out, "httr2_response")) return(out)
    json <- jsonlite::toJSON(out, auto_unbox = TRUE, null = "null")
    httr2::response(
      status_code = 200L,
      headers = list(`Content-Type` = "application/json"),
      body = charToRaw(as.character(json))
    )
  }, env = env)
  seen
}

# get_Observations-style records: one per code x hour for one site and day.
# `value(code, hour)` gives each value.
make_records <- function(codes, site = 39, date = "2018-12-05", hours = 1:2,
                         value = function(code, hour) hour) {
  units <- c(PM10 = "µg/m³", WSP = "m/s", WDR = "°",
             OZONE = "pphm", TEMP = "°C")
  recs <- list()
  for (code in codes) {
    for (h in hours) {
      recs[[length(recs) + 1L]] <- list(
        Site_Id = site,
        Parameter = list(
          ParameterCode = code, ParameterDescription = paste(code, "description "),
          Units = unname(units[code]), Category = "Averages",
          SubCategory = "Hourly", Frequency = "Hourly average"
        ),
        Date = date, Hour = h, HourDescription = "", Value = value(code, h),
        AirQualityCategory = NULL, DeterminingPollutant = NULL
      )
    }
  }
  recs
}
