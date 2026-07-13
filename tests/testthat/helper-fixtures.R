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
# .resolve_sites() and .site_names_for() work without hitting the network.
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
