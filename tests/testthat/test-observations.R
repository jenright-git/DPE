test_that(".flatten_observations returns a tidy tibble with expected columns", {
  seed_sites()
  out <- DPE:::.flatten_observations(sample_records())

  expect_s3_class(out, "tbl_df")
  expect_equal(nrow(out), 2L)
  expect_equal(names(out), DPE:::.observation_cols)
  expect_equal(out$site_id, c(336L, 336L))
  expect_equal(out$site_name, c("Aberdeen", "Aberdeen"))
  expect_equal(out$parameter_code, c("PM10", "PM10"))
})

test_that(".flatten_observations carries site coordinates from get_sites()", {
  seed_sites()
  out <- DPE:::.flatten_observations(sample_records())

  # Site 336 (Aberdeen) coordinates come from the seeded site table.
  expect_equal(out$latitude, c(-32.16, -32.16))
  expect_equal(out$longitude, c(150.89, 150.89))
})

test_that(".flatten_observations returns NA coordinates when sites are unavailable", {
  # No seeded cache and no network: name and coordinates fall back to NA.
  local_mocked_bindings(get_sites = function(...) stop("offline"))
  out <- DPE:::.flatten_observations(sample_records())

  expect_true(all(is.na(out$site_name)))
  expect_true(all(is.na(out$latitude)))
  expect_true(all(is.na(out$longitude)))
})

test_that(".flatten_observations maps JSON nulls to NA", {
  seed_sites()
  out <- DPE:::.flatten_observations(sample_records())

  expect_equal(out$value, c(12.3, NA_real_))
  expect_equal(out$air_quality_category, c("Good", NA_character_))
  expect_true(all(is.na(out$determining_pollutant)))
})

test_that(".flatten_observations handles an empty response", {
  out <- DPE:::.flatten_observations(list())
  expect_equal(nrow(out), 0L)
  expect_equal(names(out), DPE:::.observation_cols)
})

test_that(".aq_posixct builds openair start-of-hour AEST timestamps", {
  # Hour 8 = the "7am - 8am" period, stamped at its start (07:00) in UTC+10.
  dt <- DPE:::.aq_posixct("2018-12-05", 8L)
  expect_s3_class(dt, "POSIXct")
  expect_equal(attr(dt, "tzone"), "Etc/GMT-10")
  expect_equal(format(dt, "%Y-%m-%d %H:%M"), "2018-12-05 07:00")

  # Hour 1 -> 00:00, Hour 24 -> 23:00 (no day overflow).
  expect_equal(format(DPE:::.aq_posixct("2018-12-05", 1L), "%H:%M"), "00:00")
  expect_equal(format(DPE:::.aq_posixct("2018-12-05", 24L), "%H:%M"), "23:00")
})

test_that("get_observations sends an inclusive end date (API EndDate is exclusive)", {
  seed_sites(); seed_params()
  api <- mock_api(sample_records())
  get_observations(336, "PM10", "2018-12-05", "2018-12-05")

  body <- api$bodies[[1]]
  expect_equal(body$StartDate, "2018-12-05")
  expect_equal(body$EndDate, "2018-12-06")
})

test_that("frequency = 'auto' requests hourly averages only for the default", {
  seed_sites(); seed_params()
  api <- mock_api(sample_records())
  get_observations(336, "PM10", "2018-12-05", "2018-12-05")
  expect_equal(api$bodies[[1]]$Frequency, list("Hourly average"))

  # Other categories leave frequency out (every frequency is returned).
  get_observations(336, "PM10", "2018-12-05", "2018-12-05",
                   categories = "Maximums", subcategories = "Daily")
  expect_null(api$bodies[[2]]$Frequency)

  # NULL always means every frequency.
  get_observations(336, "PM10", "2018-12-05", "2018-12-05", frequency = NULL)
  expect_null(api$bodies[[3]]$Frequency)
})

test_that("get_observations warns on unknown site IDs and on an empty result", {
  seed_sites(); seed_params()
  mock_api(list())
  expect_warning(
    expect_warning(get_observations(99999, "PM10", "2018-12-05", "2018-12-05"),
                   "Unknown site ID"),
    "no observations"
  )
})

# Seed a parameter table that includes category / subcategory columns.
seed_stat_params <- function(env = parent.frame()) {
  cache <- DPE:::.aq_cache
  old <- cache$parameters
  cache$parameters <- tibble::tibble(
    parameter_code = c("PM10", "PM10", "PM10"),
    category       = c("Averages", "Maximums", "Exceedences"),
    subcategory    = c("Hourly", "Daily", "Monthly"),
    frequency      = c("Hourly average", "Hourly average",
                       "24h average derived from 1h average")
  )
  withr::defer(cache$parameters <- old, envir = env)
}

test_that("'Exceedances' and case variants are sent with the API's spelling", {
  seed_sites(); seed_stat_params()
  api <- mock_api(sample_records())

  get_observations(336, "PM10", year = 2025,
                   categories = "Exceedances", subcategories = "monthly")
  expect_equal(api$bodies[[1]]$Categories, list("Exceedences"))
  expect_equal(api$bodies[[1]]$Subcategories, list("Monthly"))

  get_observations(336, "PM10", year = 2025,
                   categories = "averages", subcategories = "HOURLY")
  expect_equal(api$bodies[[2]]$Categories, list("Averages"))
  # Normalised names still trigger the hourly-average default frequency.
  expect_equal(api$bodies[[2]]$Frequency, list("Hourly average"))
})

test_that("the Exceedances alias applies even without the parameter list", {
  expect_equal(DPE:::.resolve_stat_names("Exceedances", "nope", "categories",
                                         DPE:::.category_aliases),
               "Exceedences")
})

test_that("unknown categories and subcategories warn but are still sent", {
  seed_sites(); seed_stat_params()
  api <- mock_api(sample_records())

  expect_warning(
    get_observations(336, "PM10", year = 2025,
                     categories = "Minimums", subcategories = "Daily"),
    'Unknown categories: "Minimums"'
  )
  expect_equal(api$bodies[[1]]$Categories, list("Minimums"))

  expect_warning(
    get_observations(336, "PM10", year = 2025,
                     categories = "Maximums", subcategories = "Weekly"),
    'Unknown subcategories: "Weekly"'
  )
})
