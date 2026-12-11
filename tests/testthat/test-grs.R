wide_frame <- function() {
  out <- tibble::tibble(
    date      = DPE:::.aq_posixct(rep("2018-12-05", 2L), c(1L, 24L)),
    site      = "Rozelle",
    code      = 39L,
    latitude  = -33.86,
    longitude = 151.16,
    pm25      = c(10, NA),
    ws        = c(2, 3)
  )
  attr(out, "units") <- c(pm25 = "ug/m3", ws = "m/s")
  out
}

test_that("as_grs stacks a wide openair frame into the gRs layout", {
  local_mocked_bindings(get_parameters = function(...) tibble::tibble(
    parameter_code = c("PM2.5", "WSP"),
    parameter_description = c("PM2.5", "Wind Speed (10m)")
  ))
  g <- as_grs(wide_frame())

  expect_equal(names(g), c("site_id", "location_code", "sampled_date_time",
                           "date", "chem_name", "chem_code", "concentration",
                           "output_unit", "prefix", "detect_flag",
                           "latitude", "longitude"))
  # The NA PM2.5 value is dropped: 1 PM2.5 + 2 wind speed rows.
  expect_equal(nrow(g), 3L)
  expect_equal(g$chem_name, c("PM2.5", "Wind Speed (10m)", "Wind Speed (10m)"))
  expect_equal(g$chem_code, c("PM2.5", "WSP", "WSP"))
  expect_equal(g$output_unit, c("ug/m3", "m/s", "m/s"))
  expect_equal(g$location_code, rep("Rozelle", 3L))
  expect_true(all(g$detect_flag == "Y"))
  expect_true(all(is.na(g$prefix)))
  expect_equal(g$site_id, rep("NSW DCCEEW", 3L))
  # The 11pm hour stays on its own AEST calendar day.
  expect_equal(g$date, as.Date(rep("2018-12-05", 3L)))
})

test_that("as_grs falls back to column names when parameters are unavailable", {
  local_mocked_bindings(get_parameters = function(...) stop("offline"))
  g <- as_grs(wide_frame())
  expect_equal(unique(g$chem_name), c("pm25", "ws"))
})

test_that("as_grs converts a long get_observations tibble", {
  seed_sites()
  obs <- DPE:::.flatten_observations(sample_records())
  g <- as_grs(obs, site_id = "Hunter")
  expect_equal(nrow(g), 1L)  # the NULL value is dropped
  expect_equal(g$location_code, "Aberdeen")
  expect_equal(g$chem_name, "Particulate Matter < 10 micrometres")
  expect_equal(g$concentration, 12.3)
  expect_equal(g$site_id, "Hunter")
})

test_that("as_grs validates its input", {
  expect_error(as_grs(list()), "must be a data frame")
  expect_error(as_grs(tibble::tibble(x = 1)), "`date` and `site`")
})

test_that("as_grs output passes gRs's own schema check", {
  # Runs only where an installed gRs has check_grs_schema() (gRs 0.1.0 and
  # later). gRs's downstream workflow runs this test against each new gRs.
  skip_if_not_installed("gRs")
  skip_if_not(
    exists("check_grs_schema", envir = asNamespace("gRs"), inherits = FALSE),
    "the installed gRs has no check_grs_schema()"
  )
  local_mocked_bindings(get_parameters = function(...) tibble::tibble(
    parameter_code = c("PM2.5", "WSP"),
    parameter_description = c("PM2.5", "Wind Speed (10m)")
  ))
  expect_identical(gRs::check_grs_schema(as_grs(wide_frame()), error = FALSE),
                   character())

  seed_sites()
  long <- as_grs(DPE:::.flatten_observations(sample_records()), site_id = "Hunter")
  expect_identical(gRs::check_grs_schema(long, error = FALSE), character())
})
