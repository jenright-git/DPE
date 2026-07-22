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
