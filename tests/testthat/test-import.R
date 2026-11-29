test_that("pollutant groups and names resolve to API codes", {
  seed_params()  # no category columns -> the built-in hourly list is used
  res <- function(x) DPE:::.resolve_pollutants(x)$codes

  expect_setequal(res("all"), DPE:::.hourly_params)
  expect_true(all(c("PM10", "PM2.5", "OZONE", "WSP", "TEMP") %in% res("all")))
  expect_setequal(res("met"), DPE:::.met_codes)
  expect_false(any(DPE:::.met_codes %in% res("aq")))
  expect_true("PM2.5" %in% res("aq"))

  # openair names, API codes, any case, mixed with groups.
  expect_equal(res(c("pm25", "ws", "air_temp", "rh")), c("PM2.5", "WSP", "TEMP", "HUMID"))
  expect_equal(res(c("PM2.5", "ozone", "pm2.5")), c("PM2.5", "OZONE"))
  expect_setequal(res(c("met", "pm10")), c(DPE:::.met_codes, "PM10"))

  expect_equal(DPE:::.resolve_pollutants(c("met", "o3"))$explicit, "OZONE")
  expect_error(res("pm1"), 'Unknown pollutant "pm1"')
  expect_error(res(character(0)), "character vector")
})

test_that("import_dpe downloads everything by default into an openair frame", {
  seed_sites(); seed_params()
  api <- mock_api(make_records(c("PM10", "WSP", "WDR")))
  aq <- import_dpe("Rozelle", start = "2018-12-05", end = "2018-12-05")

  body <- api$bodies[[1]]
  expect_setequal(unlist(body$Parameters), DPE:::.hourly_params)
  expect_equal(body$Frequency, list("Hourly average"))
  expect_equal(body$Sites, list(39L))
  expect_equal(c(body$StartDate, body$EndDate), c("2018-12-05", "2018-12-06"))

  expect_s3_class(aq, "tbl_df")
  expect_equal(names(aq), c("date", "site", "code", "latitude", "longitude",
                            "ws", "wd", "pm10"))
  expect_equal(aq$site, c("Rozelle", "Rozelle"))
  expect_equal(aq$code, c(39L, 39L))
  expect_equal(attr(aq$date, "tzone"), "Etc/GMT-10")
  expect_equal(attr(aq, "units")[["ws"]], "m/s")
})

test_that("import_dpe downloads one request per year", {
  seed_sites(); seed_params()
  api <- mock_api(respond = function(body) make_records("WSP", date = body$StartDate))
  aq <- import_dpe(39, year = 2017:2018, pollutant = "ws")
  expect_equal(nrow(aq), 4L)  # two hours from each year's response

  expect_length(api$bodies, 2L)
  expect_equal(api$bodies[[1]]$StartDate, "2017-01-01")
  expect_equal(api$bodies[[1]]$EndDate, "2018-01-01")
  expect_equal(api$bodies[[2]]$StartDate, "2018-01-01")
  expect_equal(api$bodies[[2]]$EndDate, "2019-01-01")
})

test_that("a failed year among several is skipped with a warning", {
  seed_sites(); seed_params()
  mock_api(respond = function(body) {
    if (body$StartDate == "2017-01-01") {
      httr2::response(status_code = 500L)
    } else {
      make_records("WSP", date = "2018-12-05")
    }
  })
  expect_warning(aq <- import_dpe(39, year = 2017:2018, pollutant = "ws"),
                 "1 of 2 requests failed")
  expect_equal(nrow(aq), 2L)
})

test_that("import_dpe warns about named pollutants that returned no data", {
  seed_sites(); seed_params()
  mock_api(make_records("WSP"))
  expect_warning(import_dpe(39, year = 2018, pollutant = c("ws", "o3")),
                 "No data was returned for: o3")
})

test_that("import_dpe converts units, skipping columns not downloaded", {
  seed_sites(); seed_params()
  mock_api(make_records(c("OZONE", "WSP")))
  expect_warning(
    aq <- import_dpe(39, year = 2018, pollutant = c("o3", "ws"),
                     units = c(o3 = "ppb", no2 = "ppb")),
    "Skipping unit conversion for column\\(s\\) not in the data: no2"
  )
  expect_equal(aq$o3, c(10, 20))
  expect_equal(attr(aq, "units")[["o3"]], "ppb")
})

test_that("import_dpe validates its period with its own argument names", {
  expect_error(import_dpe(39), "Supply a period")
  expect_error(import_dpe(39, start = "bad"), "`start` must be a single date")
})

test_that("avg.time averages with openair::timeAverage, per site", {
  seed_sites(); seed_params()
  wd_val <- function(code, hour) {
    switch(code, WDR = c(350, 10)[(hour - 1L) %% 2L + 1L], WSP = 2, PM10 = hour)
  }
  mock_api(respond = function(body) {
    c(make_records(c("PM10", "WSP", "WDR"), site = 39, hours = 1:24, value = wd_val),
      make_records(c("PM10", "WSP", "WDR"), site = 336, hours = 1:24, value = wd_val))
  })
  daily <- import_dpe(c(39, 336), start = "2018-12-05", end = "2018-12-05",
                      avg.time = "day")

  expect_equal(nrow(daily), 2L)
  expect_equal(names(daily)[1:5], c("date", "site", "code", "latitude", "longitude"))
  expect_equal(daily$site, c("Aberdeen", "Rozelle"))
  expect_equal(daily$code, c(336L, 39L))
  expect_equal(daily$pm10, c(12.5, 12.5))
  expect_equal(daily$ws, c(2, 2))
  # Wind direction is vector-averaged: 350 and 10 degrees average to north,
  # not the arithmetic 180.
  expect_true(all(pmin(daily$wd, 360 - daily$wd) < 1e-6))
  expect_equal(attr(daily, "units")[["pm10"]], "µg/m³")
})

test_that("get_observations accepts flexible, inclusive periods", {
  seed_sites(); seed_params()
  api <- mock_api(make_records("PM10"))
  get_observations(39, "PM10", start_date = "2018-06", end_date = "06/2018")
  expect_equal(api$bodies[[1]]$StartDate, "2018-06-01")
  expect_equal(api$bodies[[1]]$EndDate, "2018-07-01")
})
