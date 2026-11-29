# Two days of hourly data for two sites, openair-ready, with rain in mm.
hourly_frame <- function() {
  dates <- seq(as.POSIXct("2018-12-05", tz = "Etc/GMT-10"), by = "hour",
               length.out = 48)
  one <- function(site, code) {
    tibble::tibble(
      date = dates, site = site, code = code,
      latitude = -33, longitude = 151,
      ws = 2, wd = rep(c(350, 10), 24),
      rain = rep(c(1, 0.5), each = 24),
      pm10 = rep(1:24, 2)
    )
  }
  out <- rbind(one("Rozelle", 39L), one("Aberdeen", 336L))
  attr(out, "units") <- c(ws = "m/s", wd = "°", rain = "mm", pm10 = "µg/m³")
  out
}

test_that("rain is summed while other columns use the chosen statistic", {
  daily <- time_average_rain_sum(hourly_frame(), "day")

  expect_equal(names(daily), c("date", "site", "code", "latitude", "longitude",
                               "ws", "wd", "rain", "pm10"))
  expect_equal(nrow(daily), 4L)
  expect_equal(daily$site, rep(c("Aberdeen", "Rozelle"), each = 2))
  expect_equal(daily$code, rep(c(336L, 39L), each = 2))
  expect_equal(daily$rain, rep(c(24, 12), 2))
  expect_equal(daily$pm10, rep(12.5, 4))
  # Wind direction still vector-averaged (350 and 10 -> north).
  expect_true(all(pmin(daily$wd, 360 - daily$wd) < 1e-6))
  expect_equal(attr(daily, "units")[["rain"]], "mm")
  expect_equal(attr(daily$date, "tzone"), "Etc/GMT-10")
})

test_that("rain is still summed with other statistics", {
  daily_max <- time_average_rain_sum(hourly_frame(), "day", statistic = "max")
  expect_equal(daily_max$pm10, rep(24, 4))
  expect_equal(daily_max$rain, rep(c(24, 12), 2))
})

test_that("sum.vars = NULL gives plain openair behaviour", {
  daily <- time_average_rain_sum(hourly_frame(), "day", sum.vars = NULL)
  expect_equal(daily$rain, rep(c(1, 0.5), 2))
})

test_that("sum.vars can name other columns and ignores absent ones", {
  daily <- time_average_rain_sum(hourly_frame(), "day", sum.vars = c("pm10", "nope"))
  expect_equal(daily$pm10, rep(300, 4))
  expect_equal(daily$rain, rep(c(1, 0.5), 2))
})

test_that("frequency and data.cap apply to every column", {
  daily <- time_average_rain_sum(hourly_frame(), "day", statistic = "frequency")
  expect_equal(daily$rain, rep(24, 4))
  expect_null(attr(daily, "units"))
})

test_that("data.thresh applies to rain, and empty periods are NA not 0", {
  aq <- hourly_frame()
  aq$rain[1:20] <- NA        # Rozelle day 1: 4 of 24 hours
  aq$rain[49:72] <- NA       # Aberdeen day 1: none
  daily <- time_average_rain_sum(aq, "day", data.thresh = 75)
  roz <- daily[daily$site == "Rozelle", ]
  abe <- daily[daily$site == "Aberdeen", ]
  expect_equal(roz$rain, c(NA, 12))
  expect_equal(abe$rain, c(NA, 12))

  # Without a threshold the partial day sums what was measured.
  daily0 <- time_average_rain_sum(aq, "day")
  expect_equal(daily0$rain[daily0$site == "Rozelle"], c(4, 12))
  expect_true(is.na(daily0$rain[daily0$site == "Aberdeen"][1]))
})

test_that("frames with only rain, or without a site column, work", {
  aq <- hourly_frame()
  rain_only <- time_average_rain_sum(aq[c("date", "site", "code", "rain")], "day")
  expect_equal(names(rain_only), c("date", "site", "code", "rain"))
  expect_equal(rain_only$rain, rep(c(24, 12), 2))

  one_site <- aq[aq$site == "Rozelle", c("date", "rain", "pm10")]
  daily <- time_average_rain_sum(one_site, "day")
  expect_equal(names(daily), c("date", "rain", "pm10"))
  expect_equal(daily$rain, c(24, 12))
  expect_equal(daily$pm10, c(12.5, 12.5))
})

test_that("time_average_rain_sum validates its inputs", {
  expect_error(time_average_rain_sum(data.frame(x = 1)), "`date` column")
  expect_error(time_average_rain_sum(hourly_frame(), statistic = c("a", "b")), "single string")
  expect_error(time_average_rain_sum(hourly_frame(), sum.vars = 1), "character vector")
  empty <- hourly_frame()[0, ]
  expect_identical(time_average_rain_sum(empty), empty)
})

test_that("import_dpe(avg.time) sums rain", {
  seed_sites(); seed_params()
  mock_api(make_records(c("PM10", "RAIN"), hours = 1:24,
                        value = function(code, hour) if (code == "RAIN") 0.5 else hour))
  daily <- import_dpe(39, start = "2018-12-05", end = "2018-12-05",
                      pollutant = c("pm10", "rain"), avg.time = "day")
  expect_equal(daily$rain, 12)
  expect_equal(daily$pm10, 12.5)
})
