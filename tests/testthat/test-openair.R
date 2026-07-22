# A small long-format observations tibble: one site, two hours, three parameters
# (PM2.5, wind speed, wind direction), matching the shape of get_observations().
long_obs <- function() {
  dates <- DPE:::.aq_posixct(rep("2018-12-05", 2L), c(8L, 9L))
  tibble::tibble(
    site_id        = rep(39L, 6L),
    site_name      = rep("Rozelle", 6L),
    date           = rep(dates, 3L),
    parameter_code = rep(c("PM2.5", "WSP", "WDR"), each = 2L),
    units          = rep(c("ug/m3", "m/s", "deg"), each = 2L),
    value          = c(12.3, NA, 2.1, 3.4, 180, 200)
  )
}

test_that("as_openair spreads parameters into openair-named columns", {
  wide <- as_openair(long_obs())

  expect_s3_class(wide, "tbl_df")
  expect_equal(nrow(wide), 2L)
  expect_equal(names(wide), c("date", "site", "site_id", "pm25", "ws", "wd"))
  expect_equal(wide$pm25, c(12.3, NA))
  expect_equal(wide$ws, c(2.1, 3.4))
  expect_equal(wide$wd, c(180, 200))
  expect_equal(wide$site, c("Rozelle", "Rozelle"))
})

test_that("as_openair carries site coordinates through when present", {
  obs <- long_obs()
  obs$latitude <- rep(-33.86, 6L)
  obs$longitude <- rep(151.16, 6L)
  wide <- as_openair(obs)

  expect_true(all(c("latitude", "longitude") %in% names(wide)))
  expect_equal(wide$latitude, c(-33.86, -33.86))
  expect_equal(wide$longitude, c(151.16, 151.16))
})

test_that("as_openair omits coordinate columns when the input lacks them", {
  wide <- as_openair(long_obs())
  expect_false(any(c("latitude", "longitude") %in% names(wide)))
})

test_that("as_openair lower-cases raw codes when rename = FALSE", {
  wide <- as_openair(long_obs(), rename = FALSE)
  expect_equal(names(wide), c("date", "site", "site_id", "pm25", "wsp", "wdr"))
})

test_that("as_openair attaches a units attribute keyed by column name", {
  units <- attr(as_openair(long_obs()), "units")
  expect_equal(units[["pm25"]], "ug/m3")
  expect_equal(units[["ws"]], "m/s")
  expect_equal(units[["wd"]], "deg")
})

test_that("as_openair separates multiple sites onto their own rows", {
  obs <- long_obs()
  obs2 <- obs
  obs2$site_id <- 336L
  obs2$site_name <- "Aberdeen"
  wide <- as_openair(rbind(obs, obs2))

  expect_equal(nrow(wide), 4L)
  expect_equal(sort(unique(wide$site)), c("Aberdeen", "Rozelle"))
})

test_that("as_openair splits mixed time bases into a named list", {
  hourly <- long_obs()
  hourly$category <- "Averages"; hourly$subcategory <- "Hourly"
  daily <- long_obs()
  daily$category <- "Averages"; daily$subcategory <- "Daily"

  expect_message(res <- as_openair(rbind(hourly, daily)), "combinations")
  expect_type(res, "list")
  expect_length(res, 2L)
  expect_named(res, c("Averages | Daily", "Averages | Hourly"), ignore.order = TRUE)
  expect_s3_class(res[["Averages | Hourly"]], "tbl_df")
  expect_equal(nrow(res[["Averages | Hourly"]]), 2L)
})

test_that("as_openair errors on duplicate site/time/parameter within one combo", {
  obs <- long_obs()
  expect_error(as_openair(rbind(obs, obs)), "Multiple values")
})

test_that("as_openair falls back to site_id when the name is missing", {
  obs <- long_obs()
  obs$site_name <- NA_character_
  wide <- as_openair(obs)
  expect_equal(wide$site, c("39", "39"))
})

test_that("as_openair validates its input", {
  expect_error(as_openair(list()), "must be a data frame")
  expect_error(as_openair(tibble::tibble(x = 1)), "missing column")
})

test_that("codes are cleaned to lower case without dots and stay distinct", {
  expect_equal(DPE:::.openair_colname(c("PM10", "PM10d", "TSPd", "PM2.5")),
               c("pm10", "pm10d", "tspd", "pm25"))
  expect_equal(DPE:::.clean_name(c("PM2.5", "WSP", "air_temp")),
               c("pm25", "wsp", "air_temp"))
})
