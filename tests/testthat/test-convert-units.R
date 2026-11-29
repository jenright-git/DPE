# A wide, openair-ready frame with a units attribute, matching as_openair()'s
# output: ozone in pphm, CO in ppm, PM2.5 in ug/m3, temperature in degC, wind
# speed in m/s, wind direction in deg.
wide_aq <- function() {
  out <- tibble::tibble(
    date     = DPE:::.aq_posixct(rep("2018-12-05", 2L), c(8L, 9L)),
    site     = c("Rozelle", "Rozelle"),
    site_id  = c(39L, 39L),
    o3       = c(2.0, 3.0),
    co       = c(0.5, 1.0),
    pm25     = c(12.3, 15.0),
    air_temp = c(20.0, 25.0),
    ws       = c(3.6, 7.2),
    wd       = c(180, 200)
  )
  attr(out, "units") <- c(o3 = "pphm", co = "ppm", pm25 = "ug/m3",
                          air_temp = "degC", ws = "m/s", wd = "deg")
  out
}

test_that("scaling within a dimension rescales values and updates units", {
  aq <- convert_units(wide_aq(), o3 = "ppb", pm25 = "mg/m3", ws = "km/h")

  expect_equal(aq$o3, c(20, 30))                 # 1 pphm = 10 ppb
  expect_equal(aq$pm25, c(0.0123, 0.0150))       # 1 ug/m3 = 1e-3 mg/m3
  expect_equal(aq$ws, c(3.6, 7.2) * 3.6)         # 1 m/s = 3.6 km/h
  u <- attr(aq, "units")
  expect_equal(u[["o3"]], "ppb")
  expect_equal(u[["pm25"]], "mg/m3")
  expect_equal(u[["ws"]], "km/h")
})

test_that("temperature converts affinely", {
  aq <- convert_units(wide_aq(), air_temp = "degF")
  expect_equal(aq$air_temp, c(68, 77))           # 20C = 68F, 25C = 77F
  expect_equal(attr(aq, "units")[["air_temp"]], "degf")

  k <- convert_units(wide_aq(), air_temp = "K")
  expect_equal(k$air_temp, c(293.15, 298.15))
})

test_that("mass <-> mixing ratio uses molar volume for known gases", {
  # At 25 C, 101.325 kPa the molar volume is ~24.465 L/mol.
  # CO 1 ppm = 1000 ppb -> ug/m3 = ppb * MW / Vm = 1000 * 28.01 / 24.465.
  vm <- 22.41396 * (298.15 / 273.15)
  aq <- convert_units(wide_aq(), co = "ug/m3")
  expect_equal(aq$co, c(0.5, 1.0) * 1000 * 28.01 / vm, tolerance = 1e-6)
  expect_equal(attr(aq, "units")[["co"]], "ug/m3")

  # Round-trips back to the original ppm.
  back <- convert_units(aq, co = "ppm")
  expect_equal(back$co, c(0.5, 1.0), tolerance = 1e-9)
})

test_that("reference temperature/pressure change the molar volume used", {
  hot <- convert_units(wide_aq(), co = "ug/m3", ref_temp = 0)
  vm0 <- 22.41396
  expect_equal(hot$co, c(0.5, 1.0) * 1000 * 28.01 / vm0, tolerance = 1e-6)
})

test_that("user molar_mass extends the gas table", {
  aq <- wide_aq()
  attr(aq, "units")[["o3"]] <- "ug/m3"   # pretend ozone came back as mass
  aq$o3 <- c(48, 96)
  vm <- 22.41396 * (298.15 / 273.15)
  out <- convert_units(aq, o3 = "ppb", molar_mass = c(o3 = 48))
  expect_equal(out$o3, c(48, 96) * vm / 48, tolerance = 1e-6)
})

test_that("mass to mixing ratio errors for particulates (no molar mass)", {
  expect_error(convert_units(wide_aq(), pm25 = "ppb"), "molar mass")
})

test_that("incompatible dimensions error", {
  expect_error(convert_units(wide_aq(), ws = "degC"), "incompatible")
  expect_error(convert_units(wide_aq(), wd = "m/s"), "incompatible")
})

test_that("unrecognised target unit errors", {
  expect_error(convert_units(wide_aq(), o3 = "furlongs"), "Unrecognised")
})

test_that("unknown source units error", {
  aq <- wide_aq()
  attr(aq, "units")[["o3"]] <- NA_character_
  expect_error(convert_units(aq, o3 = "ppb"), "unknown")
})

test_that("missing columns and bad specs error", {
  expect_error(convert_units(wide_aq(), nope = "ppb"), "not found")
  expect_error(convert_units(wide_aq()), "at least one")
  expect_error(convert_units(wide_aq(), "ppb"), "must be named")
})

test_that("unit strings are matched flexibly", {
  aq <- convert_units(wide_aq(), pm25 = "µg/m³")   # same as ug/m3 -> no-op
  expect_equal(aq$pm25, c(12.3, 15.0))
  expect_equal(attr(aq, "units")[["pm25"]], "ug/m3")

  aq2 <- convert_units(wide_aq(), air_temp = "°F")
  expect_equal(aq2$air_temp, c(68, 77))
})

test_that("a named vector spec is accepted", {
  aq <- convert_units(wide_aq(), c(o3 = "ppb", ws = "knot"))
  expect_equal(aq$o3, c(20, 30))
  expect_equal(attr(aq, "units")[["ws"]], "knot")
})

# A long observations tibble, matching get_observations(): one row per
# (parameter, hour), units in a `units` column.
long_obs2 <- function() {
  dates <- DPE:::.aq_posixct(rep("2018-12-05", 2L), c(8L, 9L))
  tibble::tibble(
    site_id        = rep(39L, 6L),
    site_name      = rep("Rozelle", 6L),
    date           = rep(dates, 3L),
    parameter_code = rep(c("OZONE", "CO", "PM2.5"), each = 2L),
    units          = rep(c("pphm", "ppm", "ug/m3"), each = 2L),
    value          = c(2.0, 3.0, 0.5, 1.0, 12.3, 15.0)
  )
}

test_that("convert_units works on a long get_observations tibble", {
  obs <- convert_units(long_obs2(), o3 = "ppb", pm25 = "mg/m3")

  o3_rows <- obs$parameter_code == "OZONE"
  expect_equal(obs$value[o3_rows], c(20, 30))           # pphm -> ppb
  expect_equal(unique(obs$units[o3_rows]), "ppb")

  pm_rows <- obs$parameter_code == "PM2.5"
  expect_equal(obs$value[pm_rows], c(0.0123, 0.0150))   # ug/m3 -> mg/m3
  expect_equal(unique(obs$units[pm_rows]), "mg/m3")

  # Untouched parameters keep their original values and units.
  co_rows <- obs$parameter_code == "CO"
  expect_equal(obs$value[co_rows], c(0.5, 1.0))
  expect_equal(unique(obs$units[co_rows]), "ppm")
})

test_that("long format accepts either the raw code or the openair name", {
  by_code <- convert_units(long_obs2(), OZONE = "ppb")
  by_name <- convert_units(long_obs2(), o3 = "ppb")
  expect_equal(by_code$value, by_name$value)
})

test_that("long format supports gas mass <-> mixing ratio and errors otherwise", {
  vm <- 22.41396 * (298.15 / 273.15)
  obs <- convert_units(long_obs2(), co = "mg/m3")
  co_rows <- obs$parameter_code == "CO"
  # ppm -> ppb -> ug/m3 -> mg/m3
  expect_equal(obs$value[co_rows], c(0.5, 1.0) * 1000 * 28.01 / vm / 1000,
               tolerance = 1e-6)

  expect_error(convert_units(long_obs2(), pm25 = "ppb"), "molar mass")
  expect_error(convert_units(long_obs2(), nope = "ppb"), "not found")
})

test_that("a list of frames converts each frame that has the column", {
  frames <- list(hourly = wide_aq(), daily = wide_aq())
  out <- convert_units(frames, o3 = "ppb")
  expect_equal(out$hourly$o3, c(20, 30))
  expect_equal(out$daily$o3, c(20, 30))

  # A column present in no frame errors.
  expect_error(convert_units(frames, nope = "ppb"), "any frame")
})

test_that("the API's rain and solar units are understood", {
  x <- tibble::tibble(rain = c(10, 20), solar = c(500, 1000))
  attr(x, "units") <- c(rain = "mm/m\u00b2", solar = "W/m\u00b2")
  out <- convert_units(x, rain = "cm", solar = "kW/m2")
  expect_equal(out$rain, c(1, 2))
  expect_equal(out$solar, c(0.5, 1))
})
