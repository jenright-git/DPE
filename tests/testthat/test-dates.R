d <- as.Date

test_that("a start bound is the first day of the period it names", {
  start <- function(x) DPE:::.parse_date_bound(x, "start")
  expect_equal(start(2018), d("2018-01-01"))
  expect_equal(start("2018"), d("2018-01-01"))
  expect_equal(start("2018-06"), d("2018-06-01"))
  expect_equal(start("06/2018"), d("2018-06-01"))
  expect_equal(start("2018-06-15"), d("2018-06-15"))
  expect_equal(start("2018/6/5"), d("2018-06-05"))
  expect_equal(start("15/06/2018"), d("2018-06-15"))
  expect_equal(start(d("2018-06-15")), d("2018-06-15"))
  expect_equal(start(as.POSIXct("2018-06-15 23:00", tz = "Etc/GMT-10")),
               d("2018-06-15"))
})

test_that("an end bound is the last day of the period it names", {
  end <- function(x) DPE:::.parse_date_bound(x, "end")
  expect_equal(end(2018), d("2018-12-31"))
  expect_equal(end("2018-02"), d("2018-02-28"))
  expect_equal(end("2020-02"), d("2020-02-29"))
  expect_equal(end("12/2018"), d("2018-12-31"))
  expect_equal(end("2018-06-15"), d("2018-06-15"))
})

test_that("malformed or impossible dates are rejected", {
  start <- function(x) DPE:::.parse_date_bound(x, "start", "start")
  expect_error(start("not-a-date"), "`start` must be a single date")
  expect_error(start("2018-13"), "single date")
  expect_error(start("30/02/2018"), "single date")
  expect_error(start(20180615), "single date")
  expect_error(start(c("2018", "2019")), "single date")
  expect_error(start(NA), "single date")
})

test_that("year gives one whole-year chunk per year", {
  ch <- DPE:::.date_chunks(year = c(2016, 2015, 2018))
  expect_equal(ch$start, d(c("2015-01-01", "2016-01-01", "2018-01-01")))
  expect_equal(ch$end, d(c("2015-12-31", "2016-12-31", "2018-12-31")))
})

test_that("start / end are split into consecutive one-year windows", {
  ch <- DPE:::.date_chunks(start = "2017-11", end = "2019-02")
  expect_equal(ch$start, d(c("2017-11-01", "2018-11-01")))
  expect_equal(ch$end, d(c("2018-10-31", "2019-02-28")))

  # A short period across New Year stays one request.
  expect_equal(nrow(DPE:::.date_chunks(start = "2018-12", end = "2019-01")), 1L)
  expect_equal(nrow(DPE:::.date_chunks(start = "2018-06-15", end = "2018-06-15")), 1L)
  # Exactly one calendar year is one window.
  expect_equal(nrow(DPE:::.date_chunks(start = "2018", end = "2018")), 1L)
})

test_that("end defaults to today", {
  ch <- DPE:::.date_chunks(start = format(Sys.Date() - 3, "%Y-%m-%d"))
  expect_equal(ch$end[nrow(ch)], DPE:::.aq_today())
})

test_that("period arguments are validated", {
  expect_error(DPE:::.date_chunks(), "Supply a period")
  expect_error(DPE:::.date_chunks(year = 2018, start = "2018"), "not both")
  expect_error(DPE:::.date_chunks(year = 2018.5), "whole years")
  expect_error(DPE:::.date_chunks(start = "2019", end = "2018"), "is before")
})
