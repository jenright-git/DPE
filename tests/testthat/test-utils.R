test_that(".coerce_date accepts Date objects and ISO strings", {
  expect_equal(DPE:::.coerce_date(as.Date("2020-01-02"), "start_date"), "2020-01-02")
  expect_equal(DPE:::.coerce_date("2020-01-02", "start_date"), "2020-01-02")
})

test_that(".coerce_date rejects malformed input", {
  expect_error(DPE:::.coerce_date("not-a-date", "start_date"))
  expect_error(DPE:::.coerce_date(20200102, "start_date"))
  expect_error(DPE:::.coerce_date(c("2020-01-01", "2020-01-02"), "start_date"))
})

test_that(".pluck_col fills NULLs with the default and promotes types", {
  recs <- list(list(a = 1), list(a = NULL), list(a = 3))
  expect_equal(as.numeric(DPE:::.pluck_col(recs, "a", NA_real_)), c(1, NA, 3))

  chr <- list(list(a = "x"), list(b = 1), list(a = "z"))
  expect_equal(as.character(DPE:::.pluck_col(chr, "a", NA_character_)), c("x", NA, "z"))
})

test_that(".pluck_chr trims the API's padded strings", {
  recs <- list(list(a = "Wind Speed (10m)  "), list(a = NULL))
  expect_equal(DPE:::.pluck_chr(recs, "a"), c("Wind Speed (10m)", NA))
})
