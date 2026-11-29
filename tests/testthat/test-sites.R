test_that(".resolve_sites passes numeric IDs through", {
  expect_equal(DPE:::.resolve_sites(c(39, 336)), c(39L, 336L))
  expect_equal(DPE:::.resolve_sites(336L), 336L)
})

test_that(".resolve_sites treats digit strings as IDs without a lookup", {
  # No sites seeded: purely numeric-string input must not require the network.
  expect_equal(DPE:::.resolve_sites(c("39", "336")), c(39L, 336L))
})

test_that(".resolve_sites matches names case-insensitively and mixes with IDs", {
  seed_sites()
  expect_equal(DPE:::.resolve_sites("rozelle"), 39L)
  expect_equal(DPE:::.resolve_sites(c("Aberdeen", 5)), c(336L, 5L))
})

test_that(".resolve_sites errors on unknown and ambiguous names", {
  seed_sites()
  expect_error(DPE:::.resolve_sites("nowhere"), "No monitoring site")
  # "e" is a substring of every fixture site name -> ambiguous.
  expect_error(DPE:::.resolve_sites("e"), "ambiguous")
})

test_that(".resolve_sites rejects empty input", {
  expect_error(DPE:::.resolve_sites(NULL))
  expect_error(DPE:::.resolve_sites(character(0)))
})

test_that("nearest_sites ranks sites by distance", {
  seed_sites()
  near <- nearest_sites(-33.87, 151.17, n = 2)
  expect_equal(near$site_name, c("Rozelle", "Camberwell"))
  expect_true(near$distance_km[1] < 2)
  expect_true(all(diff(near$distance_km) >= 0))
  expect_error(nearest_sites("a", 151), "single number")
})

test_that(".haversine_km gives known distances", {
  # Sydney to Newcastle is roughly 117 km.
  expect_equal(DPE:::.haversine_km(-33.8688, 151.2093, -32.9283, 151.7817),
               117, tolerance = 0.02)
})
