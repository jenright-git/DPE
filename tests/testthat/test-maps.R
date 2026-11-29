# Clear the cached current parameters for the duration of a test.
reset_site_params <- function(env = parent.frame()) {
  cache <- DPE:::.aq_cache
  old <- cache$site_parameters
  cache$site_parameters <- NULL
  withr::defer(cache$site_parameters <- old, envir = env)
}

# Current observations: Rozelle (39) reports PM10 and WSP, Aberdeen (336) TEMP;
# Camberwell (2330) has no current data.
mock_current <- function(env = parent.frame()) {
  mock_api(c(make_records(c("WSP", "PM10"), site = 39),
             make_records("TEMP", site = 336)), env = env)
}

test_that(".current_site_parameters lists each site's parameters, cached", {
  seed_sites()
  reset_site_params()
  seen <- mock_current()

  params <- DPE:::.current_site_parameters()
  expect_equal(params$site_id, c(39L, 336L))
  expect_equal(params$parameters, c("PM10, WSP", "TEMP"))
  expect_match(params$html[1], "PM10 description")
  expect_match(params$html[1], "µg/m³", fixed = TRUE)
  # The current-observations request uses an empty body.
  expect_identical(seen$bodies[[1]], "")

  DPE:::.current_site_parameters()
  expect_length(seen$bodies, 1L)
})

test_that(".current_site_parameters warns and returns NULL on failure", {
  seed_sites()
  reset_site_params()
  mock_api(respond = function(body) httr2::response(status_code = 500L))
  expect_warning(out <- DPE:::.current_site_parameters(), "current parameters")
  expect_null(out)
})

test_that(".sites_sf builds popups and flags sites without current data", {
  skip_if_not_installed("sf")
  seed_sites()
  reset_site_params()
  mock_current()

  pts <- DPE:::.sites_sf(make_sites())
  expect_s3_class(pts, "sf")
  expect_equal(pts$status, c("active", "active", "offline"))
  expect_match(pts$popup[1], "Site ID: <b>39</b>", fixed = TRUE)
  expect_match(pts$popup[1], "PM10")
  expect_match(pts$popup[3], "No current data")

  # parameters = FALSE makes no request and treats every site as active.
  reset_site_params()
  seen <- mock_current()
  pts <- DPE:::.sites_sf(make_sites(), parameters = FALSE)
  expect_equal(unique(pts$status), "active")
  expect_length(seen$bodies, 0L)
})

test_that("map_sites returns a maplibre widget, optionally subset", {
  skip_if_not_installed("mapgl")
  skip_if_not_installed("sf")
  seed_sites()
  reset_site_params()
  mock_current()

  m <- map_sites()
  expect_s3_class(m, "maplibregl")
  expect_s3_class(map_sites("Rozelle"), "maplibregl")
  expect_error(map_sites("nowhere"), "No monitoring site")
})

test_that("map_nearest returns a maplibre widget", {
  skip_if_not_installed("mapgl")
  skip_if_not_installed("sf")
  seed_sites()
  reset_site_params()
  mock_current()

  m <- map_nearest(-33.87, 151.17, n = 2)
  expect_s3_class(m, "maplibregl")
  expect_error(map_nearest("a", 151), "single number")
})

test_that(".html_escape escapes markup", {
  expect_equal(DPE:::.html_escape("<a & 'b'>"), "&lt;a &amp; &#39;b&#39;&gt;")
})
