# Session-level cache so repeated site-name lookups don't refetch the site list.
.aq_cache <- new.env(parent = emptyenv())

#' List air quality monitoring sites
#'
#' Retrieves the monitoring site details from the NSW Air Quality API
#' (`get_SiteDetails` endpoint). The result is cached for the current R session;
#' pass `refresh = TRUE` to force a fresh download.
#'
#' @param refresh Logical. If `TRUE`, ignore the session cache and refetch.
#'
#' @return A [tibble][tibble::tibble] with one row per site and columns
#'   `site_id`, `site_name`, `longitude`, `latitude` and `region`.
#'
#' @examples
#' \dontrun{
#' get_sites()
#' }
#' @export
get_sites <- function(refresh = FALSE) {
  if (!refresh && !is.null(.aq_cache$sites)) {
    return(.aq_cache$sites)
  }

  records <- .aq_get("get_SiteDetails")

  sites <- tibble::tibble(
    site_id = as.integer(.pluck_col(records, "Site_Id", NA_integer_)),
    site_name = .pluck_chr(records, "SiteName"),
    longitude = as.numeric(.pluck_col(records, "Longitude", NA_real_)),
    latitude = as.numeric(.pluck_col(records, "Latitude", NA_real_)),
    region = .pluck_chr(records, "Region")
  )

  .aq_cache$sites <- sites
  sites
}

#' Find the monitoring sites nearest a location
#'
#' Ranks the monitoring sites by great-circle distance from a point - handy for
#' finding the closest station to a project site, in the spirit of
#' `worldmet::getMeta()`. Sites without coordinates (the API's regional
#' aggregate IDs) are excluded.
#'
#' @param lat,lon Latitude and longitude of the location, in decimal degrees
#'   (WGS84; latitudes in NSW are negative).
#' @param n Number of sites to return. Default 5.
#'
#' @return The `n` nearest rows of [get_sites()], with an added `distance_km`
#'   column, nearest first.
#'
#' @examples
#' \dontrun{
#' # Stations nearest Newcastle
#' near <- nearest_sites(-32.93, 151.78)
#' aq <- import_dpe(near$site_id[1], year = 2023)
#' }
#' @export
nearest_sites <- function(lat, lon, n = 5) {
  if (!is.numeric(lat) || !is.numeric(lon) || length(lat) != 1L ||
      length(lon) != 1L || is.na(lat) || is.na(lon)) {
    rlang::abort("`lat` and `lon` must each be a single number in decimal degrees.")
  }
  sites <- get_sites()
  sites <- sites[!is.na(sites$latitude) & !is.na(sites$longitude), , drop = FALSE]
  sites$distance_km <- .haversine_km(lat, lon, sites$latitude, sites$longitude)
  sites <- sites[order(sites$distance_km), , drop = FALSE]
  utils::head(sites, n)
}

# Great-circle distance in km between one point and a vector of points.
.haversine_km <- function(lat1, lon1, lat2, lon2) {
  rad <- pi / 180
  dlat <- (lat2 - lat1) * rad
  dlon <- (lon2 - lon1) * rad
  a <- sin(dlat / 2)^2 + cos(lat1 * rad) * cos(lat2 * rad) * sin(dlon / 2)^2
  2 * 6371.0088 * asin(pmin(1, sqrt(a)))
}

# Resolve a mixed vector of site IDs and/or site names to integer site IDs.
#
# Numeric entries (or strings that are purely digits) are treated as IDs and
# passed through. Character entries are matched case-insensitively against
# `site_name`: an exact match wins, otherwise a single unique partial match is
# accepted. Unmatched or ambiguous names raise an informative error.
.resolve_sites <- function(sites) {
  if (is.null(sites) || length(sites) == 0L) {
    rlang::abort("`sites` must contain at least one site ID or name.")
  }

  # Numeric vector: already IDs.
  if (is.numeric(sites)) {
    return(as.integer(sites))
  }

  sites <- as.character(sites)
  is_id <- grepl("^[0-9]+$", trimws(sites))

  ids <- integer(length(sites))
  ids[is_id] <- as.integer(trimws(sites[is_id]))

  if (any(!is_id)) {
    site_tbl <- get_sites()
    names_lc <- tolower(site_tbl$site_name)

    for (i in which(!is_id)) {
      query <- tolower(trimws(sites[i]))

      match_idx <- which(names_lc == query)
      if (length(match_idx) == 0L) {
        match_idx <- grep(query, names_lc, fixed = TRUE)
      }

      if (length(match_idx) == 0L) {
        rlang::abort(sprintf(
          "No monitoring site matches name '%s'. See `get_sites()` for valid names.",
          sites[i]
        ))
      }
      if (length(match_idx) > 1L) {
        rlang::abort(sprintf(
          "Site name '%s' is ambiguous; it matches: %s. Use a more specific name or a site ID.",
          sites[i],
          paste(site_tbl$site_name[match_idx], collapse = ", ")
        ))
      }
      ids[i] <- site_tbl$site_id[match_idx]
    }
  }

  ids
}
