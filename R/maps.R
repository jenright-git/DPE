#' Map the air quality monitoring sites
#'
#' Draws an interactive overview map of the monitoring sites with
#' \pkg{mapgl}. Hover over a station for its name, and click it for a popup
#' with its ID, region, coordinates and the parameters it currently measures.
#'
#' The parameters come from the API's current-observations request (one quick
#' call for every site), so they show what each station reported in the latest
#' hour. Stations with no current data - mostly closed or temporary sites - are
#' drawn in grey. Historical data may still be available for them.
#'
#' @param sites Optional site IDs and/or names (as for [get_observations()]) to
#'   map. Default `NULL` maps every site that has coordinates.
#' @param parameters Logical. List each station's current parameters in its
#'   popup, and grey out stations with no current data? Default `TRUE`. Set
#'   `FALSE` to skip that API call.
#' @param style Basemap style passed to [mapgl::maplibre()]. Defaults to the
#'   light CARTO Positron basemap, which needs no API key.
#' @param ... Further arguments passed to [mapgl::maplibre()], e.g. `height`
#'   or `projection`.
#'
#' @return A \pkg{mapgl} `maplibregl` htmlwidget. Print it to view, or save it
#'   with [htmlwidgets::saveWidget()]. Add more layers with the usual
#'   \pkg{mapgl} functions.
#'
#' @seealso [map_nearest()] to map the stations closest to a location.
#'
#' @examples
#' \dontrun{
#' map_sites()
#'
#' # Just the Upper Hunter stations, by name
#' map_sites(c("Muswellbrook", "Singleton", "Aberdeen"))
#' }
#' @export
map_sites <- function(sites = NULL,
                      parameters = TRUE,
                      style = NULL,
                      ...) {
  .check_map_pkgs()
  tbl <- .mappable_sites()
  if (!is.null(sites)) {
    tbl <- tbl[tbl$site_id %in% .resolve_sites(sites), , drop = FALSE]
    if (nrow(tbl) == 0L) {
      rlang::abort("None of `sites` has coordinates to map.")
    }
  }

  pts <- .sites_sf(tbl, parameters)
  .site_layers(.base_map(pts, style, ...), pts, id = "sites") |>
    .status_legend(pts)
}

#' Map the monitoring sites nearest a location
#'
#' The map companion to [nearest_sites()]: marks the location, numbers the `n`
#' nearest stations by rank and joins each to the location with a line. Hover
#' over a station or line for its distance, and click a station for its popup
#' (as in [map_sites()]). The other stations are shown small and grey for
#' context.
#'
#' @inheritParams nearest_sites
#' @inheritParams map_sites
#'
#' @return A \pkg{mapgl} `maplibregl` htmlwidget, zoomed to the location and
#'   its nearest stations.
#'
#' @seealso [nearest_sites()] for the same sites as a table.
#'
#' @examples
#' \dontrun{
#' # Stations nearest Newcastle
#' map_nearest(-32.93, 151.78)
#' }
#' @export
map_nearest <- function(lat, lon, n = 5,
                        parameters = TRUE,
                        style = NULL,
                        ...) {
  .check_map_pkgs()
  near <- nearest_sites(lat, lon, n = n)
  near$rank <- seq_len(nrow(near))
  near$distance_label <- sprintf("%.1f km", near$distance_km)

  near_pts <- .sites_sf(near, parameters)
  near_pts$tooltip <- paste0(near_pts$rank, ". ", near_pts$site_name,
                             " (", near_pts$distance_label, ")")
  near_pts$popup <- paste0(
    near_pts$popup,
    "<div style='margin-top:6px'><b>Distance:</b> ",
    near_pts$distance_label, "</div>"
  )

  others <- .mappable_sites()
  others <- others[!others$site_id %in% near$site_id, , drop = FALSE]
  other_pts <- .sites_sf(others, parameters = FALSE)

  here <- sf::st_as_sf(
    data.frame(longitude = lon, latitude = lat,
               label = sprintf("Location (%.4f, %.4f)", lat, lon)),
    coords = c("longitude", "latitude"), crs = 4326
  )

  links <- sf::st_sf(
    distance_label = paste0(near$site_name, ": ", near$distance_label),
    geometry = sf::st_sfc(
      lapply(seq_len(nrow(near)), function(i) {
        sf::st_linestring(rbind(c(lon, lat),
                                c(near$longitude[i], near$latitude[i])))
      }),
      crs = 4326
    )
  )

  map <- .base_map(c(sf::st_geometry(near_pts), sf::st_geometry(here)),
                   style, ...)

  map |>
    mapgl::add_circle_layer(
      id = "other-sites", source = other_pts,
      circle_color = .map_cols$offline, circle_radius = 3,
      circle_opacity = 0.6, tooltip = "site_name"
    ) |>
    mapgl::add_line_layer(
      id = "links", source = links,
      line_color = .map_cols$link, line_width = 2,
      line_dasharray = c(2, 2), tooltip = "distance_label"
    ) |>
    .site_layers(near_pts, id = "nearest", radius = 11, label = "rank") |>
    mapgl::add_markers(here, color = .map_cols$location, popup = "label") |>
    .status_legend(near_pts)
}

# Colours used on the maps.
.map_cols <- list(
  active   = "#0F6E8C",
  offline  = "#9AA0A6",
  link     = "#E8590C",
  location = "#C92A2A"
)

.check_map_pkgs <- function() {
  rlang::check_installed(c("mapgl", "sf"), reason = "to draw maps.")
}

# Sites with coordinates (the API's regional aggregate IDs have none).
.mappable_sites <- function() {
  sites <- get_sites()
  sites[!is.na(sites$latitude) & !is.na(sites$longitude), , drop = FALSE]
}

# Turn a sites table into an sf point layer with the columns the map layers
# use: `status`, `colour`, `tooltip` and an HTML `popup`.
.sites_sf <- function(sites, parameters = TRUE) {
  params <- if (isTRUE(parameters)) .current_site_parameters() else NULL

  if (is.null(params)) {
    sites$status <- "active"
    param_html <- rep("", nrow(sites))
  } else {
    idx <- match(sites$site_id, params$site_id)
    sites$status <- ifelse(is.na(idx), "offline", "active")
    param_html <- ifelse(
      is.na(idx),
      paste0("<div style='margin-top:6px;color:#666'><i>No current data - ",
             "the station may be closed or offline.</i></div>"),
      paste0("<div style='margin-top:6px'><b>Parameters</b>",
             params$html[idx], "</div>")
    )
  }

  sites$colour <- unlist(.map_cols[sites$status], use.names = FALSE)
  sites$tooltip <- sites$site_name
  sites$popup <- paste0(
    "<div style='font-size:12px;line-height:1.35;max-width:320px'>",
    "<div style='font-size:14px;font-weight:600'>",
    .html_escape(sites$site_name), "</div>",
    "<div>Site ID: <b>", sites$site_id, "</b></div>",
    "<div>Region: ", .html_escape(sites$region), "</div>",
    "<div>", sprintf("%.4f, %.4f", sites$latitude, sites$longitude), "</div>",
    param_html,
    "</div>"
  )

  sf::st_as_sf(sites, coords = c("longitude", "latitude"), crs = 4326,
               remove = FALSE)
}

# The parameters each site reported in the current hour, from the API's
# current-observations request (cached for the session). Returns a tibble of
# `site_id`, `parameters` (comma-separated codes) and `html` (popup list), or
# NULL with a warning if the request fails.
.current_site_parameters <- function() {
  if (!is.null(.aq_cache$site_parameters)) {
    return(.aq_cache$site_parameters)
  }

  obs <- tryCatch(
    .flatten_observations(.aq_post("get_Observations", "")),
    error = function(e) {
      rlang::warn(c(
        "Couldn't fetch the stations' current parameters; mapping without them.",
        i = conditionMessage(e)
      ))
      NULL
    }
  )
  if (is.null(obs)) return(NULL)

  # Hourly averages only: skips the air quality index and rolling averages.
  obs <- obs[obs$category == "Averages" & obs$subcategory == "Hourly" &
               obs$frequency == "Hourly average", , drop = FALSE]
  obs <- obs[!duplicated(obs[c("site_id", "parameter_code")]), , drop = FALSE]
  obs <- obs[order(obs$site_id, obs$parameter_code), , drop = FALSE]

  by_site <- split(obs, obs$site_id)
  out <- tibble::tibble(
    site_id = as.integer(names(by_site)),
    parameters = vapply(by_site, function(d) {
      paste(d$parameter_code, collapse = ", ")
    }, character(1), USE.NAMES = FALSE),
    html = vapply(by_site, function(d) {
      paste0(
        "<table style='border-collapse:collapse;margin-top:2px'>",
        paste0("<tr><td style='padding:0 8px 0 0;font-weight:600'>",
               .html_escape(d$parameter_code), "</td><td>",
               .html_escape(d$parameter_description),
               "</td><td style='padding-left:8px;color:#666'>",
               .html_escape(ifelse(is.na(d$units), "", d$units)),
               "</td></tr>",
               collapse = ""),
        "</table>"
      )
    }, character(1), USE.NAMES = FALSE)
  )

  .aq_cache$site_parameters <- out
  out
}

# A maplibre map on the basemap `style`, zoomed to the extent of `geom`.
.base_map <- function(geom, style = NULL, ...) {
  if (is.null(style)) style <- mapgl::carto_style("positron")
  bbox <- sf::st_bbox(geom)
  # Pad the extent so edge markers aren't clipped (and a lone point gets an
  # area to zoom to).
  pad <- max(0.05, 0.08 * max(bbox["xmax"] - bbox["xmin"],
                              bbox["ymax"] - bbox["ymin"]))
  bbox <- unname(c(bbox["xmin"] - pad, bbox["ymin"] - pad,
                   bbox["xmax"] + pad, bbox["ymax"] + pad))

  mapgl::maplibre(style = style, bounds = bbox, ...) |>
    mapgl::add_navigation_control() |>
    mapgl::add_fullscreen_control() |>
    mapgl::add_scale_control()
}

# Station circles coloured by status, with tooltips and popups; optionally a
# text label (e.g. the rank) drawn on each circle.
.site_layers <- function(map, pts, id, radius = 6, label = NULL) {
  map <- mapgl::add_circle_layer(
    map, id = id, source = pts,
    circle_color = mapgl::get_column("colour"),
    circle_radius = radius,
    circle_stroke_color = "#FFFFFF", circle_stroke_width = 1.5,
    tooltip = "tooltip", popup = "popup",
    hover_options = list(circle_radius = radius * 1.4)
  )
  if (!is.null(label)) {
    map <- mapgl::add_symbol_layer(
      map, id = paste0(id, "-labels"), source = pts,
      text_field = mapgl::get_column(label),
      text_font = list("Open Sans Bold"),
      text_size = 12, text_color = "#FFFFFF",
      text_allow_overlap = TRUE
    )
  }
  map
}

# Legend for station status, shown only when both statuses are on the map.
.status_legend <- function(map, pts) {
  if (!all(c("active", "offline") %in% pts$status)) {
    return(map)
  }
  mapgl::add_categorical_legend(
    map,
    legend_title = "Monitoring stations",
    values = c("Reporting now", "No current data"),
    colors = c(.map_cols$active, .map_cols$offline),
    patch_shape = "circle",
    position = "bottom-right"
  )
}

.html_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("'", "&#39;", x, fixed = TRUE)
}
