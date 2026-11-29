# Internal HTTP client for the NSW Air Quality API.
#
# The public data-fetching functions (get_sites(), get_parameters(),
# get_observations()) all route their requests through the two helpers below so
# that base URL, user agent, retry and error handling live in one place.

# Base URL for all three API endpoints.
.aq_base <- "https://data.airquality.nsw.gov.au/api/Data/"

# Build a base request for `endpoint` with shared configuration applied.
.aq_request <- function(endpoint) {
  httr2::request(.aq_base) |>
    httr2::req_url_path_append(endpoint) |>
    httr2::req_user_agent("DPE R package (https://github.com/jenright-git/DPE)") |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_error(body = .aq_error_body)
}

# Turn a non-2xx response into an informative error message.
.aq_error_body <- function(resp) {
  msg <- tryCatch(
    httr2::resp_body_string(resp),
    error = function(e) ""
  )
  paste0(
    "NSW Air Quality API request failed (HTTP ",
    httr2::resp_status(resp),
    ").",
    if (nzchar(msg)) paste0("\n", msg) else ""
  )
}

# GET an endpoint (get_SiteDetails / get_ParameterDetails) and return parsed
# JSON as a list of records.
.aq_get <- function(endpoint) {
  .aq_request(endpoint) |>
    httr2::req_perform() |>
    httr2::resp_body_json(simplifyVector = FALSE)
}

# POST to get_Observations. `body` may be a named list (historical query) or the
# empty string "" (current real-time hourly data). Returns parsed JSON as a list
# of records.
.aq_post <- function(endpoint, body) {
  req <- .aq_request(endpoint)

  req <- if (is.character(body) && length(body) == 1L && !nzchar(body)) {
    # Current-observations mode: the API expects an empty body.
    httr2::req_body_raw(req, "", type = "application/json")
  } else {
    # auto_unbox = TRUE keeps the scalar StartDate/EndDate as JSON strings; the
    # array-valued fields (Parameters, Sites, ...) are built as lists in
    # get_observations() so they always serialise as JSON arrays, even length-1.
    httr2::req_body_json(req, body, auto_unbox = TRUE)
  }

  req |>
    httr2::req_perform() |>
    httr2::resp_body_json(simplifyVector = FALSE)
}
