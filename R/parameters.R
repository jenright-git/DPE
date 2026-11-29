#' List measured parameters
#'
#' Retrieves the parameter (pollutant and meteorological) details from the NSW
#' Air Quality API (`get_ParameterDetails` endpoint). This is a useful reference
#' for the valid `parameters`, `categories`, `subcategories` and `frequency`
#' combinations accepted by [get_observations()].
#'
#' @param refresh Logical. If `TRUE`, ignore the session cache and refetch.
#'
#' @return A [tibble][tibble::tibble] with columns `parameter_code`,
#'   `parameter_description`, `units`, `units_description`, `category`,
#'   `subcategory` and `frequency`.
#'
#' @examples
#' \dontrun{
#' get_parameters()
#' }
#' @export
get_parameters <- function(refresh = FALSE) {
  if (!refresh && !is.null(.aq_cache$parameters)) {
    return(.aq_cache$parameters)
  }

  records <- .aq_get("get_ParameterDetails")

  params <- tibble::tibble(
    parameter_code        = .pluck_chr(records, "ParameterCode"),
    parameter_description = .pluck_chr(records, "ParameterDescription"),
    units                 = .pluck_chr(records, "Units"),
    units_description     = .pluck_chr(records, "UnitsDescription"),
    category              = .pluck_chr(records, "Category"),
    subcategory           = .pluck_chr(records, "SubCategory"),
    frequency             = .pluck_chr(records, "Frequency")
  )

  .aq_cache$parameters <- params
  params
}
