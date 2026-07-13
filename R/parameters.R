#' List measured parameters
#'
#' Retrieves the parameter (pollutant and meteorological) details from the DPIE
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
    parameter_code        = as.character(.pluck_col(records, "ParameterCode", NA_character_)),
    parameter_description = as.character(.pluck_col(records, "ParameterDescription", NA_character_)),
    units                 = as.character(.pluck_col(records, "Units", NA_character_)),
    units_description     = as.character(.pluck_col(records, "UnitsDescription", NA_character_)),
    category              = as.character(.pluck_col(records, "Category", NA_character_)),
    subcategory           = as.character(.pluck_col(records, "SubCategory", NA_character_)),
    frequency             = as.character(.pluck_col(records, "Frequency", NA_character_))
  )

  .aq_cache$parameters <- params
  params
}
