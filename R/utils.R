# Small internal helpers shared across the package.

# Coerce a user-supplied date (Date object or "YYYY-MM-DD" string) to the ISO
# date string the API expects. `arg` names the argument for error messages.
.coerce_date <- function(x, arg) {
  if (inherits(x, "Date")) {
    return(format(x, "%Y-%m-%d"))
  }
  if (is.character(x) && length(x) == 1L) {
    parsed <- as.Date(x, format = "%Y-%m-%d")
    if (is.na(parsed)) {
      rlang::abort(
        sprintf(
          "`%s` must be a Date or a 'YYYY-MM-DD' string, not '%s'.",
          arg,
          x
        )
      )
    }
    return(format(parsed, "%Y-%m-%d"))
  }
  rlang::abort(sprintf(
    "`%s` must be a single Date or 'YYYY-MM-DD' string.",
    arg
  ))
}

# Convert a scalar field across a list of JSON records into an atomic vector,
# mapping NULL/absent entries to `default`. Uses unlist() so that JSON numbers
# (always parsed as doubles) and NA fills promote to a common type; callers wrap
# the result in as.integer()/as.numeric()/as.character() as needed.
.pluck_col <- function(records, name, default = NA) {
  vals <- lapply(records, function(r) {
    v <- r[[name]]
    if (is.null(v)) default else v
  })
  unlist(vals, use.names = FALSE)
}

# A character field across records, with the API's stray leading/trailing
# spaces removed (e.g. "Wind Speed (10m)  ").
.pluck_chr <- function(records, name) {
  trimws(as.character(.pluck_col(records, name, NA_character_)))
}
