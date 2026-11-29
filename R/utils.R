# Small internal helpers shared across the package.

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
