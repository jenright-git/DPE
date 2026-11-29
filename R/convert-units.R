# Unit conversion for openair-ready data frames. `convert_units()` rescales the
# pollutant/met columns produced by `as_openair()` into requested units and
# updates the `"units"` attribute, erroring whenever a conversion is not
# physically possible (unknown unit, incompatible dimensions, or a mass <->
# volume-mixing-ratio conversion for something with no molar mass).

# Molar masses (g/mol) for the gases we can move between a mass concentration
# (ug/m3 and friends) and a volume mixing ratio (ppb and friends). Keyed by the
# openair column name. Particulates (pm10, pm25, tsp, neph) are deliberately
# absent: they have no single molecular weight, so mass <-> ppb is undefined and
# must error rather than guess.
.molar_mass <- c(
  o3  = 48.00,   # ozone
  no2 = 46.01,   # nitrogen dioxide
  no  = 30.01,   # nitric oxide
  co  = 28.01,   # carbon monoxide
  so2 = 64.06,   # sulfur dioxide
  nh3 = 17.03,   # ammonia
  h2s = 34.08,   # hydrogen sulfide
  co2 = 44.01,   # carbon dioxide
  ch4 = 16.04    # methane
)

# Canonical unit tokens grouped by physical dimension, each with a multiplicative
# factor to that dimension's base unit. Base units: ug/m3 (mass_conc), ppb
# (mixing_ratio), m/s (speed), deg (angle), percent (fraction), mm (length).
# Temperature is affine, so it carries no factor and is handled specially.
.unit_table <- list(
  "ug/m3"    = list(dim = "mass_conc",    factor = 1),
  "mg/m3"    = list(dim = "mass_conc",    factor = 1e3),
  "ng/m3"    = list(dim = "mass_conc",    factor = 1e-3),
  "g/m3"     = list(dim = "mass_conc",    factor = 1e6),
  "ppm"      = list(dim = "mixing_ratio", factor = 1e3),
  "ppb"      = list(dim = "mixing_ratio", factor = 1),
  "pphm"     = list(dim = "mixing_ratio", factor = 10),
  "ppt"      = list(dim = "mixing_ratio", factor = 1e-3),
  "m/s"      = list(dim = "speed",        factor = 1),
  "km/h"     = list(dim = "speed",        factor = 1 / 3.6),
  "mph"      = list(dim = "speed",        factor = 0.44704),
  "knot"     = list(dim = "speed",        factor = 0.514444),
  "deg"      = list(dim = "angle",        factor = 1),
  "rad"      = list(dim = "angle",        factor = 180 / pi),
  "percent"  = list(dim = "fraction",     factor = 1),
  "fraction" = list(dim = "fraction",     factor = 100),
  "mm"       = list(dim = "length",       factor = 1),
  "cm"       = list(dim = "length",       factor = 10),
  "m"        = list(dim = "length",       factor = 1e3),
  "w/m2"     = list(dim = "irradiance",   factor = 1),
  "kw/m2"    = list(dim = "irradiance",   factor = 1e3),
  "degc"     = list(dim = "temperature",  factor = NA_real_),
  "degf"     = list(dim = "temperature",  factor = NA_real_),
  "k"        = list(dim = "temperature",  factor = NA_real_)
)

# Map the many ways a unit gets written to one canonical token in `.unit_table`.
# Anything not listed here falls through to `.normalise_unit()`'s cleaned form,
# which then fails the `.unit_table` lookup and produces an informative error.
.unit_synonyms <- c(
  "ug/m3" = "ug/m3", "ugm-3" = "ug/m3", "ugm3" = "ug/m3", "microg/m3" = "ug/m3",
  "mg/m3" = "mg/m3", "mgm-3" = "mg/m3", "mgm3" = "mg/m3",
  "ng/m3" = "ng/m3", "ngm-3" = "ng/m3", "ngm3" = "ng/m3",
  "g/m3"  = "g/m3",  "gm-3"  = "g/m3",  "gm3"  = "g/m3",
  "ppm" = "ppm", "ppmv" = "ppm",
  "ppb" = "ppb", "ppbv" = "ppb",
  "pphm" = "pphm",
  "ppt" = "ppt", "pptv" = "ppt",
  "m/s" = "m/s", "ms-1" = "m/s", "mps" = "m/s",
  "km/h" = "km/h", "kmh-1" = "km/h", "kmh" = "km/h", "kph" = "km/h",
  "mph" = "mph",
  "knot" = "knot", "knots" = "knot", "kt" = "knot", "kn" = "knot",
  "deg" = "deg", "degree" = "deg", "degrees" = "deg",
  "rad" = "rad", "radian" = "rad", "radians" = "rad",
  "percent" = "percent", "%" = "percent", "pct" = "percent",
  "fraction" = "fraction",
  "mm" = "mm", "cm" = "cm", "m" = "m",
  # The API reports rain as "mm/m2" (litres per square metre), which is a depth
  # in mm.
  "mm/m2" = "mm", "l/m2" = "mm",
  "w/m2" = "w/m2", "wm-2" = "w/m2", "kw/m2" = "kw/m2", "kwm-2" = "kw/m2",
  "degc" = "degc", "c" = "degc", "celsius" = "degc", "degreescelsius" = "degc",
  "degf" = "degf", "f" = "degf", "fahrenheit" = "degf",
  "k" = "k", "kelvin" = "k"
)

# Reduce a free-text unit string to a canonical token. Lower-cases, folds the
# micro sign / Greek mu to "u", superscripts to digits, the degree sign to
# "deg", strips spaces and caret exponents, then applies `.unit_synonyms`.
.normalise_unit <- function(u) {
  if (length(u) == 0L || is.na(u)) {
    return(NA_character_)
  }
  x <- tolower(trimws(u))
  # Unicode escapes keep the package source ASCII-only (an R CMD check rule).
  x <- gsub("\u00b5|\u03bc", "u", x)  # micro sign / Greek mu -> u
  x <- gsub("\u00b3", "3", x)          # superscript three -> 3
  x <- gsub("\u00b2", "2", x)          # superscript two   -> 2
  x <- gsub("\u00b0", "deg", x)        # degree sign -> "deg" (so "degC" -> "degc")
  x <- gsub("[\\^[:space:]]+", "", x)  # drop carets and whitespace
  hit <- .unit_synonyms[x]
  if (is.na(hit)) x else unname(hit)
}

# Look up a canonical token's dimension + base factor, or abort naming the
# offending column and raw unit so the user knows exactly what failed.
.unit_lookup <- function(canonical, raw, col, role) {
  info <- .unit_table[[canonical]]
  if (is.null(info)) {
    rlang::abort(sprintf(
      "Unrecognised %s unit '%s' for column '%s'. Supported units: %s.",
      role, raw, col, paste(names(.unit_table), collapse = ", ")
    ))
  }
  info
}

# Convert a temperature vector between Celsius / Fahrenheit / Kelvin via Celsius.
.convert_temperature <- function(v, from, to) {
  to_c   <- switch(from,
    degc = v,
    degf = (v - 32) * 5 / 9,
    k    = v - 273.15
  )
  switch(to,
    degc = to_c,
    degf = to_c * 9 / 5 + 32,
    k    = to_c + 273.15
  )
}

# Ideal-gas molar volume (L/mol) at the reference temperature (deg C) and
# pressure (kPa); 22.41396 L/mol is the molar volume at 0 deg C, 101.325 kPa.
.molar_volume <- function(ref_temp, ref_pressure) {
  22.41396 * ((ref_temp + 273.15) / 273.15) * (101.325 / ref_pressure)
}

# Convert one numeric vector `v` from unit `from` to unit `to` for column `col`.
# Handles same-dimension scaling, temperature (affine), and the gas-only
# mass_conc <-> mixing_ratio bridge; aborts on any genuinely impossible request.
.convert_measure <- function(v, from, to, col, mm, ref_temp, ref_pressure) {
  from_c <- .normalise_unit(from)
  to_c   <- .normalise_unit(to)

  fi <- .unit_lookup(from_c, from, col, "source")
  ti <- .unit_lookup(to_c,   to,   col, "target")

  if (identical(from_c, to_c)) {
    return(v)
  }

  # Same dimension: temperature is affine, everything else is a pure rescale.
  if (identical(fi$dim, ti$dim)) {
    if (fi$dim == "temperature") {
      return(.convert_temperature(v, from_c, to_c))
    }
    return(v * fi$factor / ti$factor)
  }

  # Different dimensions are only bridgeable between a mass concentration and a
  # volume mixing ratio, and only for a gas whose molar mass we know.
  bridge <- c(fi$dim, ti$dim)
  if (setequal(bridge, c("mass_conc", "mixing_ratio"))) {
    molar <- if (col %in% names(mm)) mm[[col]] else NA_real_
    if (is.null(molar) || is.na(molar)) {
      rlang::abort(sprintf(
        paste0("Cannot convert '%s' between mass concentration (%s) and mixing ",
               "ratio (%s): no molar mass is known for '%s'. Particulates have ",
               "no volume mixing ratio; for other gases pass `molar_mass = c(%s = <g/mol>)`."),
        col, from, to, col, col
      ))
    }
    vm <- .molar_volume(ref_temp, ref_pressure)
    if (fi$dim == "mass_conc") {
      base_ugm3 <- v * fi$factor            # -> ug/m3
      base_ppb  <- base_ugm3 * vm / molar   # ug/m3 -> ppb
      return(base_ppb / ti$factor)          # ppb -> target mixing ratio
    } else {
      base_ppb  <- v * fi$factor            # -> ppb
      base_ugm3 <- base_ppb * molar / vm    # ppb -> ug/m3
      return(base_ugm3 / ti$factor)         # ug/m3 -> target mass conc
    }
  }

  rlang::abort(sprintf(
    "Cannot convert column '%s' from '%s' (%s) to '%s' (%s): incompatible quantities.",
    col, from, fi$dim, to, ti$dim
  ))
}

#' Convert the units of an openair-ready data frame
#'
#' Rescales one or more measurement columns of a wide data frame from
#' [import_dpe()] / [as_openair()] into the units you ask for, and updates the
#' frame's `"units"` attribute to match. Each conversion is checked: if it is not
#' physically possible - an unrecognised unit, incompatible quantities (e.g. wind
#' speed to a temperature), or a mass-concentration to volume-mixing-ratio change
#' for something with no molar mass (e.g. `pm25`) - the call errors rather than
#' returning a wrong number.
#'
#' Supported conversions:
#' * **Mass concentration**: `ng/m3`, `ug/m3`, `mg/m3`, `g/m3`.
#' * **Volume mixing ratio**: `ppt`, `ppb`, `pphm`, `ppm`.
#' * **Mass concentration <-> volume mixing ratio** for known gases (o3, no2,
#'   no, co, so2, nh3, h2s, co2, ch4), using the ideal-gas molar volume at
#'   `ref_temp` / `ref_pressure`. Supply `molar_mass` to add or override gases.
#' * **Temperature**: `degc`, `degf`, `k`.
#' * **Wind speed**: `m/s`, `km/h`, `mph`, `knot`.
#' * **Angle** (`deg`, `rad`), **fraction** (`percent`, `fraction`),
#'   **length/rain** (`mm`, `cm`, `m`; the API's `mm/m2` is read as `mm`) and
#'   **irradiance** (`W/m2`, `kW/m2`).
#'
#' Unit strings are matched flexibly, so `"ug/m3"`, the micro-sign and superscript
#' form of the same, and `"ugm-3"` are all understood, as are `"degC"`, the degree-sign
#' form and `"celsius"`.
#'
#' Works on either shape the package produces:
#' * the **wide** frame from [import_dpe()] / [as_openair()] (units in an
#'   `attr(x, "units")` attribute, one column per parameter), and
#' * the **long** tibble from [get_observations()] (a `value` column tagged by
#'   `parameter_code`, with units in a `units` column). Only the rows for the
#'   requested parameters are rescaled, and their `units` column is updated.
#'
#' @param x A wide, openair-ready data frame from [import_dpe()] or
#'   [as_openair()] (carrying a `"units"` attribute), a long observations tibble
#'   from [get_observations()], or a named list of wide frames, in which case
#'   each requested column is converted in every frame that contains it.
#' @param ... Named `column = "unit"` pairs giving the target unit for each
#'   column, e.g. `o3 = "ppb"`, `co = "ppm"`, `air_temp = "degf"`. A single named
#'   character vector may be passed instead, e.g. `c(o3 = "ppb", co = "ppm")`.
#'   For a long tibble the name may be either the raw `parameter_code`
#'   (`OZONE`, `PM2.5`) or its openair name (`o3`, `pm25`).
#' @param molar_mass Optional named numeric vector of molar masses in g/mol,
#'   keyed by column name, used for mass <-> mixing-ratio conversions. Values
#'   here override or extend the built-in gas table.
#' @param ref_temp,ref_pressure Reference temperature (deg C) and pressure (kPa)
#'   defining the molar volume used for mass <-> mixing-ratio conversions.
#'   Defaults are 25 deg C and 101.325 kPa (molar volume 24.465 L/mol).
#'
#' @return `x` with the requested columns rescaled and its `"units"` attribute
#'   updated; a list in, a list out.
#'
#' @seealso [import_dpe()] and [as_openair()], which produce the frames this
#'   converts.
#'
#' @examples
#' \dontrun{
#' aq <- import_dpe("Rozelle", start = "2018-12-05", end = "2018-12-06",
#'                  pollutant = c("o3", "co", "pm25"))
#' # Ozone pphm -> ppb, CO ppm -> mg/m3, PM2.5 ug/m3 -> mg/m3.
#' aq <- convert_units(aq, o3 = "ppb", co = "mg/m3", pm25 = "mg/m3")
#' attr(aq, "units")
#'
#' # Errors: PM2.5 has no molar mass, so mass -> mixing ratio is impossible.
#' try(convert_units(aq, pm25 = "ppb"))
#' }
#' @export
convert_units <- function(x, ...,
                          molar_mass = NULL,
                          ref_temp = 25,
                          ref_pressure = 101.325) {
  spec <- .unit_spec(...)
  if (length(spec) == 0L) {
    rlang::abort("Supply at least one `column = \"unit\"` pair to convert.")
  }
  if (!is.null(molar_mass) &&
      (!is.numeric(molar_mass) || is.null(names(molar_mass)))) {
    rlang::abort("`molar_mass` must be a named numeric vector keyed by column name.")
  }
  mm <- c(molar_mass, .molar_mass)      # user-supplied values win on duplicates
  mm <- mm[!duplicated(names(mm))]

  # A list of frames (mixed time bases from `as_openair()`): convert every frame
  # that has the column, and error only if a requested column is in none of them.
  if (is.list(x) && !is.data.frame(x)) {
    seen <- character(0)
    out <- lapply(x, function(frame) {
      present <- intersect(names(spec), names(frame))
      seen <<- union(seen, present)
      if (length(present) == 0L) return(frame)
      .convert_frame(frame, spec[present], mm, ref_temp, ref_pressure)
    })
    missing_all <- setdiff(names(spec), seen)
    if (length(missing_all) > 0L) {
      rlang::abort(sprintf(
        "Column(s) not found in any frame: %s.",
        paste(missing_all, collapse = ", ")
      ))
    }
    return(out)
  }

  if (!is.data.frame(x)) {
    rlang::abort("`x` must be an openair data frame (or a list of them) from `as_openair()`.")
  }

  # Long observations tibble from `get_observations()`: values in a `value`
  # column tagged by `parameter_code`, units in a `units` column.
  if (.is_long_obs(x)) {
    return(.convert_long(x, spec, mm, ref_temp, ref_pressure))
  }

  missing_cols <- setdiff(names(spec), names(x))
  if (length(missing_cols) > 0L) {
    rlang::abort(sprintf(
      "Column(s) not found: %s. Available columns: %s.",
      paste(missing_cols, collapse = ", "), paste(names(x), collapse = ", ")
    ))
  }
  .convert_frame(x, spec, mm, ref_temp, ref_pressure)
}

# Gather the `column = "unit"` request into a validated named character vector,
# accepting either `...` pairs or a single named character vector.
.unit_spec <- function(...) {
  dots <- list(...)
  if (length(dots) == 1L && is.null(names(dots)) &&
      is.character(dots[[1]]) && !is.null(names(dots[[1]]))) {
    spec <- as.list(dots[[1]])
  } else {
    spec <- dots
  }
  nms <- names(spec)
  if (length(spec) > 0L && (is.null(nms) || any(nms == "" | is.na(nms)))) {
    rlang::abort("Every conversion must be named, e.g. `convert_units(x, o3 = \"ppb\")`.")
  }
  bad <- vapply(spec, function(u) {
    !is.character(u) || length(u) != 1L || is.na(u)
  }, logical(1))
  if (any(bad)) {
    rlang::abort(sprintf(
      "Target unit(s) for %s must each be a single unit string.",
      paste(nms[bad], collapse = ", ")
    ))
  }
  vapply(spec, as.character, character(1))
}

# Convert the columns named in `spec` within a single frame, updating its
# `"units"` attribute. `spec` columns are assumed to exist in `frame`.
.convert_frame <- function(frame, spec, mm, ref_temp, ref_pressure) {
  units <- attr(frame, "units")
  if (is.null(units)) units <- character(0)

  for (col in names(spec)) {
    target <- spec[[col]]
    from   <- if (col %in% names(units)) units[[col]] else NA_character_
    if (is.na(from)) {
      rlang::abort(sprintf(
        paste0("The current units of column '%s' are unknown, so it cannot be ",
               "converted. This frame must carry a `\"units\"` attribute (as ",
               "produced by `as_openair()`)."),
        col
      ))
    }
    frame[[col]] <- .convert_measure(frame[[col]], from, target, col,
                                     mm, ref_temp, ref_pressure)
    units[[col]] <- .normalise_unit(target)
  }

  attr(frame, "units") <- units
  frame
}

# A long observations frame carries the value and its parameter tag as columns
# (the shape of `get_observations()`), rather than one column per parameter.
.is_long_obs <- function(x) {
  is.data.frame(x) && all(c("parameter_code", "value") %in% names(x))
}

# Resolve a spec key to a single parameter_code, accepting either the raw code
# ("OZONE") or its openair name ("o3"). `ucodes` are the unique codes present,
# `onames` their openair names (same order).
.resolve_code <- function(key, ucodes, onames) {
  exact <- ucodes[ucodes == key]
  if (length(exact) == 1L) return(exact)
  by_oa <- ucodes[onames == key]
  if (length(by_oa) == 1L) return(by_oa)
  if (length(by_oa) > 1L) {
    rlang::abort(sprintf(
      "'%s' is ambiguous; it matches parameter codes %s. Use the exact code.",
      key, paste(by_oa, collapse = ", ")
    ))
  }
  rlang::abort(sprintf(
    "Parameter '%s' not found. Available: %s.",
    key, paste(sprintf("%s (%s)", ucodes, onames), collapse = ", ")
  ))
}

# Convert the requested parameters in a long observations tibble, rescaling the
# matching rows of `value` and updating their `units` column.
.convert_long <- function(x, spec, mm, ref_temp, ref_pressure) {
  codes  <- as.character(x$parameter_code)
  ucodes <- unique(codes)
  onames <- .openair_colname(ucodes)   # openair name per unique code
  has_units <- "units" %in% names(x)

  for (key in names(spec)) {
    target <- spec[[key]]
    code   <- .resolve_code(key, ucodes, onames)
    oaname <- .openair_colname(code)     # key into the molar-mass table
    sel    <- codes == code

    from <- NA_character_
    if (has_units) {
      uu <- unique(x$units[sel])
      uu <- uu[!is.na(uu)]
      if (length(uu) > 1L) {
        rlang::abort(sprintf(
          "Parameter '%s' has more than one source unit (%s); cannot convert.",
          key, paste(uu, collapse = ", ")
        ))
      }
      if (length(uu) == 1L) from <- uu
    }
    if (is.na(from)) {
      rlang::abort(sprintf(
        paste0("The current units of parameter '%s' are unknown, so it cannot ",
               "be converted. The tibble must carry a `units` column (as ",
               "produced by `get_observations()`)."),
        key
      ))
    }

    x$value[sel] <- .convert_measure(x$value[sel], from, target, oaname,
                                     mm, ref_temp, ref_pressure)
    if (has_units) x$units[sel] <- .normalise_unit(target)
  }

  x
}
