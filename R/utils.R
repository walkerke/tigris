#' Check input argument
#' @noRd
check_tigris_arg <- function(
  arg,
  require_arg = FALSE,
  allow_null = TRUE,
  multiple = FALSE,
  error_arg = caller_arg(arg),
  error_call = caller_env()
) {
  if (is.null(arg)) {
    if (allow_null && !require_arg) {
      return(invisible(NULL))
    }

    cli_abort("{.arg {error_arg}} can't be `NULL`", call = error_call)
  }

  # Error if length is greater than 1
  if (!multiple && length(arg) > 1) {
    cli_abort(
      "{.arg {error_arg}} must be length 1, not length {length(arg)}",
      call = error_call
    )
  }
}

#' Is x only digits?
#' @noRd
is_digits <- function(x) {
  grepl("^[[:digit:]]+$", x)
}

#' Is x only alpha characters?
#' @noRd
is_alpha <- function(x) {
  grepl("^[[:alpha:]]+", x)
}

#' Pad a short FIPS code
#' @noRd
pad_fips <- function(string, width = 2) {
  pad_str(string, width = width, pad = "0")
}

#' Is x a state FIPS?
#' @noRd
is_stfips <- function(x) {
  is_digits(x) & (nchar(x) == 2) & (x %in% fips_state_table[["fips"]])
}

#' Is x a state name?
#' @noRd
is_stname <- function(x) {
  (nchar(x) > 2) & (tolower(x) %in% fips_state_table[["name"]])
}

#' Is x a state USPS abbreviation?
#' @noRd
is_stusps <- function(x) {
  is_alpha(x) & (nchar(x) == 2) & (tolower(x) %in% fips_state_table[["abb"]])
}

#' Match state name values
#' @noRd
match_state_name <- function(
  state,
  require_state = FALSE,
  error_arg = caller_arg(state),
  error_call = caller_env()
) {
  input <- state
  state <- tolower(state)
  state_fips <- rep_along(state, NA_character_)

  is_state_abb <- is_stusps(state)

  if (any(is_state_abb)) {
    state_abb <- match(state, fips_state_table[["abb"]])
    state_abb <- state_abb[!is.na(state_abb)]
    state_fips[is_state_abb] <- fips_state_table[state_abb, "fips"]
  }

  is_state_name <- is_stname(state)

  if (any(is_state_name)) {
    state_names <- match(state, fips_state_table[["name"]])
    state_names <- state_names[!is.na(state_names)]
    state_fips[is_state_name] <- fips_state_table[state_names, "fips"]
  }

  if (!require_state || !anyNA(state_fips)) {
    return(state_fips)
  }

  cli_abort(
    "{.arg {error_arg}} must be a valid state name or abbreviation, not {.val {input[is.na(state_fips)]}}.",
    call = error_call
  )
}

#' Match state FIPS to valid values
#' @noRd
match_state_fips <- function(
  state,
  values = NULL,
  require_state = FALSE,
  error_arg = "state",
  error_call = caller_env()
) {
  # forgive 1-digit FIPS codes or county FIPS codes
  short_state <- nchar(state) < 2
  long_state <- nchar(state) > 2

  if (any(short_state)) {
    state[short_state] <- pad_fips(state[short_state], 2)
  }

  if (any(long_state)) {
    cli_bullets(
      "Subsetting first two digits from supplied {.arg {error_arg}} to make valid FIPS codes: {state[long_state]}"
    )

    state[long_state] <- substr(state[long_state], 1, 2)
  }

  values <- values %||% fips_state_table[["fips"]]
  valid_state <- state %in% values

  if (all(valid_state)) {
    return(state)
  }

  if (!require_state) {
    state[!valid_state] <- NA_character_
    return(state)
  }

  cli_abort(
    "{.arg {error_arg}} must be a valid state FIPS code, not {.val {state[!valid_state]}}.",
    call = error_call
  )
}

#' Check if state is a FIPS code, full name or abbreviation
#'
#' `validate_state()` checks if input state values are FIPS codes, full names
#' or abbreviations. If some or all input values are invalid, error if
#' `require_state = TRUE`, return `NULL` if all inputs are invalid, or warn and
#' return valid input values.
#'
#' @param state State name, abbreviation, or FIPS code. Not case sensitive.
#'   Single-digit FIPS codes are padded with "0" and longer FIPS codes (e.g.
#'   county FIPS codes) are subset to their first two digits.
#' @param allow_null If `TRUE` (default), allow `NULL` input values by invisibly
#' returning `NULL`.
#' @param require_state If `FALSE` (default), warn instead of error on invalid
#' input values.
#' @param multiple If `FALSE` (default), require input to match a single state
#' or county. If `TRUE`, allow multiple values.
#' @param .msg If `TRUE` (default), show informative messages about FIPS code
#' usage. Uses `is_interactive()` by default.
#' @param error_call The execution environment of a currently running function.
#' @returns
#' - `NULL` if input is `NULL` and `allow_null = TRUE` and `require_state = FALSE`
#' - valid state FIPS code if input is even pseudo-valid (i.e. single digit but w/in range)
#' - `NULL` if input is not a valid FIPS code and `require_state = FALSE`
#' - errors if input is not a valid FIPS code and `require_state = TRUE` or if `state` matched multiple values
#' @export
validate_state <- function(
  state,
  allow_null = TRUE,
  require_state = FALSE,
  multiple = FALSE,
  .msg = is_interactive(),
  error_call = caller_env()
) {
  check_tigris_arg(
    state,
    allow_null = allow_null,
    require_arg = require_state,
    multiple = multiple,
    error_call = error_call
  )

  if (allow_null && is.null(state)) {
    return(invisible(NULL))
  }

  # forgive white space
  state <- trimws(state)
  state_fips <- rep_along(state, NA_character_)
  state_likely_fips <- is_digits(state)
  state_likely_name <- is_alpha(state)

  # Match state FIPS codes
  if (any(state_likely_fips)) {
    state_fips[state_likely_fips] <- match_state_fips(
      state[state_likely_fips],
      require_state = require_state,
      error_call = error_call
    )
  }

  # Match state names and abbreviations
  if (any(state_likely_name)) {
    state_fips[state_likely_name] <- match_state_name(
      state[state_likely_name],
      require_state = require_state,
      error_arg = "state",
      error_call = error_call
    )
  }

  state_is_fips <- is_stfips(state_fips)

  if (.msg && any(state_is_fips)) {
    # Show informative messages about successful state matches
    valid_state_fips <- state_fips[state_is_fips]
    valid_state_names <- state[state_is_fips]

    message_parts <- paste0(valid_state_fips, " for ", valid_state_names)

    cli_bullets(c(
      "*" = "Using FIPS code{?s} {message_parts}"
    ))
  }

  if (all(state_is_fips)) {
    return(state_fips)
  }

  if (!any(state_is_fips) && require_state) {
    cli_abort(
      "{.arg state} must contain a valid FIPS codes or state name/abbreviations.",
      call = error_call
    )
  }

  message <- "{.arg state} contains {cli::no(length(state[!state_is_fips]))} invalid FIPS code{?s} or state name/abbreviations: {.val {state[!state_is_fips]}}"

  cli_warn(message, call = error_call)

  if (!any(state_is_fips)) {
    return(NULL)
  }

  state_fips[state_is_fips]
}

#' Get a vector of county FIPS codes named with county names
#' @noRd
county_values <- function(
  state,
  allow_null = TRUE,
  require_state = TRUE,
  error_call = caller_env()
) {
  state <- validate_state(
    state,
    allow_null = allow_null,
    require_state = require_state,
    .msg = FALSE,
    error_call = error_call
  )

  if (!require_state && is.null(state)) {
    return(NULL)
  }

  state_counties <- tigris::fips_codes[
    tigris::fips_codes[["state_code"]] == state,
  ]
  values <- set_names(state_counties[["county_code"]], state_counties[["county"]])
  attr(values, "state_name") <- state_counties[["state_name"]][1]
  values
}

#' Match county FIPS values
#' @noRd
match_county_fips <- function(
  county,
  values,
  multiple = FALSE,
  require_county = FALSE,
  error_call = caller_env()
) {
  # forgive 1- and 2-digit FIPS codes
  short_county <- nchar(county) < 3

  if (any(short_county)) {
    county[short_county] <- pad_fips(county[short_county], 3)
  }

  valid_county <- county %in% values

  if (all(valid_county)) {
    return(county)
  }

  if (!require_county) {
    county[!valid_county] <- NA_character_
    return(county)
  }

  arg_match(
    county,
    values = values,
    multiple = multiple,
    error_call = error_call
  )
}

#' Match county name values
#' @noRd
match_county_name <- function(
  county,
  values,
  require_county = FALSE,
  error_call = caller_env()
) {

  county_matches <- lapply(
    tolower(county),
    function(prefix) {
      matches <- values[startsWith(tolower(names(values)), prefix)]

      # A complete county name wins over longer names it prefixes, e.g.
      # "Collin" is Collin County, not Collingsworth County
      if (length(matches) > 1) {
        exact <- tolower(county_stem(names(matches))) == prefix |
          tolower(names(matches)) == prefix

        if (sum(exact) == 1) {
          matches <- matches[exact]
        }
      }

      matches
    }
  )

  # Ask which county was meant, or error outside interactive sessions
  for (i in which(lengths(county_matches) > 1)) {
    county_matches[[i]] <- choose_county(
      county[i],
      county_matches[[i]],
      state_name = attr(values, "state_name"),
      error_call = error_call
    )
  }

  missing_matches <- vapply(county_matches, is_empty, logical(1))

  if (!any(missing_matches)) {
    return(as.character(county_matches))
  }

  missing_county <- county[missing_matches]
  county_matches[missing_matches] <- NA_character_

  message <- "{.arg county} input can't be matched to any valid value: {.val {missing_county}}"

  if (require_county) {
    cli_abort(message, call = error_call)
  }

  cli_warn(message, call = error_call)

  as.character(county_matches)
}

#' County name without its type, e.g. "Collin" for "Collin County"
#' @noRd
county_stem <- function(x) {
  sub(
    " (County|Parish|City and Borough|Borough|Census Area|Municipality|Municipio|city|City|Islands|Island|District)$",
    "",
    x
  )
}

#' Resolve a county name that matches more than one county
#'
#' Interactive sessions get a menu; elsewhere (scripts, R Markdown / Quarto,
#' tests) this errors with the choices, as there is no one to ask.
#' @noRd
choose_county <- function(county, matches, state_name, error_call = caller_env()) {
  choices <- sprintf("%s (%s)", names(matches), matches)

  if (!is_interactive()) {
    cli_abort(
      c(
        "{.arg county} input {.val {county}} matches more than one county in {state_name}: {choices}.",
        "i" = "Use the full county name or its FIPS code."
      ),
      call = error_call
    )
  }

  selection <- county_menu(
    choices,
    title = sprintf(
      "\"%s\" matches more than one county in %s. Which county are you requesting?",
      county,
      state_name
    )
  )

  if (selection == 0) {
    cli_abort("No county selected.", call = error_call)
  }

  matches[selection]
}

# Wrapper so tests can mock the menu
county_menu <- function(choices, title) {
  utils::menu(choices, title = title)
}

#' Check if county is a FIPS code or name
#'
#' `validate_county()` checks if an input `county` is a FIPS code or name. If some or all input values are invalid, error if
#' `require_county = TRUE`, return `NULL` if all inputs are invalid, or warn and
#' return valid input values.
#'
#' @inheritParams validate_state
#' @param county County name or FIPS code. Not case sensitive.
#' @param require_county If `FALSE` (default), warn instead of error on invalid
#' input values.
#' @returns
#' - `NULL` if input is `NULL` and `allow_null = TRUE` and `require_county = FALSE`
#' - valid county FIPS code if input is even pseudo-valid (i.e. single digit but w/in range)
#' - `NULL` if input is not a valid FIPS code and `require_county = FALSE`
#' - errors if input is not a valid FIPS code and `require_county = TRUE`
#'
#' County names match from the start, so "Anne" matches "Anne Arundel County".
#' A complete name wins over longer names it starts, so "Collin" is Collin
#' County, not Collingsworth County. If a name still matches more than one
#' county (e.g. "Baltimore" matches "Baltimore County" and "Baltimore city"),
#' interactive sessions ask which county you mean; elsewhere it's an error.
#' @export
validate_county <- function(
  state,
  county,
  allow_null = TRUE,
  require_county = FALSE,
  multiple = FALSE,
  .msg = is_interactive(),
  error_call = caller_env()
) {
  check_tigris_arg(
    county,
    allow_null = allow_null,
    require_arg = require_county,
    multiple = multiple,
    error_call = error_call
  )

  if (allow_null && is.null(county)) {
    return(invisible(NULL))
  }

  # Get the state of the county
  county_values <- county_values(
    state,
    allow_null = allow_null,
    require_state = require_county,
    error_call = error_call
  )

  # validate_state() returns NULL for a missing or invalid state
  if (is.null(county_values)) {
    cli_warn(
      c(
        "{.arg county} can't be checked without a valid {.arg state}.",
        "!" = "Dropping {.arg county} value{?s}: {.val {county}}"
      ),
      call = error_call
    )
    return(NULL)
  }

  county <- trimws(county)
  county_fips <- rep_along(county, NA_character_)
  county_likely_fips <- is_digits(county)
  county_likely_name <- is_alpha(county)

  # Match county FIPS codes
  if (any(county_likely_fips)) {
    county_fips[county_likely_fips] <- match_county_fips(
      county = county[county_likely_fips],
      values = county_values,
      multiple = multiple,
      require_county = require_county,
      error_call = error_call
    )
  }

  # Match county names
  if (any(county_likely_name)) {
    county_fips[county_likely_name] <- match_county_name(
      county = county[county_likely_name],
      values = county_values,
      require_county = require_county,
      error_call = error_call
    )
  }

  # Flag missing county values
  na_county_fips <- is.na(county_fips)

  if (.msg && !all(na_county_fips)) {
    # Show informative messages about successful county matches
    valid_county_fips <- county_fips[!na_county_fips]
    valid_county_names <- county[!na_county_fips]

    message_parts <- paste0(valid_county_fips, " for ", valid_county_names)

    cli_bullets(c(
      "*" = "Using FIPS code{?s} {message_parts}"
    ))
  }

  # Unmatched names are already reported by match_county_name()
  unreported_county <- na_county_fips & !county_likely_name

  if (any(unreported_county)) {
    cli_warn(
      "Dropping invalid {.arg county} value{?s}: {.val {county[unreported_county]}}",
      call = error_call
    )
  }

  if (all(na_county_fips)) {
    return(NULL)
  }

  county_fips[!na_county_fips]
}

#' Static version of `stringr::str_pad` based on `stringstatic::str_pad()`
#'
#' @noRd
pad_str <- function(
  string,
  width,
  side = c("left", "right", "both"),
  pad = " "
) {
  pad_width <- width - nchar(string, type = "width")
  pad_width[pad_width < 0] <- 0

  side <- match.arg(side)

  switch(
    side,
    "left" = paste0(strrep(pad, pad_width), string),
    "right" = paste0(string, strrep(pad, pad_width)),
    "both" = paste0(
      strrep(pad, floor(pad_width / 2)),
      string,
      strrep(pad, ceiling(pad_width / 2))
    )
  )
}


# Function to convert input shape to WKT for filter_by param
#' @noRd
input_to_wkt <- function(
  input,
  crs = 4269,
  geos_method = "valid_structure",
  arg = caller_arg(input),
  call = caller_env()
) {
  if (is.null(input)) {
    return(character(0))
  }

  input_sfc <- prep_input_sfc(
    input = input,
    crs = crs,
    geos_method = geos_method,
    arg = arg,
    call = call
  )

  # Convert to WKT
  sf::st_as_text(input_sfc)
}

#' Prep sfc from sf, sfc, or bbox input
#' @noRd
prep_input_sfc <- function(
  input,
  crs = 4269,
  geos_method = "valid_structure",
  arg = caller_arg(input),
  call = caller_env()
) {
  if (!inherits(input, "bbox") && is.numeric(input) && (length(input) == 4)) {
    # TODO: Check if input is already named
    names(input) <- c("xmin", "ymin", "xmax", "ymax")
    input <- sf::st_bbox(input, crs = crs)
  }

  if (!inherits(input, c("sf", "sfc", "bbox"))) {
    cli_abort(
      c(
        "Invalid input {.arg {arg}}",
        "i" = "Supply an sf, sfc, bbox, or a length-4 vector
          that can be converted to a bbox."
      ),
      call = call
    )
  }

  if (!inherits(input, "sfc")) {
    input <- sf::st_as_sfc(input)
  }

  if (!all(sf::st_is_valid(input))) {
    input <- sf::st_make_valid(input, geos_method = geos_method)
  }

  if (length(input) > 1) {
    cli_bullets(
      c(
        "!" = "{.arg {arg}} contains multiple geometries and may not work as expected.",
        "i" = "Unioning .arg {arg}} geometries with {.fn sf::st_union}."
      )
    )

    input <- sf::st_union(input)
    input <- sf::st_make_valid(input, geos_method = geos_method)
  }

  # Make NAD83 for coordinate alignment
  sf::st_transform(input, crs = crs)
}


#' Get suffix of a 4 character year
#' @noRd
year_suffix <- function(year) {
  substr(year, 3, 4)
}

#' Set default year and validate year for tigris function
#'
#' `set_tigris_year()` returns year as a character string.
#'
#' @param year Year to use for download.
#' @param default Default year to use if "tigris_year" option is not set.
#' @param min_year Minimum year. Varies by geography and data source.
#' @param quiet If `TRUE`, do not display message about the year when
#'   downloading data.
#' @inheritParams source
#' @noRd
set_tigris_year <- function(
  year = NULL,
  default = 2025,
  min_year = 2011,
  max_year = Inf,
  not_year = NULL,
  quiet = FALSE,
  message = NULL,
  call = caller_env()
) {
  if (is.null(year)) {
    year <- getOption("tigris_year", default)

    if (!quiet) {
      cli_bullets("Retrieving data for the year {year}")
    }
  }

  check_tigris_year(
    year,
    min_year = min_year,
    max_year = max_year,
    not_year = not_year,
    message = message,
    call = call
  )

  as.integer(year)
}


#' Check if year is valid within range and does not match error year
#' @noRd
check_tigris_year <- function(
  year,
  min_year = 2011,
  max_year = Inf,
  not_year = NULL,
  message = NULL,
  call = caller_env()
) {
  # For products published in a single year, check the exact vintage before
  # integer coercion and avoid a "between 2026 and 2026" message.
  if (min_year == max_year && !is.null(message)) {
    if (length(year) != 1L || !year %in% min_year) {
      cli_abort(message, call = call)
    }
    return(invisible(NULL))
  }

  year <- as.integer(year)

  # Check that year is a valid integer or integer-like string
  if (length(year) != 1 || nchar(year) != 4) {
    cli_abort(
      "{.arg year} must be an integer or string with a single year.",
      call = call
    )
  }

  outside_range <- !dplyr::between(year, min_year, max_year)
  # TODO: Validate not_year
  not_allowed <- is.numeric(not_year) && (year %in% not_year)

  if (!outside_range && !not_allowed) {
    return(invisible(NULL))
  }

  if (outside_range) {
    message <- c(
      message,
      "i" = if (is.finite(max_year)) {
        "{.arg year} must be between {min_year} and {max_year}."
      } else {
        "{.arg year} must be {min_year} or later."
      }
    )
  }

  if (not_allowed) {
    message <- c(
      message,
      "i" = "{.arg year} can't be {.or {not_year}}."
    )
  }

  cli_abort(
    message,
    call = call
  )
}


#' Check if resolution is valid
#' @noRd
match_resolution <- function(
  resolution,
  values = c("500k", "5m", "20m"),
  error_call = caller_env()
) {
  resolution <- tolower(resolution)
  arg_match(resolution, values = values, error_call = error_call)
}

#' Check if cb argument is valid
#' @noRd
check_cb <- function(
  cb,
  call = caller_env()
) {
  if (is.logical(cb) && has_length(cb, 1)) {
    return(invisible(NULL))
  }

  cli_abort(
    "{.arg cb} must be TRUE or FALSE, not {.obj_type_friendly {cb}}.",
    call = call
  )
}
