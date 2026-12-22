block_address_url <- "https://www2.census.gov/geo/pvs/addcountlisting/"
block_directories <- new.env(parent = emptyenv())

#' Read Census directory links once per session and cache location
#' @noRd
block_directory <- function(year = NULL, refresh = FALSE) {
  url <- block_address_url
  pattern <- "([0-9]{4})/"
  if (!is.null(year)) {
    url <- paste0(url, year, "/")
    pattern <- paste0(
      "([0-9]{2}_[A-Za-z.]+_AddressBlockCountList_",
      "(?:0[1-9]|1[0-2])",
      year,
      "[.]txt)"
    )
  }
  scope <- cache_scope()
  key <- file.path(cache_path(scope, create = FALSE), url)
  if (scope != "none" && !refresh && !is.null(block_directories[[key]])) {
    return(block_directories[[key]])
  }
  response <- tigris_perform(tigris_request(url))
  if (!is_success(response)) {
    cli_abort("Could not read the Census address file listing at {.url {url}}.")
  }
  links <- stringr::str_match_all(
    httr2::resp_body_string(response),
    paste0('href=["\x27]', pattern, '["\x27]')
  )[[1]][, 2]
  # Census can create a year directory before posting its first files.
  if (is.null(year) && !length(links)) {
    cli_abort("No Census block address files were found at {.url {url}}.")
  }
  if (scope != "none") {
    block_directories[[key]] <- links
  }
  links
}

#' Find a state's published filename, including irregular release months
#' @noRd
find_block_file <- function(state, release, refresh) {
  years <- block_directory(refresh = refresh)
  # The decennial file in the 2020 directory has a different layout.
  years <- sort(unique(years[years >= "2023"]), decreasing = TRUE)
  if (!is.null(release)) {
    # Check the requested year first. If empty, use the most recent listing
    # to suggest available dates, without substituting a different release.
    year <- substr(release, 3, 6)
    years <- c(intersect(year, years), setdiff(years, year))
  }
  for (year in years) {
    files <- block_directory(year, refresh)
    files <- files[startsWith(files, paste0(state, "_"))]
    if (!length(files)) {
      next
    }
    dates <- sub(".*_([0-9]{6})[.]txt$", "\\1", files)
    if (is.null(release)) {
      release <- latest_release(dates)
    } else if (!release %in% dates) {
      cli_abort(c(
        "Release {.val {release}} is unavailable for state {.val {state}}.",
        "i" = "Available releases in {year} include {.val {dates}}."
      ))
    }
    name <- files[match(release, dates)]
    url <- paste0(block_address_url, year, "/", name)
    return(list(release = release, url = url))
  }
  cli_abort("No block address files are listed for state {.val {state}}.")
}

#' Reuse pinned downloads offline and warn before falling back to older data
#' @noRd
block_file <- function(state, release, refresh) {
  prefix <- paste0("block_", state, "_AddressBlockCountList_")
  if (refresh || cache_scope() == "none") {
    return(find_block_file(state, release, refresh))
  }
  if (!is.null(release)) {
    if (release %in% cached_address_releases(prefix)) {
      return(list(release = release, url = NULL))
    }
    return(find_block_file(state, release, refresh))
  }
  tryCatch(
    find_block_file(state, NULL, refresh),
    error = function(e) {
      releases <- cached_address_releases(prefix)
      if (!length(releases)) {
        stop(e)
      }
      latest <- latest_release(releases)
      cli_warn(c(
        "The latest block address release could not be verified.",
        "i" = "Using cached release {.val {latest}} for state {.val {state}}."
      ))
      list(release = latest, url = NULL)
    }
  )
}

# Preserve the leading zeros, tract decimals and split-block suffixes.
block_columns <- list(
  STATE = character(),
  COUNTY = character(),
  TRACT = character(),
  BLOCK = character(),
  BLOCK_GEOID = character(),
  TOTAL_HOUSING_UNITS = integer(),
  TOTAL_GROUP_QUARTERS = integer()
)

#' Verify the statewide file and its totals before selecting any counties
#' @noRd
read_block_counts <- function(path, state) {
  con <- file(path, open = "rb")
  on.exit(close(con))
  header <- chartr(" ", "_", readLines(con, n = 1L))
  if (!identical(header, paste(names(block_columns), collapse = "|"))) {
    cli_abort("The column names in the block address file have changed.")
  }
  x <- scan(
    con,
    what = block_columns,
    sep = "|",
    quote = "",
    quiet = TRUE,
    multi.line = FALSE,
    na.strings = ""
  )
  n <- length(x$BLOCK_GEOID)
  if (n < 2L || !identical(x$BLOCK_GEOID[n], "TOTAL")) {
    cli_abort("The block address file is incomplete or missing its TOTAL row.")
  }
  for (field in c("TOTAL_HOUSING_UNITS", "TOTAL_GROUP_QUARTERS")) {
    values <- x[[field]][-n]
    total <- x[[field]][n]
    observed <- sum(values, na.rm = TRUE)
    if (
      is.na(total) ||
        any(values < 0L, na.rm = TRUE) ||
        observed > total ||
        (!anyNA(values) && observed != total)
    ) {
      cli_abort(
        "Invalid {.field {field}} values or TOTAL in the block address file."
      )
    }
    if (anyNA(values)) {
      cli_warn("Missing {.field {field}} values were left as NA.")
    }
  }
  x <- dplyr::as_tibble(x)[-n, ]
  if (
    anyNA(x$STATE) ||
      any(x$STATE != state) ||
      anyNA(x$BLOCK) ||
      !identical(x$BLOCK, substring(x$BLOCK_GEOID, 12)) ||
      !all(grepl("^[0-9]{15}[A-Z]?$", x$BLOCK_GEOID, perl = TRUE))
  ) {
    cli_abort(
      "Unexpected state or invalid BLOCK_GEOID in the block address file."
    )
  }
  if (anyDuplicated(x$BLOCK_GEOID)) {
    cli_abort("Duplicate BLOCK_GEOID in the block address file.")
  }
  x$GEOID20 <- substr(x$BLOCK_GEOID, 1, 15)
  x
}

#' Read a complete state table and keep all pieces of selected 2020 blocks
#' @noRd
block_counts <- function(state, county, release, download) {
  if (!is.null(release)) {
    check_address_release(release)
  }
  file <- block_file(state, release, download$refresh)
  layer <- paste0("block_", state, "_AddressBlockCountList_", file$release)
  source <- table_source(file$url, layer, download)
  on.exit(unlink(source$stage, recursive = TRUE))
  if (endsWith(source$path, ".parquet")) {
    x <- dplyr::as_tibble(arrow::read_parquet(source$path, mmap = FALSE))
  } else {
    x <- read_block_counts(source$path, state)
    publish_table(source, x)
  }
  if (!is.null(county)) {
    x <- x[substr(x$GEOID20, 1, 5) %in% paste0(state, county), ]
  }
  attr(x, "release") <- file$release
  x
}

#' Validate counties against the geography of Census 2020 blocks
#' @noRd
block_counties <- function(state, county, year = 2020, strict = TRUE) {
  if (is.null(county)) {
    return(NULL)
  }
  codes <- validate_county(
    state,
    county,
    multiple = TRUE,
    require_county = strict
  )
  if (strict && (!length(codes) || length(codes) != length(county))) {
    cli_abort("Please supply valid county names or FIPS codes.")
  }
  if (
    year >= 2020 &&
      state == "09" &&
      any(codes %in% as.character(seq(110, 190, 10)))
  ) {
    cli_abort(c(
      "Connecticut blocks use the former counties from the 2020 Census.",
      "i" = 'Use a former county such as "Hartford" or "003".'
    ))
  }
  codes
}

#' Download Census address counts by block
#'
#' Read a state's Address Count Listing File without downloading polygons.
#' Each row represents a current Census block.
#' The statewide TOTAL row is excluded.
#'
#' @inheritParams blocks state
#' @param county One or more 2020 county names or FIPS codes. In Connecticut,
#'   use former counties. Omit this argument to get the whole state.
#' @param release A published address count release in `"MMYYYY"` format,
#'   e.g. `"122025"`. See **Address count releases** below.
#'   The default selects the latest release for the state,
#'   independently of `tigris_year`. Releases from 2023 onward are supported.
#'   Pin a release to reproduce results or use a cached file offline.
#'   Set `refresh = TRUE` to check Census for updates and download again.
#' @section Address count releases:
#'   Census publishes block address counts twice a year. To request an
#'   earlier release, open the year in the
#'   [Census block archive](https://www2.census.gov/geo/pvs/addcountlisting/)
#'   and use the six digits before `.txt` in your state's filename.
#'   Keep the leading zero for July. Through November 2026, the codes are
#'
#'   * 2023: `"072023"` and `"122023"`
#'   * 2024: `"072024"` and `"122024"`
#'   * 2025: `"072025"` and `"122025"`
#'   * 2026: `"072026"` and `"112026"`
#'
#'   The second file uses December in 2023–2025 and November in 2026.
#' @inheritDotParams load_tiger refresh progress_bar
#' @details A split block has a letter suffix in `BLOCK_GEOID`. Its pieces
#'   share a 15-digit `GEOID20`. County selection uses the first five digits
#'   of that ID so all pieces stay together, even across a boundary change.
#'   For current counties or Connecticut planning regions, request a state
#'   and filter the returned `COUNTY` column.
#'
#'   For one polygon per 2020 block and the sums of all its pieces,
#'   use [blocks()] with `address_counts = TRUE`. Joining the unaggregated
#'   table on `GEOID20` can duplicate polygons.
#'
#'   The 2023 and 2024 files exclude transitory units from housing counts.
#'   Later releases include them. A change across that break can reflect
#'   the revised definition as well as a change in housing.
#' @return A tibble with character `STATE`, `COUNTY`, `TRACT`, `BLOCK`,
#'   `BLOCK_GEOID` and `GEOID20`, and integer `TOTAL_HOUSING_UNITS` and
#'   `TOTAL_GROUP_QUARTERS`. The `release` attribute records the address file.
#' @seealso [blocks()], [grid_address_counts()]
#' @examples
#' \dontrun{
#' block_address_counts("TX", "Tarrant", release = "122025")
#' block_address_counts("TX", "Tarrant", release = "112026")
#' }
#' @export
block_address_counts <- function(
  state,
  county = NULL,
  release = NULL,
  ...
) {
  state <- validate_state(state, require_state = TRUE)
  county <- block_counties(state, county)
  block_counts(state, county, release, address_download_options(...))
}

#' Sum split records without multiplying geometries or changing their order
#' @noRd
join_block_counts <- function(blocks, addresses, filtered = FALSE) {
  ids <- blocks$GEOID20
  if (is.null(ids) || anyNA(ids) || anyDuplicated(ids)) {
    cli_abort("The block layer must have one observation per {.field GEOID20}.")
  }

  if (!filtered) {
    lost <- which(!addresses$GEOID20 %in% ids)
    units <- sum(addresses$TOTAL_HOUSING_UNITS[lost])
    quarters <- sum(addresses$TOTAL_GROUP_QUARTERS[lost])
    if (is.na(units) || is.na(quarters) || units > 0 || quarters > 0) {
      cli_warn(
        c(
          "Some address records have no matching 2020 block.",
          "i" = "Omitted {units} housing units and {quarters} group quarters."
        ),
        class = "tigris_unmatched_block_counts"
      )
    }
  }

  fields <- c("TOTAL_HOUSING_UNITS", "TOTAL_GROUP_QUARTERS")
  totals <- rowsum(
    as.data.frame(addresses[fields]),
    addresses$GEOID20,
    reorder = FALSE,
    na.rm = FALSE
  )
  index <- match(ids, rownames(totals))
  for (field in fields) {
    blocks[[field]] <- totals[[field]][index]
  }
  attr(blocks, "release") <- attr(addresses, "release")
  blocks
}
