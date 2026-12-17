grid_prefix <- c(
  AK = "AK",
  AS = "AS",
  CONUS = "CN",
  GUCNMI = "GC",
  HIMOI = "HM",
  PRUSVI = "PV"
)

#' Resolve state and region arguments to one Census grid product
#' @noRd
grid_location <- function(region, state, year) {
  year <- set_tigris_year(
    year,
    default = 2026,
    min_year = 2026,
    max_year = 2026,
    message = "The Census Statistical Grid is available only for 2026."
  )
  if (is.null(region) && is.null(state)) {
    cli_abort("Please specify a {.arg state} or a grid {.arg region}.")
  }
  if (!is.null(region)) {
    aliases <- c(names(grid_prefix), unname(grid_prefix), "HI", "GU", "PR")
    regions <- c(rep(names(grid_prefix), 2), "HIMOI", "GUCNMI", "PRUSVI")
    region <- regions[match(toupper(trimws(region)), aliases)]
    if (length(region) != 1L || is.na(region)) {
      cli_abort("Choose one grid region from {.val {names(grid_prefix)}}.")
    }
  }
  if (!is.null(state)) {
    if (length(state) != 1L || is.na(state)) {
      cli_abort("Please request one state or territory at a time.")
    }
    state <- validate_state(state, require_state = TRUE)
    inferred <- switch(
      state,
      "02" = "AK",
      "60" = "AS",
      "15" = "HIMOI",
      "66" = ,
      "69" = "GUCNMI",
      "72" = ,
      "78" = "PRUSVI",
      "CONUS"
    )
    if (!is.null(region) && region != inferred) {
      cli_abort(
        "State {.val {state}} belongs to the {.val {inferred}} grid region."
      )
    }
    region <- inferred
  }
  list(
    region = region,
    state = state,
    prefix = grid_prefix[[region]],
    year = year,
    base = sprintf("https://www2.census.gov/geo/grids/%s/", year)
  )
}

#' Check the regional prefix and row and column format
#' @noRd
check_grid_id_format <- function(x, prefix) {
  pattern <- paste0("^", prefix, "_[0-9]{4}_[0-9]{4}$")
  if (!all(grepl(pattern, x, perl = TRUE))) {
    cli_abort("Invalid {.field GRID_ID} for the {.val {prefix}} grid.")
  }
}

#' Extract row and column numbers from published grid identifiers
#' @noRd
grid_id_parse <- function(x, prefix) {
  check_grid_id_format(x, prefix)
  list(row = as.integer(substr(x, 4, 7)), col = as.integer(substr(x, 9, 12)))
}

# Store only successfully discovered releases and text file offsets in R.
grid_session <- new.env(parent = emptyenv())

#' Find available address files for a region in the Census directory
#' @noRd
grid_releases <- function(location) {
  url <- paste0(location$base, "data/")
  response <- tigris_perform(tigris_request(url))
  if (is_success(response)) {
    pattern <- paste0(
      'href=["\x27]([^"\x27]*/)?',
      location$region,
      '_Grid_ACLF_((?:0[1-9]|1[0-2])[0-9]{4})[.]txt["\x27]'
    )
    html <- httr2::resp_body_string(response)
    releases <- stringr::str_match_all(html, pattern)[[1]][, 3]
    if (length(releases)) {
      return(releases)
    }
  }
  cli_abort(c(
    "No matching grid files found at {.url {url}}.",
    "i" = "Specify {.arg release} explicitly to use a known address file."
  ))
}

#' Compare MMYYYY releases by year first
#' @noRd
latest_release <- function(releases) {
  dates <- paste0(substr(releases, 3, 6), substr(releases, 1, 2))
  releases[which.max(as.integer(dates))]
}

#' Use the latest locally available release if discovery fails
#' @noRd
grid_cached_release <- function(location, error) {
  dir <- cache_path(cache_scope(), create = FALSE)
  prefix <- paste0("grid_", location$year, "_", location$region, "_Grid_ACLF_")
  pattern <- paste0("^", prefix, "(0[1-9]|1[0-2])[0-9]{4}[.]tigris$")
  markers <- list.files(dir, pattern = pattern)
  layers <- sub("[.]tigris$", "", markers)
  suffix <- ".txt"
  if (cache_format() == "parquet") {
    suffix <- c(suffix, ".tigris.parquet")
  }
  files <- list.files(dir)
  layers <- Filter(
    function(layer) {
      managed <- managed_files(dir, layer, files)
      any(paste0(layer, suffix) %in% managed)
    },
    layers
  )
  if (!length(layers)) {
    stop(error)
  }
  release <- latest_release(substring(layers, nchar(prefix) + 1L))
  cli_warn(c(
    "The latest Census grid release could not be verified.",
    "i" = "Using cached release {.val {release}} for {.val {location$region}}."
  ))
  release
}

#' Resolve the address release once per region and cache in this session
#' @noRd
grid_release <- function(location, release, refresh = FALSE) {
  if (!is.null(release)) {
    if (
      !is.character(release) ||
        length(release) != 1L ||
        !grepl("^(0[1-9]|1[0-2])[0-9]{4}$", release)
    ) {
      cli_abort("Supply {.arg release} as six characters in MMYYYY format.")
    }
    return(release)
  }
  scope <- cache_scope()
  if (scope == "none") {
    return(latest_release(grid_releases(location)))
  }

  dir <- cache_path(scope, create = FALSE)
  key <- file.path(dir, location$year, location$region)
  if (!refresh && !is.null(grid_session[[key]])) {
    return(grid_session[[key]])
  }
  releases <- tryCatch(grid_releases(location), error = identity)
  if (inherits(releases, "error")) {
    if (refresh) {
      stop(releases)
    }
    return(grid_cached_release(location, releases))
  }
  grid_session[[key]] <- latest_release(releases)
  grid_session[[key]]
}

#' Match a complete state FIPS code, including cells shared by states
#' @noRd
grid_in_state <- function(x, state) {
  grepl(paste0("(^|-)", state, "(-|$)"), x, perl = TRUE)
}

#' Filter an address dataset before collecting rows from Parquet
#' @noRd
read_grid_parquet <- function(path, state, ids) {
  ds <- arrow::open_dataset(path, format = "parquet", partitioning = NULL)
  if (!is.null(state)) {
    pattern <- paste0("(^|-)", state, "(-|$)")
    ds <- dplyr::filter(ds, grepl(!!pattern, .data$STATEFP_LIST))
  } else if (!is.null(ids)) {
    ds <- dplyr::filter(ds, .data$GRID_ID %in% !!ids)
  }
  dplyr::collect(ds)
}

#' Check for missing IDs before publishing a replacement address file
#' @noRd
check_grid_ids <- function(x, ids, entire_region = FALSE) {
  if (entire_region && nrow(x) != length(ids)) {
    cli_abort("The regional grid and address files have different cell counts.")
  }
  if (!is.null(ids) && !all(ids %in% x$GRID_ID)) {
    cli_abort("The address file is missing requested grid cells.")
  }
}

#' Identify unchanged local files before reusing byte offsets
#' @noRd
grid_file_info <- function(path) {
  file.info(path)[c("size", "mtime", "ctime")]
}

#' Reuse offsets for one validated address file per region in this session
#' @noRd
grid_cached_blocks <- function(source, prefix) {
  previous <- grid_session[[prefix]]
  if (
    !length(source$stage) &&
      !is.null(previous) &&
      identical(previous$file, grid_file_info(source$path))
  ) {
    return(previous$blocks)
  }
  NULL
}

#' Record offsets against the final file after successful publication
#' @noRd
grid_remember_blocks <- function(source, prefix, blocks) {
  if (!is.null(blocks) && cache_scope() != "none") {
    path <- source$path
    if (!is.null(source$dir)) {
      path <- file.path(source$dir, basename(path))
    }
    grid_session[[prefix]] <- list(file = grid_file_info(path), blocks = blocks)
  }
}

#' Locate or stage a single regional address file for this request
#' @noRd
grid_count_source <- function(location, release, download) {
  name <- paste0(location$region, "_Grid_ACLF_", release)
  url <- paste0(location$base, "data/", name, ".txt")
  layer <- paste0("grid_", location$year, "_", name)
  table_source(url, layer, download)
}

#' Open one address source, staging any requested conversion before filtering
#' @noRd
grid_address_reader <- function(source, prefix) {
  path <- source$path
  if (isTRUE(source$convert)) {
    # A filtered first request must still cache the entire region.
    full <- read_grid_counts(path, prefix)$data
    path <- stage_table_parquet(source, full)
  }
  if (endsWith(path, ".parquet")) {
    return(list(path = path, prefix = prefix, parquet = TRUE))
  }
  blocks <- grid_cached_blocks(source, prefix)
  list(path = path, prefix = prefix, parquet = FALSE, blocks = blocks)
}

#' Choose between Parquet, indexed text and a validating scan for every request
#' @noRd
grid_address_rows <- function(reader, state = NULL, ids = NULL) {
  if (reader$parquet) {
    data <- read_grid_parquet(reader$path, state, ids)
  } else if (!is.null(reader$blocks) && (!is.null(state) || !is.null(ids))) {
    data <- read_grid_blocks(
      reader$path,
      reader$blocks,
      reader$prefix,
      state,
      ids
    )
  } else {
    # A first text read validates the whole file while collecting matching
    # rows. A request for the full table also needs a sequential scan.
    return(read_grid_counts(reader$path, reader$prefix, state, ids))
  }
  if (anyDuplicated(data$GRID_ID)) {
    cli_abort("The selected address records contain duplicate grid IDs.")
  }
  list(data = data, blocks = reader$blocks)
}

#' Prepare repeated strip queries without holding all regional counts in memory
#' @noRd
grid_group_reader <- function(source, prefix) {
  reader <- grid_address_reader(source, prefix)
  if (reader$parquet) {
    ds <- arrow::open_dataset(
      reader$path,
      format = "parquet",
      partitioning = NULL
    )
    reader$n <- nrow(ds)
  } else {
    if (is.null(reader$blocks)) {
      # Validate once, collecting only the offsets for subsequent strips.
      reader$blocks <- grid_address_rows(reader, ids = character())$blocks
    }
    reader$n <- sum(reader$blocks$n)
  }
  reader
}

#' Match every member of the selected groups in polygon order
#' @noRd
grid_group_addresses <- function(reader, ids) {
  data <- grid_address_rows(reader, ids = ids)$data
  i <- match(ids, data$GRID_ID)
  if (anyNA(i)) {
    cli_abort("The address file is missing requested grid cells.")
  }
  data[i, ]
}

#' Publish the file and remember its offsets only after all matches succeed
#' @noRd
grid_publish_addresses <- function(source, prefix, blocks) {
  publish_staged_table(source)
  grid_remember_blocks(source, prefix, blocks)
}

#' Read a regional address file or a selection from the appropriate cache
#' @noRd
grid_counts <- function(
  location,
  release,
  download,
  state = NULL,
  ids = NULL,
  entire_region = FALSE
) {
  source <- grid_count_source(location, release, download)
  on.exit(unlink(source$stage, recursive = TRUE))
  reader <- grid_address_reader(source, location$prefix)

  # Compare all IDs for a full region without constructing a filter for
  # millions of rows. Validate before replacing a working cache.
  filter_ids <- if (entire_region) NULL else ids
  result <- grid_address_rows(reader, state, filter_ids)
  data <- dplyr::as_tibble(result$data)
  check_grid_ids(data, ids, entire_region)
  grid_publish_addresses(source, location$prefix, result$blocks)

  if (is.unsorted(data$GRID_ID)) {
    data <- data[order(data$GRID_ID, method = "radix"), ]
  }
  attr(data, "release") <- release
  data
}

#' Download address counts for Census Statistical Grid cells
#'
#' Reads a regional Address Count Listing File without downloading polygons.
#' Each row describes an entire 1 km cell. Border cells may appear in multiple
#' states. Summing separate state selections can double-count addresses.
#' @inheritParams census_grid
#' @inheritDotParams load_tiger refresh progress_bar
#' @param state Optional single state or territory name, postal abbreviation
#'   or FIPS code. Select cells containing that state in `STATEFP_LIST`.
#' @return A tibble with character `GRID_ID`, integer `TOTAL_HOUSING` (including
#'   transitory units) and `TOTAL_GROUP_QUARTERS`, hyphen-delimited character
#'   `STATEUSPS_LIST` and `STATEFP_LIST`, and numeric `AREALAND` and `AREAWATER`
#'   in square metres. Areas may total less than one square kilometre.
#'   The regional TOTAL row is excluded. The `release` attribute identifies
#'   the address file.
#' @seealso [census_grid()]
#' @examples
#' \dontrun{
#' grid_address_counts("RI", release = "112026")
#' }
#' @export
grid_address_counts <- function(
  state = NULL,
  region = NULL,
  release = NULL,
  year = NULL,
  ...
) {
  location <- grid_location(region, state, year)
  download <- grid_download_options(...)
  release <- grid_release(location, release, download$refresh)
  grid_counts(location, release, download, state = location$state)
}
