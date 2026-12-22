#' Download the US Census Bureau Statistical Grid
#'
#' Download complete 1 km cells from the Census Bureau's regional GeoPackages.
#' By default, the grid uses NAD83 longitude and latitude (EPSG:4269), like
#' TIGER/Line layers. Set `crs = NULL` to keep the original 1 km squares
#' in the region's Albers equal-area projection.
#'
#' @param state One state or territory name, postal abbreviation or FIPS code.
#'   Without `county`, selection uses the address file's state list even when
#'   `address_counts = FALSE`. Border cells can appear in both states.
#' @param county One or more county names or county FIPS codes within `state`.
#'   Includes cells with positive-area overlap with any requested
#'   full-resolution TIGER/Line county, including water. Shared cells
#'   are returned only once.
#' @param region One of CONUS (contiguous states and DC), AK, AS, GUCNMI
#'   (Guam and Northern Mariana Islands), HIMOI (Hawaii and Midway), PRUSVI
#'   (Puerto Rico and US Virgin Islands), or a grid prefix (CN, AK, AS, GC,
#'   HM, PV). Case is ignored. The aliases gu, hi and pr select whole regions.
#'   Omit when supplying `state`.
#' @param address_counts If TRUE, join whole-cell address counts from
#'   [grid_address_counts()]. Counts are not allocated to counties or states.
#' @param crs Output coordinate reference system accepted by [sf::st_crs()].
#'   Defaults to NAD83 (EPSG:4269). For area calculations or to measure
#'   distances along the grid in metres, use `crs = NULL` to retain the
#'   native Albers projection and skip the final transformation.
#' @param release A published grid address count release in `"MMYYYY"` format.
#'   Census publishes address counts twice a year. The grid series begins
#'   with November 2026 (`"112026"`). Earlier block releases do not cover
#'   grid cells. To find available codes, use the six digits before `.txt`
#'   in your region's filename in the
#'   [Census grid archive](https://www2.census.gov/geo/grids/2026/data/).
#'   By default, tigris checks for the latest release once per R session.
#'   Use `refresh = TRUE` to check again. If the directory is unavailable,
#'   tigris warns before using a cached release. Specify a release to work
#'   offline or reproduce a result.
#' @param year Grid vintage. Defaults to the `tigris_year` option if set,
#'   otherwise 2026. Currently only the 2026 grid is supported.
#' @param aggregate Leave `NULL` to return the official 1 km Census cells.
#'   Set to `2`, `5` or `10` to have tigris combine cells into groups of
#'   that many kilometres per side. These larger grids are derived by tigris.
#' @param counts Deprecated alias for `address_counts`. Supply only one name.
#' @inheritDotParams load_tiger filter_by refresh progress_bar
#'
#' @details All filtering takes place in the native Albers projection.
#'   Numeric bounds in `filter_by` use NAD83 longitude and latitude.
#'   The columns `CENTLAT` and `CENTLON` always contain decimal degrees.
#'   County and region requests ignore `release` when
#'   `address_counts = FALSE`.
#'   Selecting a state without a county always uses the address file.
#'
#'   In the native grid, each cell is a square with 1,000 m sides. In the
#'   default longitude and latitude coordinates, [sf::st_area()] uses a
#'   spherical model when s2 is enabled. Measured areas can be slightly
#'   above or below one square kilometre and vary with latitude. Use
#'   `crs = NULL` for area-weighted analysis or to measure the original
#'   squares. The choice of output CRS does not affect cell IDs or counts.
#'
#'   With `aggregate = 5`, rows 1 through 5 and columns 1 through 5 of the
#'   regional grid form the first group. The grouping stays fixed across
#'   requests. A group qualifies if any one of its 1 km cells meets all
#'   selection criteria. The result includes every published cell in that
#'   group, even outside the state, county or `filter_by` area. Shared groups
#'   appear once per call. Request adjacent counties together to avoid
#'   counting a shared group twice. Sums describe whole groups and can
#'   increase as the group size increases.
#'
#'   tigris dissolves the original polygons in Albers. Groups at the edge
#'   of the published grid can have fewer than `aggregate^2` cells and may
#'   have several parts. For housing units per square kilometre of grid
#'   footprint, use `TOTAL_HOUSING / N_CELLS`. For density per square
#'   kilometre of land, divide by `AREALAND / 1e6` where land area is positive.
#'   Only source layers are cached. Aggregates are computed on each call.
#'
#'   Filtering limits the features read into R. The entire regional
#'   archive is downloaded on first use. CONUS requires about 311 MiB for the
#'   ZIP and 2 GiB for the extracted GeoPackage. County selection also uses
#'   the national county file. A full CONUS read returns over eight million
#'   polygons. Texas alone has 699,001 cells in the November 2026 file.
#'   Its result with counts used about 600 MiB in a local test. Reading
#'   the candidates and joining counts require additional working memory.
#'
#'   By default, tigris reuses files during this session. Set
#'   `options(tigris_use_cache = TRUE)` to reuse them across sessions.
#'   Grid geometry always uses the GeoPackage. The optional Parquet setting
#'   applies to address data and county boundaries.
#' @return An sf object with `GRID_ID`, numeric `CENTLAT` and `CENTLON`,
#'   optional address fields and a polygon geometry column. When the address
#'   file is used, the `release` attribute identifies it.
#'
#'   Aggregated results have `MULTIPOLYGON` geometry, including groups
#'   with a single part. They use a tigris `AGG_ID` (e.g. `CN_5km_0420_0462`) in
#'   place of `GRID_ID`. `N_CELLS` counts the published 1 km cells, including
#'   those with zero addresses. Coordinates describe the centroid of the
#'   dissolved footprint. With `address_counts = TRUE`, counts and areas are
#'   summed and state lists include all contributing states. A missing count or
#'   area makes that group's sum missing. The `tigris` attribute is
#'   `"census_grid_aggregate"` and `aggregate` records the size in kilometres.
#' @seealso
#' [Census Statistical Grid](https://www.census.gov/geographies/grids.html)
#' @examples
#' \dontrun{
#' census_grid(region = "PRUSVI")
#' census_grid("PR", "San Juan", address_counts = TRUE)
#' tarrant <- census_grid("TX", "Tarrant", crs = NULL)
#' sf::st_area(tarrant[1, ]) # 1,000,000 square metres
#' dfw <- census_grid(
#'   "TX", c("Dallas", "Tarrant"), address_counts = TRUE, aggregate = 5
#' )
#' dfw$housing_per_km2 <- dfw$TOTAL_HOUSING / dfw$N_CELLS
#' census_grid(region = "CONUS", filter_by = c(-97.4, 32.7, -97.3, 32.8))
#' }
#' @export
census_grid <- function(
  state = NULL,
  county = NULL,
  region = NULL,
  address_counts = FALSE,
  crs = 4269,
  release = NULL,
  year = NULL,
  aggregate = NULL,
  ...,
  counts = NULL
) {
  if (!missing(counts)) {
    if (!missing(address_counts)) {
      cli_abort("Supply only {.arg address_counts}, without {.arg counts}.")
    }
    cli_warn(
      "{.arg counts} is deprecated. Use {.arg address_counts} instead.",
      class = "tigris_counts_deprecated"
    )
    address_counts <- counts
  }
  if (!is_bool(address_counts)) {
    cli_abort("{.arg address_counts} must be TRUE or FALSE.")
  }
  if (!is.null(crs) && is.na(st_crs(crs))) {
    cli_abort("Please supply a valid output {.arg crs} or NULL.")
  }

  if (!is.null(aggregate)) {
    if (
      !is.numeric(aggregate) ||
        length(aggregate) != 1L ||
        !aggregate %in% c(2, 5, 10)
    ) {
      cli_abort(
        "Set {.arg aggregate} to 2, 5 or 10, or leave it NULL for Census cells."
      )
    }
    aggregate <- as.integer(aggregate)
  }

  location <- grid_location(region, state, year)
  selection <- grid_selection(
    location,
    county,
    address_counts,
    release,
    aggregate,
    ...
  )
  x <- grid_cells(location, selection)

  if (address_counts && is.null(aggregate)) {
    x <- grid_join_counts(x, location, selection)
  }
  if (!is.null(crs)) {
    x <- st_transform(x, crs)
  }

  if (is.null(aggregate)) {
    attr(x, "tigris") <- "census_grid"
  } else {
    # A dissolve can yield both single and multipart polygons. Cast
    # after projection so empty results retain the same type too.
    st_geometry(x) <- st_cast(st_geometry(x), "MULTIPOLYGON")
    attr(x, "tigris") <- "census_grid_aggregate"
    attr(x, "aggregate") <- aggregate
  }
  attr(x, "release") <- selection$release
  x
}

#' Identify the cells to read and the address file needed for the request
#' @noRd
grid_selection <- function(
  location,
  county,
  counts,
  release,
  aggregate,
  ...,
  filter_by = NULL
) {
  download <- address_download_options(...)
  geoids <- grid_counties(location, county)
  filter <- grid_filter(filter_by)
  by_state <- !is.null(location$state) && is.null(geoids)

  if (counts || by_state) {
    release <- grid_release(location, release, download$refresh)
  } else {
    release <- NULL
  }

  # The state list is authoritative for state selections. A county
  # selection uses the TIGER/Line boundary instead.
  address <- NULL
  if (by_state && is.null(aggregate)) {
    address <- grid_counts(location, release, download, state = location$state)
    if (!nrow(address)) {
      cli_abort(
        "The address file has no cells for state {.val {location$state}}."
      )
    }
  }
  list(
    geoids = geoids,
    by_state = by_state,
    counts = counts,
    aggregate = aggregate,
    filter = filter,
    release = release,
    address = address,
    download = download
  )
}

#' Read the selected cells and apply any additional spatial filter
#' @noRd
grid_cells <- function(location, selection) {
  scope <- cache_scope()
  if (scope == "none") {
    dir <- tempfile("tigris-grid-")
    dir.create(dir)
    on.exit(unlink(dir, recursive = TRUE))
  } else {
    dir <- cache_path(scope)
  }
  path <- grid_source(location, dir, selection$download)
  info <- grid_sample(path, location)
  filter <- selection$filter
  if (!is.null(filter)) {
    filter <- grid_project(filter, info$crs)
  }

  if (!is.null(selection$aggregate)) {
    return(grid_aggregate_cells(path, info, location, selection, filter))
  }

  if (!is.null(selection$geoids)) {
    x <- grid_by_county(
      path,
      info,
      location,
      selection$geoids,
      selection$download
    )
  } else if (!is.null(filter)) {
    x <- grid_read(path, info, st_bbox(filter))
    if (!is.null(selection$address)) {
      x <- x[x$GRID_ID %in% selection$address$GRID_ID, ]
    }
  } else if (!is.null(selection$address)) {
    ids <- selection$address$GRID_ID
    x <- grid_read(path, info, grid_window(ids, info), expected = ids)
  } else {
    x <- grid_read(path, info)
  }

  if (!is.null(filter)) {
    keep <- lengths(st_intersects(st_geometry(x), filter)) > 0L
    x <- x[keep, ]
  }
  if (is.unsorted(x$GRID_ID)) {
    x <- x[order(x$GRID_ID, method = "radix"), ]
  }
  rownames(x) <- NULL
  x$CENTLAT <- as.numeric(x$CENTLAT)
  x$CENTLON <- as.numeric(x$CENTLON)
  x
}

#' Match whole-cell counts without changing the spatial selection
#' @noRd
grid_join_counts <- function(x, location, selection) {
  address <- selection$address
  if (is.null(address)) {
    entire_region <- is.null(selection$geoids) && is.null(selection$filter)
    address <- grid_counts(
      location,
      selection$release,
      selection$download,
      ids = x$GRID_ID,
      entire_region = entire_region
    )
  }

  i <- match(x$GRID_ID, address$GRID_ID)
  if (anyNA(i)) {
    cli_abort("The address file is missing requested grid cells.")
  }
  if (
    !is.null(selection$geoids) &&
      !all(grid_in_state(address$STATEFP_LIST[i], location$state))
  ) {
    cli_warn(c(
      "Some county cells lack the requested state in the address file.",
      "i" = "Keeping all cells that overlap the requested counties."
    ))
  }
  fields <- setdiff(names(grid_columns), "GRID_ID")
  for (field in fields) {
    x[[field]] <- address[[field]][i]
  }
  x[c("GRID_ID", "CENTLAT", "CENTLON", fields, "geometry")]
}
