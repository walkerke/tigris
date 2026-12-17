#' Read one grid cell to identify the projection and lattice origin
#' @noRd
grid_sample <- function(path, location) {
  layer <- sub("[.]gpkg$", "", basename(path))
  query <- sprintf('SELECT * FROM "%s" LIMIT 1', layer)
  info <- st_read(path, query = query, quiet = TRUE)
  fields <- c("GRID_ID", "CENTLAT", "CENTLON")
  if (
    nrow(info) != 1L ||
      !all(fields %in% names(info)) ||
      !inherits(st_geometry(info), "sfc_POLYGON")
  ) {
    cli_abort("The Census grid must contain polygons with {.field {fields}}.")
  }
  check_grid_id_format(info$GRID_ID, location$prefix)
  crs <- st_crs(info)
  if (is.na(crs) || !isTRUE(startsWith(crs$proj4string, "+proj=aea "))) {
    cli_abort("The Census grid is missing its regional Albers projection.")
  }
  # Census specifies NAD83. Five 2026 files supply the GRS80 ellipsoid
  # but leave the datum unnamed. Retain the original Albers parameters.
  if (
    grepl("D_unnamed", crs$wkt, fixed = TRUE) &&
      grepl("+ellps=GRS80", crs$proj4string, fixed = TRUE)
  ) {
    wkt <- sub("D_unnamed", "North American Datum 1983", crs$wkt, fixed = TRUE)
    crs <- st_crs(sub("GCS_unnamed", "NAD83", wkt, fixed = TRUE))
  }
  list(
    layer = layer,
    prefix = location$prefix,
    crs = crs,
    id = info$GRID_ID,
    bbox = as.numeric(st_bbox(info))
  )
}

#' Download and validate the regional Census GeoPackage
#' @noRd
grid_source <- function(location, dir, download) {
  layer <- paste0(tolower(location$region), "_", location$year, "_grid")
  name <- paste0(layer, ".gpkg")
  path <- file.path(dir, name)
  if (!download$refresh && file.exists(path)) {
    return(path)
  }

  if (location$region %in% c("CONUS", "AK")) {
    size <- switch(
      location$region,
      CONUS = "311 MiB ZIP, 2 GiB extracted",
      AK = "67 MiB ZIP, 424 MiB extracted"
    )
    cli_bullets(c(
      "i" = "Downloading the full {.val {location$region}} grid ({size})."
    ))
    if (cache_scope() != "persistent") {
      cli_bullets(c(
        "i" = "Keep the file with {.code options(tigris_use_cache = TRUE)}."
      ))
    }
  }
  stage <- tempfile("grid-", tmpdir = dir)
  dir.create(stage)
  on.exit(unlink(stage, recursive = TRUE))
  archive <- file.path(stage, "download.zip")
  url <- paste0(location$base, "spatial/", layer, "_gpkg.zip")
  check <- function(zip) {
    tryCatch(
      {
        zip::unzip(zip, files = name, exdir = stage, overwrite = TRUE)
        grid_sample(file.path(stage, name), location)
        TRUE
      },
      warning = function(w) FALSE,
      error = function(e) FALSE
    )
  }
  tigris_download(
    url,
    archive,
    validate = check,
    progress = download$progress_bar
  )
  record_layer(stage, layer)
  publish_cache(stage, layer, dir)
  path
}

# The published lattice is useful for narrowing a query. Always fetch the
# actual polygons from Census and verify the full set of requested IDs.
#' Find the smallest grid window covering the requested IDs
#' @noRd
grid_window <- function(ids, info) {
  cells <- grid_id_parse(ids, info$prefix)
  anchor <- grid_id_parse(info$id, info$prefix)
  dx <- range(cells$col) - anchor$col
  dy <- anchor$row - rev(range(cells$row))
  info$bbox + 1000 * c(dx[1], dy[1], dx[2], dy[2])
}

#' Count candidates in large windows before allocating polygons in R
#' @noRd
grid_memory_warning <- function(path, info, bounds = NULL) {
  threshold <- 250000L
  if (is.null(bounds)) {
    n <- st_layers(path)$features[1]
  } else {
    span <- bounds[3:4] - bounds[1:2]
    limit <- prod(ceiling(span / 1000) + 2)
    if (limit < threshold) {
      return(invisible(NULL))
    }

    # The envelope may be mostly ocean. Count entries in the Census
    # GeoPackage's spatial index instead of assuming a dense grid.
    query <- sprintf(
      paste(
        'SELECT COUNT(*) AS n FROM "rtree_%s_sdogeometry"',
        'WHERE maxx >= %.16f AND maxy >= %.16f',
        'AND minx <= %.16f AND miny <= %.16f'
      ),
      info$layer,
      bounds[1],
      bounds[2],
      bounds[3],
      bounds[4]
    )
    # A missing index should not prevent a valid spatial read.
    n <- tryCatch(
      st_read(path, query = query, quiet = TRUE)$n,
      error = function(e) min(st_layers(path)$features[1], limit)
    )
  }
  if (length(n) == 1L && is.finite(n) && n >= threshold) {
    size <- format(n, scientific = FALSE, big.mark = ",")
    cli_warn(c(
      "This request will read about {size} candidate cells before filtering.",
      "i" = "Allow about 1 KiB per cell plus working memory."
    ))
  }
}

#' Read and verify the published polygons for a region or window
#' @noRd
grid_read <- function(path, info, bounds = NULL, expected = NULL) {
  wkt <- character()
  if (!is.null(bounds)) {
    # Expand a millimetre to avoid losing touches in WKT serialization.
    bounds <- as.numeric(bounds) + c(-1, -1, 1, 1) / 1000
    names(bounds) <- c("xmin", "ymin", "xmax", "ymax")
    wkt <- st_as_text(st_as_sfc(st_bbox(bounds)), digits = 16)
  }
  grid_memory_warning(path, info, bounds)
  x <- st_read(path, quiet = TRUE, wkt_filter = wkt)
  check_grid_id_format(x$GRID_ID, info$prefix)
  if (anyDuplicated(x$GRID_ID)) {
    cli_abort("The Census grid contains duplicate {.field GRID_ID} values.")
  }
  if (!is.null(expected)) {
    selected <- match(expected, x$GRID_ID)
    if (anyNA(selected)) {
      cli_abort("Some state grid IDs are missing from the spatial layer.")
    }
    x <- x[selected, ]
  }
  names(x)[names(x) == attr(x, "sf_column")] <- "geometry"
  st_geometry(x) <- "geometry"
  if (!identical(st_crs(x), info$crs)) {
    st_crs(x) <- NA
    st_crs(x) <- info$crs
  }
  x
}

# Densify bbox edges in their original coordinates before projecting. A
# west limit greater than the east limit denotes a dateline crossing.
#' Validate a spatial filter and turn a bounding box into a polygon
#' @noRd
grid_filter <- function(input) {
  if (is.null(input)) {
    return(NULL)
  }
  if (is.numeric(input) && !inherits(input, "bbox") && length(input) == 4L) {
    names(input) <- c("xmin", "ymin", "xmax", "ymax")
    input <- st_bbox(input, crs = 4269)
  }
  if (!inherits(input, c("bbox", "sf", "sfc")) || is.na(st_crs(input))) {
    cli_abort(c(
      "{.arg filter_by} must be an sf, sfc or bbox object with a CRS.",
      "i" = "You can also supply four longitude and latitude bounds."
    ))
  }
  if (inherits(input, "bbox")) {
    b <- as.numeric(input)
    if (!all(is.finite(b))) {
      cli_abort("Non-finite {.arg filter_by} bounds.")
    }
    if (st_is_longlat(input)) {
      if (any(abs(b[c(1, 3)]) > 180) || any(abs(b[c(2, 4)]) > 90)) {
        cli_abort("Invalid longitude/latitude bounds.")
      }
      if (b[1] > b[3]) {
        b[3] <- b[3] + 360
      }
    }
    if (b[1] >= b[3] || b[2] >= b[4]) {
      cli_abort("Invalid {.arg filter_by} bounds.")
    }
    x <- seq(b[1], b[3], length.out = 257)
    y <- seq(b[2], b[4], length.out = 257)
    ring <- rbind(
      cbind(x, b[2]),
      cbind(b[3], y[-1]),
      cbind(rev(x)[-1], b[4]),
      cbind(b[1], rev(y)[-1])
    )
    return(st_sfc(st_polygon(list(unname(ring))), crs = st_crs(input)))
  }
  geom <- st_geometry(input)
  if (!length(geom) || all(st_is_empty(geom))) {
    cli_abort("Please supply a non-empty {.arg filter_by} geometry.")
  }
  geom
}

#' Project a selection into regional Albers before testing intersections
#' @noRd
grid_project <- function(x, crs) {
  x <- x[!st_is_empty(x)]
  x <- st_transform(x, crs)
  if (any(st_is_empty(x))) {
    cli_abort("Could not project the selection into the grid CRS.")
  }
  if (!all(st_is_valid(x))) {
    x <- st_make_valid(x)
  }
  x
}

#' Look up all requested county GEOIDs within one state
#' @noRd
grid_counties <- function(location, county) {
  if (is.null(county)) {
    return(NULL)
  }
  if (is.null(location$state) || !length(county) || anyNA(county)) {
    cli_abort("Supply one {.arg state} and at least one valid {.arg county}.")
  }
  codes <- validate_county(
    location$state,
    county,
    multiple = TRUE,
    require_county = TRUE
  )
  if (length(codes) != length(county)) {
    cli_abort("Invalid {.arg county} selection.")
  }
  unique(paste0(location$state, codes))
}

# Keep every cell with positive-area overlap. Only boundary candidates need
# the full DE-9IM relation. No polygons are clipped.
#' Identify complete cells that overlap a county by area
#' @noRd
grid_overlap <- function(county, cells) {
  inside <- st_contains_properly(county, cells)[[1]]
  edge <- setdiff(st_intersects(county, cells)[[1]], inside)
  if (!length(edge)) {
    return(inside)
  }
  overlap <- st_relate(county, cells[edge], pattern = "2********")[[1]]
  c(inside, edge[overlap])
}

#' Get the exact TIGER/Line county boundaries in the grid projection
#' @noRd
grid_county_areas <- function(info, location, geoids, download) {
  layer <- counties(
    state = location$state,
    cb = FALSE,
    year = location$year,
    class = "sf",
    refresh = download$refresh,
    progress_bar = download$progress_bar
  )
  i <- match(geoids, layer$GEOID)
  if (anyNA(i)) {
    missing <- geoids[is.na(i)]
    cli_abort(
      "County GEOID {.val {missing}} is unavailable in {location$year}."
    )
  }
  areas <- grid_project(st_geometry(layer)[i], info$crs)
  if (length(areas) != length(i)) {
    cli_abort("Missing county geometry.")
  }
  areas
}

#' Read each county window separately and keep shared cells once
#' @noRd
grid_by_county <- function(path, info, location, geoids, download) {
  areas <- grid_county_areas(info, location, geoids, download)
  result <- lapply(seq_along(areas), function(j) {
    area <- areas[j]
    cells <- grid_read(path, info, st_bbox(area))
    cells[grid_overlap(area, st_geometry(cells)), ]
  })
  x <- do.call(rbind, result)
  x[!duplicated(x$GRID_ID), ]
}
