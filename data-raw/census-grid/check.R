# Feasibility check only. Run with a directory of original Census downloads
# as described in README.md. No network, package cache or installed tigris.
library(sf)
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
src <- normalizePath(args[[1]], mustWork = TRUE)
county_zip <- paste0("/vsizip/", src, "/tl_2026_us_county.zip")

check_county <- function(county, gpkg, layer, work) {
  bbox <- st_as_text(st_as_sfc(st_bbox(county)), digits = 16)
  candidates <- st_read(
    gpkg,
    wkt_filter = bbox,
    quiet = TRUE,
    fid_column_name = "fid"
  )
  keep <- st_relate(county, candidates, pattern = "2********")[[1]]
  key <- st_drop_geometry(candidates)[keep, c("GRID_ID", "fid")]
  stopifnot(nrow(key) > 0, !anyDuplicated(key$GRID_ID))

  # Simulate a warm read against this exact copy of the GeoPackage.
  path <- file.path(work, paste0(county$GEOID, ".rds"))
  saveRDS(key, path)
  saved <- readRDS(path)
  stopifnot(all(grepl("^[0-9]+$", saved$fid)))
  query <- sprintf(
    'SELECT * FROM "%s" WHERE id IN (%s)',
    layer,
    paste(saved$fid, collapse = ",")
  )
  replay <- st_read(gpkg, query = query, quiet = TRUE)
  stopifnot(
    nrow(replay) == nrow(saved),
    setequal(replay$GRID_ID, saved$GRID_ID)
  )
  if (county$GEOID %in% c("72127", "48439")) {
    centers <- st_centroid(st_geometry(replay))
    outside <- sum(lengths(st_intersects(centers, county)) == 0L)
    cat(
      county$GEOID,
      ":",
      nrow(candidates),
      "candidates,",
      nrow(replay),
      "replayed cells,",
      outside,
      "centers outside\n"
    )
  }
  key
}

check_region <- function(region, states) {
  layer <- paste0(tolower(region), "_2026_grid")
  work <- tempfile()
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE))
  gpkg <- unzip(
    file.path(src, paste0(layer, "_gpkg.zip")),
    files = paste0(layer, ".gpkg"),
    exdir = work
  )
  grid <- st_read(gpkg, quiet = TRUE, fid_column_name = "fid")
  a <- read.delim(
    file.path(src, paste0(region, "_Grid_ACLF_112026.txt")),
    sep = "|",
    colClasses = "character"
  )
  total <- a$GRID_ID == "TOTAL"
  stopifnot(sum(total) == 1L)
  for (field in c("TOTAL_HOUSING", "TOTAL_GROUP_QUARTERS")) {
    stopifnot(
      sum(as.numeric(a[[field]][!total])) == as.numeric(a[[field]][total])
    )
  }
  ids <- grid$GRID_ID
  stopifnot(
    !anyDuplicated(ids),
    !anyDuplicated(a$GRID_ID),
    setequal(ids, a$GRID_ID[!total])
  )
  a <- a[match(ids, a$GRID_ID), ]

  # Infer a center from one cell, then check every ring against the lattice.
  row <- as.integer(substr(ids, 4, 7))
  col <- as.integer(substr(ids, 9, 12))
  centers <- st_centroid(st_geometry(grid))
  xy <- st_coordinates(centers)
  x <- xy[1, 1] + 1000 * (col - col[1])
  y <- xy[1, 2] - 1000 * (row - row[1])
  v <- st_coordinates(grid)
  stopifnot(
    all(st_geometry_type(grid) == "POLYGON"),
    all(tabulate(v[, "L2"], nrow(grid)) == 5L),
    all(abs(v[, "X"] - x[v[, "L2"]]) == 500),
    all(abs(v[, "Y"] - y[v[, "L2"]]) == 500),
    all(as.numeric(st_area(grid)) == 1e6)
  )
  reference <- st_as_sf(
    data.frame(lon = as.numeric(grid$CENTLON), lat = as.numeric(grid$CENTLAT)),
    coords = c("lon", "lat"),
    crs = 4269
  )
  err <- st_distance(st_transform(centers, 4269), reference, by_element = TRUE)
  stopifnot(max(as.numeric(err)) < 1)

  sql <- sprintf(
    "SELECT GEOID FROM tl_2026_us_county WHERE STATEFP IN ('%s')",
    paste(states, collapse = "','")
  )
  counties <- st_transform(
    st_read(county_zip, query = sql, quiet = TRUE),
    st_crs(grid)
  )
  stopifnot(nrow(counties) > 0, all(st_is_valid(counties)))
  # Full-region reference independent of the bbox prefilter and row lookup.
  hits <- st_intersects(counties, grid)
  touches <- st_touches(counties, grid)
  expected <- Map(setdiff, hits, touches)
  for (i in seq_len(nrow(counties))) {
    county <- counties[i, ]
    key <- check_county(county, gpkg, layer, work)
    stopifnot(setequal(key$GRID_ID, ids[expected[[i]]]))
  }
  pairs <- unlist(expected, use.names = FALSE)
  state <- rep(substr(counties$GEOID, 1, 2), lengths(expected))
  data.frame(
    region,
    cells = length(ids),
    counties = nrow(counties),
    pairs = length(pairs),
    shared = sum(table(pairs) > 1L),
    uncovered = length(ids) - length(unique(pairs)),
    state_mismatches = sum(
      !mapply("%in%", state, strsplit(a$STATEFP_LIST[pairs], "-", fixed = TRUE))
    ),
    max_error_m = max(as.numeric(err))
  )
}

regions <- list(
  AS = "60",
  GUCNMI = c("66", "69"),
  HIMOI = "15",
  PRUSVI = c("72", "78")
)
print(
  do.call(rbind, Map(check_region, names(regions), regions)),
  row.names = FALSE
)

# Optional large-file test. Only query a few counties and stream the ACLF.
check_conus <- function(gpkg) {
  layer <- "conus_2026_grid"
  work <- tempfile()
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE))
  sample <- st_read(
    gpkg,
    query = "SELECT * FROM conus_2026_grid LIMIT 1",
    quiet = TRUE
  )
  sql <- paste(
    "SELECT GEOID FROM tl_2026_us_county",
    "WHERE GEOID = '48439' OR STATEFP = '44'"
  )
  counties <- st_read(county_zip, query = sql, quiet = TRUE) |>
    st_transform(st_crs(sample))
  stopifnot(nrow(counties) == 6L, all(st_is_valid(counties)))
  keys <- lapply(seq_len(nrow(counties)), function(i) {
    check_county(counties[i, ], gpkg, layer, work)$GRID_ID
  })
  tarrant <- keys[[which(counties$GEOID == "48439")]]
  ri <- unique(unlist(keys[counties$GEOID != "48439"]))
  con <- file(file.path(src, "CONUS_Grid_ACLF_112026.txt"), "r")
  on.exit(close(con), add = TRUE)
  header <- readLines(con, 1)
  matched <- character()
  repeat {
    chunk <- readLines(con, 100000L)
    if (!length(chunk)) {
      break
    }
    keep <- substr(chunk, 1, 12) %in%
      c(tarrant, ri) |
      grepl("^([^|]*[|]){4}([0-9]{2}-)*44(-|[|])", chunk, perl = TRUE)
    matched <- c(matched, chunk[keep])
  }
  a <- read.delim(
    text = c(header, matched),
    sep = "|",
    colClasses = "character"
  )
  stopifnot(
    !anyDuplicated(a$GRID_ID),
    all(c(tarrant, ri) %in% a$GRID_ID),
    all(a$STATEFP_LIST[a$GRID_ID %in% tarrant] == "48")
  )
  official <- a$GRID_ID[grepl("(^|-)44(-|$)", a$STATEFP_LIST)]
  cat(
    "RI county union:",
    length(ri),
    "ACLF:",
    length(official),
    "county only:",
    length(setdiff(ri, official)),
    "ACLF only:",
    length(setdiff(official, ri)),
    "\n"
  )
  stopifnot(setequal(ri, official))
}

conus <- file.path(src, "conus_2026_grid.gpkg")
if (file.exists(conus)) {
  check_conus(conus)
} else {
  message("Skipping optional CONUS check")
}
