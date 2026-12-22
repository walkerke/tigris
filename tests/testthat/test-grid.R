# Small artificial cells in CONUS Albers. Fixtures are deliberately out of
# order, share a state boundary and have different land/water coverage.
grid_lines <- c(
  paste0(
    "GRID_ID|TOTAL_HOUSING|TOTAL_GROUP_QUARTERS|STATEUSPS_LIST|",
    "STATEFP_LIST|AREALAND|AREAWATER"
  ),
  "CN_0001_0002|4|0|OK-TX|40-48|500000|500000",
  "CN_0001_0001|0|1|TX|48|1000000|0",
  "CN_0001_0003|5|1|OK|40|23|0",
  "TOTAL|9|2||||"
)

grid_box <- function(left, right, bottom = 0, top = 1000) {
  sf::st_as_sfc(sf::st_bbox(
    c(xmin = left, ymin = bottom, xmax = right, ymax = top),
    crs = 5070
  ))
}

grid_fixture <- function(dir) {
  name <- "conus_2026_grid"
  file <- file.path(dir, paste0(name, ".gpkg"))
  layer <- sf::st_sf(
    GRID_ID = sprintf("CN_0001_%04d", 1:3),
    CENTLAT = "+23.004500",
    CENTLON = "-096.000000",
    geometry = c(grid_box(0, 1000), grid_box(1000, 2000), grid_box(2000, 3000))
  )
  sf::st_write(
    layer[c(3, 1, 2), ],
    file,
    quiet = TRUE,
    layer_options = "GEOMETRY_NAME=sdogeometry"
  )
  zip <- file.path(dir, "source.zip")
  zip::zipr(zip, file)
  function(url, path, validate = NULL, ...) {
    if (endsWith(url, "conus_2026_grid_gpkg.zip")) {
      stopifnot(file.copy(zip, path, overwrite = TRUE), validate(path))
    } else if (endsWith(url, "CONUS_Grid_ACLF_112026.txt")) {
      writeLines(grid_lines, path)
    } else {
      stop("Unexpected download ", url)
    }
    invisible(path)
  }
}

grid_cache <- function() {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_envvar(
    c(TIGRIS_CACHE_DIR = file.path(dir, "cache")),
    .local_envir = parent.frame()
  )
  withr::local_options(
    list(
      tigris_use_cache = TRUE,
      tigris_refresh = FALSE,
      tigris_cache_format = "shapefile"
    ),
    .local_envir = parent.frame()
  )
  dir
}

test_that("region and state selection are strict and include territories", {
  expect_equal(
    grid_location("cn", "District of Columbia", 2026)$region,
    "CONUS"
  )
  expect_equal(grid_location("hi", 15, 2026)$region, "HIMOI")
  expect_equal(grid_location("PR", "VI", 2026)$region, "PRUSVI")
  expect_equal(grid_location("GC", "MP", 2026)$region, "GUCNMI")
  expect_equal(grid_location("as", "60", 2026)$region, "AS")
  expect_equal(grid_location(NULL, 2, 2026)$region, "AK")
  expect_error(census_grid(), "region")
  expect_error(census_grid(region = "CN", state = "AK"), "belongs")
  expect_error(census_grid(region = "CN", county = "Tarrant"), "state")
  expect_error(
    census_grid(state = "TX", county = c("Dallas", "zzzz")),
    "county"
  )
  expect_error(census_grid(state = c("CA", "WA")), "state")
  expect_error(census_grid(region = "AK", year = 2025), "2026")
  expect_error(census_grid(region = "AK", year = 2026.5), "2026")
  expect_error(census_grid(region = "AK", year = NA), "2026")
  expect_equal(grid_location("AK", NULL, "2026")$year, 2026L)
  expect_error(census_grid("AK", release = "132026"), "MMYYYY")
  expect_error(
    census_grid(region = "AK", address_counts = TRUE, release = "132026"),
    "MMYYYY"
  )
  expect_error(grid_address_counts("AK", release = "132026"), "MMYYYY")
  expect_error(
    census_grid("AK", filter_by = sf::st_sfc(sf::st_point(c(1, 2)))),
    "CRS"
  )
  expect_error(census_grid(region = "CN", address_counts = NA), "counts")
})

test_that("the deprecated counts alias preserves grid selection and results", {
  dir <- grid_cache()
  local_mocked_bindings(tigris_download = grid_fixture(dir))
  expect_error(
    census_grid("TX", counts = TRUE, address_counts = FALSE),
    "Supply only"
  )
  for (flag in c(TRUE, FALSE)) {
    for (size in list(NULL, 2)) {
      get_grid <- function(...) {
        census_grid(
          "TX",
          ...,
          release = "112026",
          crs = NULL,
          aggregate = size,
          filter_by = grid_box(0, 1900),
          progress_bar = FALSE
        )
      }
      expect_warning(
        old <- get_grid(counts = flag),
        "deprecated.*address_counts",
        class = "tigris_counts_deprecated"
      )
      expect_no_warning(new <- get_grid(address_counts = flag))
      expect_identical(old, new)
      expect_identical("TOTAL_HOUSING" %in% names(new), flag)
    }
  }
  expect_no_warning(pos <- census_grid("TX", NULL, NULL, TRUE, NULL, "112026"))
  expect_identical(pos$TOTAL_HOUSING, c(0L, 4L))
})

test_that("release is ignored only when no address file is needed", {
  dir <- grid_cache()
  download <- grid_fixture(dir)
  local_mocked_bindings(
    grid_releases = function(...) stop("unexpected release lookup"),
    tigris_download = function(url, ...) {
      if (endsWith(url, ".txt")) {
        stop("unexpected address download")
      }
      download(url, ...)
    },
    counties = function(...) {
      sf::st_sf(
        GEOID = "48439",
        geometry = grid_box(0, 1000)
      )
    }
  )
  for (size in list(NULL, 5)) {
    region <- census_grid(region = "CN", aggregate = size, release = "112026")
    county <- census_grid("TX", "Tarrant", aggregate = size, release = "112026")
    expect_identical(region, census_grid(region = "CN", aggregate = size))
    expect_identical(county, census_grid("TX", "Tarrant", aggregate = size))
    expect_null(attr(region, "release"))
    expect_null(attr(county, "release"))
  }
  expect_identical(tigris_cache_info()$format, "gpkg")

  local_mocked_bindings(tigris_download = download)
  for (size in list(NULL, 2)) {
    state <- census_grid("TX", aggregate = size, release = "112026")
    expect_identical(attr(state, "release"), "112026")
    expect_false("TOTAL_HOUSING" %in% names(state))
    expect_equal(nrow(state), if (is.null(size)) 2L else 1L)
  }
})

test_that("latest release is regional, exact and chronological", {
  grid_cache()
  listing <- paste0(
    '<a href="',
    c(
      "CONUS_Grid_ACLF_112026.txt",
      "CONUS_Grid_ACLF_072027.txt",
      "CONUS_Grid_ACLF_112027.txt.old",
      "AK_Grid_ACLF_112027.txt",
      "CONUS_Grid_ACLF_132027.txt"
    ),
    '">x</a>',
    collapse = "\n"
  )
  httr2::local_mocked_responses(function(req) {
    httr2::response(200, body = charToRaw(listing))
  })
  expect_equal(grid_release(grid_location("CN", NULL, 2026), NULL), "072027")
  expect_error(
    grid_release(grid_location("AS", NULL, 2026), NULL),
    "No matching"
  )
  expect_equal(
    grid_release(grid_location("AS", NULL, 2026), "112026"),
    "112026"
  )
})

test_that("address validation covers all rows before subsetting", {
  file <- withr::local_tempfile()
  read <- function(lines) {
    writeLines(lines, file)
    read_grid_counts(file, "CN", state = "48")$data
  }
  x <- read(grid_lines)
  expect_equal(nrow(x), 2)
  expect_type(x$TOTAL_HOUSING, "integer")
  expect_true("40-48" %in% x$STATEFP_LIST)
  expect_false(grid_in_state("148", "48"))
  expect_error(read(grid_lines[-5]), "TOTAL")
  expect_error(read(sub("TOTAL[|]9", "TOTAL|8", grid_lines)), "TOTAL")
  expect_error(
    read(sub("CN_0001_0003", "CN_0001_0002", grid_lines)),
    "Duplicate"
  )
  expect_error(read(sub("CN_0001_0003", "PV_0001_0003", grid_lines)), "GRID_ID")
  expect_warning(
    missing <- read(sub("0001[|]0[|]1", "0001||1", grid_lines)),
    "NA"
  )
  expect_true(anyNA(missing$TOTAL_HOUSING))
})

test_that("official geometry and counts join by ID and can be reused offline", {
  dir <- grid_cache()
  local_mocked_bindings(tigris_download = grid_fixture(dir))
  withr::local_options(tigris_year = 2020)
  expect_error(census_grid(region = "CN", year = NULL), "2026")
  expect_error(grid_address_counts("TX", year = NULL), "2026")
  cells <- census_grid(region = "CN", year = 2026, crs = NULL)
  withr::local_options(tigris_year = NULL)
  default <- census_grid(region = "CN", year = NULL)
  expect_equal(sf::st_crs(default)$epsg, 4269)
  expect_equal(
    sf::st_geometry(default),
    sf::st_transform(sf::st_geometry(cells), 4269)
  )
  expect_s3_class(cells, "sf")
  expect_equal(nrow(tigris_cache_info()), 1)
  expect_equal(attr(cells, "tigris"), "census_grid")
  expect_equal(names(cells), c("GRID_ID", "CENTLAT", "CENTLON", "geometry"))
  expect_type(cells$CENTLAT, "double")
  expect_equal(as.numeric(sf::st_area(cells)), rep(1e6, 3))
  counts <- grid_address_counts("TX", release = "112026")
  expect_s3_class(counts, "tbl_df")
  expect_identical(counts$TOTAL_HOUSING, c(0L, 4L))
  expect_setequal(tigris_cache_info()$format, c("gpkg", "text"))
  expect_length(list.files(Sys.getenv("TIGRIS_CACHE_DIR"), pattern = "zip$"), 0)
  local_mocked_bindings(tigris_download = function(...) {
    stop("unexpected download")
  })
  tx <- census_grid("TX", release = "112026", address_counts = TRUE)
  expect_identical(tx$GRID_ID, counts$GRID_ID)
  expect_identical(tx$TOTAL_HOUSING, counts$TOTAL_HOUSING)
  expect_identical(attr(tx, "release"), "112026")
  ok <- census_grid(
    state = "OK",
    release = "112026",
    filter_by = grid_box(500, 1500)
  )
  expect_identical(ok$GRID_ID, cells$GRID_ID[2])
  expect_false("TOTAL_HOUSING" %in% names(ok))
  expect_error(
    census_grid(region = "CN", refresh = TRUE),
    "unexpected download"
  )
  expect_identical(census_grid(region = "CN"), default)
  tigris_cache_clear("conus_2026_grid", dry_run = FALSE)
  expect_equal(tigris_cache_info()$format, "text")
})

test_that("county overlap excludes touches and keeps slivers once", {
  dir <- grid_cache()
  local_mocked_bindings(
    tigris_download = grid_fixture(dir),
    counties = function(...) {
      sf::st_sf(
        GEOID = c("48439", "48113"),
        geometry = c(grid_box(0, 1000.01), grid_box(1000.01, 2000))
      )
    }
  )
  one <- census_grid("TX", "Dallas")
  expect_identical(one$GRID_ID, "CN_0001_0002")
  both <- census_grid(
    state = "TX",
    county = c("Dallas", "Tarrant"),
    address_counts = TRUE,
    release = "112026"
  )
  expect_identical(both$GRID_ID, c("CN_0001_0001", "CN_0001_0002"))
  expect_equal(sum(both$TOTAL_HOUSING), 4L)
  # Unlike county overlap, filter_by includes a touch on the shared edge.
  touched <- census_grid(
    state = "TX",
    county = "439",
    filter_by = grid_box(1000, 1100)
  )
  expect_identical(touched$GRID_ID, both$GRID_ID)
  expect_error(census_grid(state = "TX", county = "Harris"), "GEOID")
  empty <- census_grid(
    region = "CN",
    filter_by = grid_box(4000, 5000),
    address_counts = TRUE,
    release = "112026",
    crs = 4326
  )
  expect_equal(nrow(empty), 0)
  expect_identical(names(empty), names(both))
  expect_equal(sf::st_crs(empty)$epsg, 4326)
})

test_that("grid caches honor bypass and optional Parquet", {
  dir <- grid_cache()
  local_mocked_bindings(tigris_download = grid_fixture(dir))
  withr::local_options(tigris_use_cache = FALSE)
  source <- census_grid(
    region = "CN",
    address_counts = TRUE,
    release = "112026"
  )
  expect_false(dir.exists(Sys.getenv("TIGRIS_CACHE_DIR")))
  skip_if_not_installed("arrow", "12.0.0")
  skip_if_not_installed("wk", "0.9.0")
  skip_if_not(
    arrow::arrow_with_parquet() &&
      arrow::arrow_with_dataset() &&
      arrow::codec_is_available("zstd")
  )
  withr::local_options(tigris_use_cache = TRUE, tigris_cache_format = "parquet")
  expect_identical(
    census_grid(region = "CN", address_counts = TRUE, release = "112026"),
    source
  )
  expect_setequal(tigris_cache_info()$format, c("gpkg", "parquet"))
  expect_identical(
    census_grid(region = "CN", address_counts = TRUE, release = "112026"),
    source
  )
  expect_equal(nrow(grid_address_counts(state = "TX", release = "112026")), 2)
})

test_that("a missing requested grid ID does not replace a good counts cache", {
  dir <- grid_cache()
  download <- grid_fixture(dir)
  local_mocked_bindings(tigris_download = download)
  first <- census_grid(
    region = "CN",
    address_counts = TRUE,
    release = "112026",
    filter_by = grid_box(2001, 2999)
  )
  local_mocked_bindings(tigris_download = function(url, path, ...) {
    if (endsWith(url, ".txt")) {
      writeLines(c(grid_lines[1:3], "TOTAL|4|1||||"), path)
    } else {
      download(url, path, ...)
    }
  })
  expect_error(
    census_grid(
      region = "CN",
      address_counts = TRUE,
      release = "112026",
      filter_by = grid_box(2001, 2999),
      refresh = TRUE
    ),
    "missing requested"
  )
  expect_error(
    census_grid(
      region = "CN",
      address_counts = TRUE,
      release = "112026",
      refresh = TRUE
    ),
    "different cell counts"
  )
  expect_equal(
    nrow(census_grid(region = "CN", address_counts = TRUE, release = "112026")),
    3
  )
  expect_identical(
    census_grid(
      region = "CN",
      address_counts = TRUE,
      release = "112026",
      filter_by = grid_box(2001, 2999)
    ),
    first
  )
})

test_that("regional CRSs without EPSG codes must match before binding", {
  x <- sf::st_sf(id = 1L, geometry = grid_box(0, 1000))
  attr(x, "tigris") <- "census_grid"
  custom <- function(lon) {
    proj <- paste(
      "+proj=aea +lat_1=30 +lat_2=40 +datum=NAD83 +lon_0=",
      lon,
      sep = ""
    )
    sf::st_transform(x, proj)
  }
  a <- custom(-97)
  b <- custom(-98)
  expect_true(is.na(sf::st_crs(a)$epsg) && is.na(sf::st_crs(b)$epsg))
  expect_error(rbind_tigris(a, b), "coordinate reference")
  expect_equal(
    nrow(rbind_tigris(sf::st_transform(a, 4269), sf::st_transform(b, 4269))),
    2
  )
})

test_that("an antimeridian bbox follows the short crossing", {
  ak <- sf::st_crs(
    "+proj=aea +lat_0=51 +lat_1=55 +lat_2=68 +lon_0=-150 +datum=NAD83"
  )
  projected <- grid_project(grid_filter(c(178, 50, -178, 54)), ak)
  points <- sf::st_as_sf(
    data.frame(x = c(-179, 179, -150), y = 52),
    coords = c("x", "y"),
    crs = 4269
  )
  expect_identical(
    lengths(sf::st_intersects(sf::st_transform(points, ak), projected)),
    c(1L, 1L, 0L)
  )
})

test_that("positional territory names select states and not entire regions", {
  grid_cache()
  local_mocked_bindings(
    grid_counts = function(location, release, download, state, ...) {
      data.frame(GRID_ID = location$prefix, state = state)
    },
    grid_cells = function(location, selection) selection$address
  )
  for (state in c("PR", "GU")) {
    fips <- if (state == "PR") "72" else "66"
    x <- census_grid(state, release = "112026", crs = NULL)
    expect_identical(x$state, fips)
    expect_identical(grid_address_counts(state, release = "112026")$state, fips)
  }
})

test_that("release lookup respects refresh and explicit releases", {
  grid_cache()
  listing <- 0L
  local_mocked_bindings(grid_releases = function(location) {
    listing <<- listing + 1L
    c("112026", "122026", "012027", "022027")[listing]
  })
  location <- grid_location("CN", NULL, 2026)
  expect_identical(grid_release(location, NULL), "112026")
  expect_identical(grid_release(location, NULL), "112026")
  expect_identical(grid_release(location, "072026", refresh = TRUE), "072026")
  expect_identical(grid_release(location, NULL, refresh = TRUE), "122026")
  expect_identical(grid_release(location, NULL), "122026")
  withr::local_options(tigris_use_cache = FALSE)
  expect_identical(grid_release(location, NULL), "012027")
  expect_identical(grid_release(location, NULL), "022027")
})

test_that("offline fallback is regional, explicit and disabled by refresh", {
  grid_cache()
  local_mocked_bindings(
    grid_releases = function(location) stop("offline"),
    tigris_download = function(url, path, progress) {
      expect_false(progress)
      writeLines(grid_lines, path)
    }
  )
  for (release in c("012027", "112026")) {
    grid_address_counts("TX", release = release, progress_bar = FALSE)
  }
  # An inventory left behind after a file was removed is not a release.
  stale <- file.path(
    Sys.getenv("TIGRIS_CACHE_DIR"),
    "grid_2026_CONUS_Grid_ACLF_022027"
  )
  writeLines(
    c("tigris cache 1", paste0(basename(stale), ".txt")),
    paste0(stale, ".tigris")
  )
  expect_warning(tx <- grid_address_counts("TX"), "012027")
  expect_identical(attr(tx, "release"), "012027")
  expect_identical(tx$TOTAL_HOUSING, c(0L, 4L))
  expect_error(grid_address_counts("TX", refresh = TRUE), "offline")
  expect_error(grid_address_counts("PR"), "offline")
  withr::local_options(tigris_use_cache = FALSE)
  expect_error(grid_address_counts("TX"), "offline")
})

test_that("text offsets handle line endings, blocks and a separate TOTAL", {
  file <- withr::local_tempfile()
  ids <- sprintf("CN_0001_%04d", 1:8192)
  # The first block spans the second block's IDs. A range alone is insufficient.
  ids[c(1, 8192)] <- ids[c(8192, 1)]
  lines <- c(
    grid_lines[1],
    paste0(ids[1:4096], "|1|0|TX|48|0|0"),
    paste0(ids[4097:8192], "|1|0|OK|40|1|0"),
    "TOTAL|8192|0||||"
  )
  for (eol in c("\n", "\r\n")) {
    writeBin(charToRaw(paste0(paste(lines, collapse = eol), eol)), file)
    result <- read_grid_counts(file, "CN", state = "48")
    expect_identical(result$data$GRID_ID, ids[1:4096])
    blocks <- result$blocks
    expect_equal(nrow(blocks), 2L)
    ok <- read_grid_blocks(file, blocks, "CN", "40", NULL)
    expect_identical(ok$GRID_ID, ids[4097:8192])
    sel <- ids[c(1, 4096, 4097, 8192)]
    expect_identical(
      read_grid_blocks(file, blocks, "CN", NULL, sel)$GRID_ID,
      sel
    )
    empty <- read_grid_blocks(file, blocks, "CN", NULL, character())
    expect_equal(nrow(empty), 0L)
    expect_named(empty, names(grid_columns))
  }
})

test_that("a modified text file must be validated again", {
  dir <- grid_cache()
  local_mocked_bindings(tigris_download = grid_fixture(dir))
  original <- grid_address_counts("TX", release = "112026")
  path <- list.files(Sys.getenv("TIGRIS_CACHE_DIR"), "txt$", full.names = TRUE)
  writeLines(grid_lines[-5], path)
  expect_error(grid_address_counts("TX", release = "112026"), "TOTAL")
  expect_identical(
    grid_address_counts("TX", release = "112026", refresh = TRUE),
    original
  )
})

test_that("Parquet conversion reuses cached text and keeps the full region", {
  skip_if_not_installed("arrow", "12.0.0")
  skip_if_not_installed("wk", "0.9.0")
  skip_if_not(
    arrow::arrow_with_parquet() &&
      arrow::arrow_with_dataset() &&
      arrow::codec_is_available("zstd")
  )
  dir <- grid_cache()
  local_mocked_bindings(tigris_download = grid_fixture(dir))
  original <- grid_address_counts("TX", release = "112026")
  local_mocked_bindings(tigris_download = function(...) {
    stop("unexpected download")
  })
  withr::local_options(tigris_cache_format = "parquet")
  expect_identical(grid_address_counts("TX", release = "112026"), original)
  expect_identical(tigris_cache_info()$format, "parquet")
  expect_equal(
    nrow(grid_address_counts(region = "CONUS", release = "112026")),
    3
  )
  expect_equal(nrow(grid_address_counts("OK", release = "112026")), 2)
})

test_that("large sparse windows warn based on actual index candidates", {
  dir <- grid_cache()
  local_mocked_bindings(tigris_download = grid_fixture(dir))
  wide <- grid_box(-1e6, 1e6, -1e6, 1e6)
  expect_no_warning(x <- census_grid(region = "CN", filter_by = wide))
  expect_equal(nrow(x), 3)
  local_mocked_bindings(st_read = function(...) data.frame(n = 250001L))
  expect_warning(
    grid_memory_warning("grid", list(layer = "grid"), sf::st_bbox(wide)),
    "250,001"
  )
})

test_that("American Samoa matches the November 2026 counts", {
  skip_on_cran()
  grid_cache()
  withr::local_options(tigris_year = NULL)
  as_grid <- census_grid(
    "AS",
    address_counts = TRUE,
    release = "112026",
    progress_bar = FALSE
  )
  expect_equal(nrow(as_grid), 1700L)
  expect_equal(sf::st_crs(as_grid)$epsg, 4269)
  expect_equal(sum(as_grid$TOTAL_HOUSING), 11675)
  expect_equal(sum(as_grid$TOTAL_GROUP_QUARTERS), 45)
  native <- census_grid(region = "AS", crs = NULL, progress_bar = FALSE)
  expect_identical(as_grid$GRID_ID, native$GRID_ID)
  expect_equal(as.numeric(sf::st_area(native)), rep(1e6, 1700))
  expect_equal(
    sf::st_geometry(as_grid),
    sf::st_geometry(sf::st_transform(native, 4269))
  )
  groups <- census_grid(
    region = "AS",
    aggregate = 5,
    address_counts = TRUE,
    crs = NULL,
    release = "112026",
    progress_bar = FALSE
  )
  expect_equal(nrow(groups), 105L)
  expect_equal(sum(groups$N_CELLS < 25L), 66L)
  expect_equal(sum(groups$N_CELLS), nrow(as_grid))
  expect_equal(sum(groups$TOTAL_HOUSING), sum(as_grid$TOTAL_HOUSING))
  expect_equal(
    sum(groups$TOTAL_GROUP_QUARTERS),
    sum(as_grid$TOTAL_GROUP_QUARTERS)
  )
  expect_equal(as.numeric(sf::st_area(groups)), groups$N_CELLS * 1e6)
  expect_true(all(sf::st_is_valid(groups)))
  expect_s3_class(sf::st_geometry(groups), "sfc_MULTIPOLYGON")
  expect_equal(sum(lengths(sf::st_geometry(groups)) > 1L), 1L)
  expect_true(nrow(sf::st_coordinates(groups)) > 0L)
})

test_that("aggregation is opt-in and distinct from the published grid", {
  dir <- grid_cache()
  local_mocked_bindings(tigris_download = grid_fixture(dir))
  for (size in list(NA, TRUE, "5", 0, 1, -2, 2.5, c(2, 5), numeric())) {
    expect_error(census_grid(region = "CN", aggregate = size), "aggregate")
  }
  original <- census_grid(region = "CN")
  expect_s3_class(sf::st_geometry(original), "sfc_POLYGON")
  expect_identical(census_grid(region = "CN", aggregate = NULL), original)
  expect_null(attr(original, "aggregate"))
  two <- census_grid(region = "CN", aggregate = 2L, crs = NULL)
  expect_s3_class(sf::st_geometry(two), "sfc_MULTIPOLYGON")
  expect_identical(unname(lengths(sf::st_geometry(two))), c(1L, 1L))
  expect_identical(
    names(two),
    c("AGG_ID", "N_CELLS", "CENTLAT", "CENTLON", "geometry")
  )
  expect_identical(two$AGG_ID, c("CN_2km_0001_0001", "CN_2km_0001_0002"))
  expect_identical(two$N_CELLS, c(2L, 1L))
  expect_identical(attr(two, "tigris"), "census_grid_aggregate")
  expect_identical(attr(two, "aggregate"), 2L)
  expect_null(attr(two, "release"))
  expect_equal(as.numeric(sf::st_area(two)), c(2e6, 1e6))
  centers <- sf::st_as_sf(
    sf::st_drop_geometry(two),
    coords = c("CENTLON", "CENTLAT"),
    crs = 4269
  )
  expect_equal(
    unname(sf::st_coordinates(sf::st_transform(centers, 5070))),
    cbind(c(1000, 2500), c(500, 500)),
    tolerance = 1e-6
  )
  ten <- census_grid(region = "CN", aggregate = 10)
  expect_identical(ten$N_CELLS, 3L)
  expect_equal(sf::st_crs(ten)$epsg, 4269)
  expect_error(rbind_tigris(original, ten), "same type")
  expect_error(
    rbind_tigris(sf::st_transform(two, 4269), ten),
    "same group size"
  )
  expect_identical(tigris_cache_info()$format, "gpkg")
})

test_that("county, state and spatial filters select identical whole groups", {
  dir <- grid_cache()
  local_mocked_bindings(
    tigris_download = grid_fixture(dir),
    counties = function(...) {
      sf::st_sf(
        GEOID = c("48439", "48113"),
        geometry = c(grid_box(0, 1000), grid_box(1000, 2000))
      )
    }
  )
  get_five <- function(...) {
    census_grid(..., aggregate = 5, address_counts = TRUE, release = "112026")
  }
  tx <- get_five("TX")
  expect_identical(tx$AGG_ID, "CN_5km_0001_0001")
  expect_identical(tx$N_CELLS, 3L)
  expect_identical(tx$TOTAL_HOUSING, 9L)
  expect_identical(tx$TOTAL_GROUP_QUARTERS, 2L)
  expect_equal(tx$AREALAND, 1500023)
  expect_equal(tx$AREAWATER, 500000)
  expect_identical(tx$STATEUSPS_LIST, "OK-TX")
  expect_identical(tx$STATEFP_LIST, "40-48")
  expect_identical(attr(tx, "release"), "112026")
  expect_identical(get_five("OK"), tx)
  expect_identical(get_five("TX", "Tarrant"), tx)
  expect_identical(get_five("TX", "Dallas"), tx)
  expect_identical(get_five("TX", c("Dallas", "Tarrant")), tx)
  third <- grid_box(2100, 2300)
  expect_identical(get_five(region = "CN", filter_by = third), tx)

  # The same 1 km cell must pass both filters, even within one group.
  empty <- get_five("TX", filter_by = third)
  expect_equal(nrow(empty), 0)
  expect_s3_class(sf::st_geometry(empty), "sfc_MULTIPOLYGON")
  expect_identical(names(empty), names(tx))
  expect_equal(sf::st_crs(empty)$epsg, 4269)
  expect_equal(nrow(get_five("TX", "Dallas", filter_by = third)), 0)
  expect_equal(
    nrow(get_five(region = "CN", filter_by = grid_box(4100, 4400))),
    0
  )
  # A touch selects both groups when using filter_by, only one for the county.
  edge <- census_grid(
    region = "CN",
    aggregate = 2,
    filter_by = grid_box(2000, 2100)
  )
  expect_identical(edge$N_CELLS, c(2L, 1L))
  expect_identical(census_grid("TX", "Dallas", aggregate = 2)$N_CELLS, 2L)
  local_mocked_bindings(counties = function(...) {
    sf::st_sf(
      GEOID = "48113",
      geometry = grid_box(1050, 1150)
    )
  })
  expect_identical(
    get_five("TX", "Dallas", filter_by = grid_box(1850, 1950)),
    tx
  )
  bound <- rbind_tigris(tx, tx)
  expect_identical(attr(bound, "aggregate"), 5L)
  expect_identical(attr(bound, "release"), "112026")
  expect_setequal(tigris_cache_info()$format, c("gpkg", "text"))
  expect_equal(nrow(tigris_cache_info()), 2)
})

test_that("aggregation stays aligned across strips", {
  grid_cache()
  dir <- Sys.getenv("TIGRIS_CACHE_DIR")
  dir.create(dir)
  # Two disconnected corners in the first group, then one cell in each
  # adjacent group. Use a nonzero origin and a sample far from row one.
  x <- sf::st_sf(
    GRID_ID = c(
      "CN_0006_0006",
      "CN_0001_0001",
      "CN_0005_0005",
      "CN_0006_0005",
      "CN_0005_0006"
    ),
    CENTLAT = 23,
    CENTLON = -96,
    geometry = c(
      grid_box(5100, 6100, -4100, -3100),
      grid_box(100, 1100, 900, 1900),
      grid_box(4100, 5100, -3100, -2100),
      grid_box(4100, 5100, -4100, -3100),
      grid_box(5100, 6100, -3100, -2100)
    )
  )
  sf::st_write(x, file.path(dir, "conus_2026_grid.gpkg"), quiet = TRUE)
  strips <- grid_strips
  local_mocked_bindings(grid_strips = function(bounds, info, size) {
    strips(bounds, info, size, target = 1L)
  })
  groups <- census_grid(region = "CN", aggregate = 5, crs = NULL)
  expect_identical(
    groups$AGG_ID,
    c(
      "CN_5km_0001_0001",
      "CN_5km_0001_0002",
      "CN_5km_0002_0001",
      "CN_5km_0002_0002"
    )
  )
  expect_identical(groups$N_CELLS, c(2L, 1L, 1L, 1L))
  expect_equal(as.numeric(sf::st_area(groups)), groups$N_CELLS * 1e6)
  expect_true(all(sf::st_is_valid(groups)))
  expect_s3_class(sf::st_geometry(groups), "sfc_MULTIPOLYGON")
  expect_identical(unname(lengths(sf::st_geometry(groups))), c(2L, 1L, 1L, 1L))
  expect_setequal(sf::st_coordinates(groups)[, "L3"], 1:4)
  one <- census_grid(
    region = "CN",
    aggregate = 5,
    crs = NULL,
    filter_by = grid_box(200, 300, 1000, 1100)
  )
  expect_identical(one$AGG_ID, groups$AGG_ID[1])
  expect_equal(as.numeric(sf::st_area(one)), 2e6)
  gap <- grid_box(1200, 1300, 100, 200)
  expect_equal(
    nrow(census_grid(region = "CN", aggregate = 5, filter_by = gap)),
    0
  )
})

test_that("missing values propagate by field and zero counts survive", {
  address <- data.frame(
    TOTAL_HOUSING = c(0L, 0L, NA_integer_, 9L),
    TOTAL_GROUP_QUARTERS = c(NA_integer_, 2L, 0L, 1L),
    AREALAND = c(1, 2, 3, NA),
    AREAWATER = c(0, 0, 1, 2),
    STATEUSPS_LIST = c("AK", "AK", "OK-TX", "OK"),
    STATEFP_LIST = c("02", "02", "40-48", "40")
  )
  x <- grid_group_counts(address, c(1L, 1L, 2L, 2L), c(1L, 3L))
  expect_identical(x$TOTAL_HOUSING, c(0L, NA_integer_))
  expect_identical(x$TOTAL_GROUP_QUARTERS, c(NA_integer_, 1L))
  expect_identical(x$AREALAND, c(3, NA))
  expect_identical(x$AREAWATER, c(0, 3))
  expect_identical(x$STATEFP_LIST, c("02", "40-48"))
})

test_that("a group reads its source files once with caching disabled", {
  dir <- grid_cache()
  download <- grid_fixture(dir)
  files <- character()
  local_mocked_bindings(tigris_download = function(url, path, ...) {
    files <<- c(files, basename(url))
    download(url, path, ...)
  })
  withr::local_options(tigris_use_cache = FALSE)
  x <- census_grid(
    "TX",
    aggregate = 5,
    address_counts = TRUE,
    release = "112026"
  )
  expect_identical(x$TOTAL_HOUSING, 9L)
  expect_length(files, 2)
  expect_false(dir.exists(Sys.getenv("TIGRIS_CACHE_DIR")))
})

test_that("missing group members preserve the cached counts", {
  dir <- grid_cache()
  download <- grid_fixture(dir)
  local_mocked_bindings(tigris_download = download)
  get_tx <- function(...) {
    census_grid(
      "TX",
      aggregate = 5,
      address_counts = TRUE,
      release = "112026",
      ...
    )
  }
  original <- get_tx()
  local_mocked_bindings(tigris_download = function(url, path, ...) {
    if (endsWith(url, ".txt")) {
      # The missing Oklahoma cell belongs to this group, but is outside Texas.
      writeLines(c(grid_lines[1:3], "TOTAL|4|1||||"), path)
    } else {
      download(url, path, ...)
    }
  })
  expect_error(get_tx(refresh = TRUE), "missing requested")
  expect_identical(get_tx(), original)
})

test_that("aggregate reads match before and after Parquet conversion", {
  skip_if_not_installed("arrow", "12.0.0")
  skip_if_not_installed("wk", "0.9.0")
  skip_if_not(
    arrow::arrow_with_parquet() &&
      arrow::arrow_with_dataset() &&
      arrow::codec_is_available("zstd")
  )
  dir <- grid_cache()
  local_mocked_bindings(tigris_download = grid_fixture(dir))
  original <- census_grid(
    region = "CN",
    aggregate = 5,
    address_counts = TRUE,
    release = "112026"
  )
  local_mocked_bindings(tigris_download = function(...) {
    stop("unexpected download")
  })
  withr::local_options(tigris_cache_format = "parquet")
  expect_identical(
    census_grid("TX", aggregate = 5, address_counts = TRUE, release = "112026"),
    original
  )
  expect_identical(
    census_grid(
      region = "CN",
      aggregate = 5,
      address_counts = TRUE,
      release = "112026"
    ),
    original
  )
  expect_setequal(tigris_cache_info()$format, c("gpkg", "parquet"))
  expect_equal(nrow(grid_address_counts(region = "CN", release = "112026")), 3)
})
