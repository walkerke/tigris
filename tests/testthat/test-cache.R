# Each test owns its downloads and its cache. No Census requests.
cache_fixture <- function() {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_envvar(c(TIGRIS_CACHE_DIR = dir), .local_envir = parent.frame())
  withr::local_options(
    list(
      tigris_use_cache = TRUE,
      tigris_cache_format = "shapefile",
      tigris_refresh = FALSE
    ),
    .local_envir = parent.frame()
  )
  dir
}

cache_zip <- function(dir, layer, rows = 1:10) {
  src <- tempfile(tmpdir = dir)
  dir.create(src)
  x <- sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
  x <- sf::st_transform(x[rows, ], 4269)
  x$STATEFP10 <- "37"
  x$COUNTYFP10 <- sprintf("%03d", rows)
  x$LABEL <- rep(c("Café", NA_character_), length.out = nrow(x))
  sf::st_write(
    x,
    file.path(src, paste0(layer, ".shp")),
    quiet = TRUE,
    layer_options = "ENCODING=UTF-8"
  )
  zip <- tempfile(tmpdir = dir, fileext = ".zip")
  zip::zipr(zip, list.files(src, full.names = TRUE))
  zip
}

cache_download <- function(zip) {
  force(zip)
  function(url, path, validate, ...) {
    stopifnot(file.copy(zip, path, overwrite = TRUE), validate(path))
    invisible(path)
  }
}

skip_without_parquet <- function() {
  skip_if_not_installed("arrow", "12.0.0")
  skip_if_not_installed("wk", "0.9.0")
  skip_if_not(
    arrow::arrow_with_parquet() &&
      arrow::arrow_with_dataset() &&
      arrow::codec_is_available("zstd")
  )
}

test_that("default reuse is scoped to the session and FALSE bypasses it", {
  dir <- cache_fixture()
  withr::local_options(tigris_use_cache = NULL)
  url <- "https://www2.census.gov/tl_2025_sessiontest.zip"
  layer <- "tl_2025_sessiontest"
  withr::defer(tigris_cache_clear(layer, scope = "session", dry_run = FALSE))
  count <- 0
  download <- cache_download(cache_zip(dir, layer))
  local_mocked_bindings(tigris_download = function(...) {
    count <<- count + 1L
    download(...)
  })
  first <- load_tiger(url, filter_by = c(-82, 36, -81.4, 36.6))
  all <- load_tiger(url)
  expect_lt(nrow(first), nrow(all))
  expect_equal(nrow(all), 10)
  expect_equal(count, 1)
  expect_true(layer %in% tigris_cache_info("session")$layer)
  empty <- tigris_cache_info("persistent")
  expect_s3_class(empty, "tbl_df")
  expect_equal(nrow(empty), 0)
  expect_identical(load_tiger(url, refresh = TRUE), all)
  expect_equal(count, 2)
  withr::local_options(tigris_use_cache = FALSE)
  expect_identical(load_tiger(url), all)
  expect_identical(load_tiger(url), all)
  expect_equal(count, 4)
})

test_that("inventory and selective removal respect unowned and legacy files", {
  dir <- cache_fixture()
  file.create(file.path(
    dir,
    c("layer.notes", "other.shp", "other.dbf", "other.shx")
  ))
  local_mocked_bindings(
    tigris_download = cache_download(cache_zip(dir, "layer"))
  )
  url <- "https://www2.census.gov/layer_shp.zip"
  first <- load_tiger(url, keep_zipped_shapefile = TRUE)
  info <- tigris_cache_info()
  expect_s3_class(info, "tbl_df")
  expect_setequal(info$layer, c("layer", "other"))
  expect_equal(info$layer[info$managed], "layer")
  expect_true(file.exists(file.path(dir, "layer_shp.zip")))
  expect_true(all(info$bytes >= 0))
  preview <- tigris_cache_clear()
  expect_s3_class(preview, "tbl_df")
  expect_equal(preview$layer, "layer")
  expect_equal(nrow(tigris_cache_clear("../layer", dry_run = FALSE)), 0)
  expect_identical(load_tiger(url), first)
  removed <- tigris_cache_clear("layer", dry_run = FALSE)
  expect_identical(removed, preview)
  expect_setequal(
    list.files(dir, pattern = "^layer|^other"),
    c("layer.notes", "other.shp", "other.dbf", "other.shx")
  )
})

test_that("Parquet reuses layers for filtered and historical data", {
  skip_without_parquet()
  dir <- cache_fixture()
  local_mocked_bindings(
    tigris_download = cache_download(cache_zip(dir, "layer"))
  )
  url <- "https://www2.census.gov/layer.zip"
  inputs <- list(c(-82, 36, -81.4, 36.6), NULL, c(0, 0, 1, 1))
  native <- lapply(inputs, function(x) {
    load_tiger(url, filter_by = x, tigris_type = "tract")
  })
  expect_gt(nrow(native[[1]]), 0)
  expect_lt(nrow(native[[1]]), nrow(native[[2]]))
  expect_equal(nrow(native[[3]]), 0)
  expect_equal(native[[2]]$COUNTYFP, sprintf("%03d", 1:10))
  withr::local_options(tigris_cache_format = "parquet")
  expect_identical(
    load_tiger(
      url,
      filter_by = inputs[[1]],
      refresh = TRUE,
      tigris_type = "tract"
    ),
    native[[1]]
  )
  expect_equal(tigris_cache_info()$format, "parquet")
  expect_false(file.exists(file.path(dir, "layer.shp")))
  local_mocked_bindings(tigris_download = function(...) {
    stop("unexpected download")
  })
  for (i in seq_along(inputs)) {
    expect_identical(
      load_tiger(url, filter_by = inputs[[i]], tigris_type = "tract"),
      native[[i]]
    )
  }
  expect_error(load_tiger(url, refresh = TRUE), "unexpected download")
  expect_identical(load_tiger(url, tigris_type = "tract"), native[[2]])
  expect_length(list.files(dir, "^staging-"), 0)
})

test_that("failed conversion keeps the previous layer and retained ZIP", {
  skip_without_parquet()
  dir <- cache_fixture()
  local_mocked_bindings(
    tigris_download = cache_download(cache_zip(dir, "layer"))
  )
  url <- "https://www2.census.gov/layer.zip"
  old <- load_tiger(url, keep_zipped_shapefile = TRUE)
  zip <- file.path(dir, "layer.zip")
  original <- readBin(zip, "raw", file.size(zip))
  withr::local_options(tigris_cache_format = "parquet")
  local_mocked_bindings(
    tigris_download = cache_download(cache_zip(dir, "layer", 11:20)),
    write_layer_parquet = function(...) stop("conversion failed")
  )
  expect_error(load_tiger(url, refresh = TRUE), "conversion failed")
  expect_identical(load_tiger(url), old)
  expect_identical(readBin(zip, "raw", file.size(zip)), original)
  expect_length(list.files(dir, "^staging-"), 0)
})

test_that("national text downloads are cached before state selection", {
  dir <- cache_fixture()
  n <- 0L
  local_mocked_bindings(tigris_download = function(url, path, ...) {
    n <<- n + 1L
    writeLines(
      c(
        "STATEFP,STNAME,POPULATION,LATITUDE,LONGITUDE",
        "01,Alabama,1,32,-86",
        "02,Alaska,2,65,-150"
      ),
      path
    )
  })
  al <- population_centers("state", "AL")
  ak <- population_centers("state", "AK")
  expect_equal(ak$STATEFP, "02")
  expect_equal(al$STATEFP, "01")
  expect_equal(n, 1)
  expect_equal(tigris_cache_info()$format, "text")
  if (
    requireNamespace("arrow", quietly = TRUE) &&
      requireNamespace("wk", quietly = TRUE) &&
      arrow::arrow_with_parquet() &&
      arrow::arrow_with_dataset() &&
      arrow::codec_is_available("zstd")
  ) {
    withr::local_options(tigris_cache_format = "parquet")
    expect_identical(population_centers("state", "AL", refresh = TRUE), al)
    expect_identical(population_centers("state", "AK"), ak)
    expect_equal(n, 2)
    expect_equal(tigris_cache_info()$format, "parquet")
  }
})

test_that("Parquet filtering preserves boundaries and touches", {
  skip_without_parquet()
  # The first point is in the hole, the second is on its edge.
  points <- sf::st_as_sf(
    data.frame(id = 1:4, lon = c(2, 1, 0.5, 8), lat = 2),
    coords = c("lon", "lat"),
    crs = 4269
  )
  path <- withr::local_tempfile(fileext = ".parquet")
  write_layer_parquet(points, path)
  filter <- "POLYGON ((0 0,4 0,4 4,0 4,0 0),(1 1,1 3,3 3,3 1,1 1))"
  out <- read_layer_parquet(path, filter)
  expect_identical(out$id, 2:3)
  expect_equal(sf::st_crs(out), sf::st_crs(points))
  expect_equal(nrow(read_layer_parquet(path, "POINT (2 1.5)")), 0)
})

test_that("refresh removes stale entries after a format change", {
  skip_without_parquet()
  dir <- cache_fixture()
  url <- "https://www2.census.gov/layer.zip"
  local_mocked_bindings(
    tigris_download = cache_download(cache_zip(dir, "layer"))
  )
  old <- load_tiger(url)
  withr::local_options(tigris_cache_format = "parquet", tigris_refresh = TRUE)
  local_mocked_bindings(
    tigris_download = cache_download(cache_zip(dir, "layer", 11:15))
  )
  expect_identical(load_tiger(url, refresh = FALSE), old)
  fresh <- load_tiger(url)
  expect_equal(nrow(fresh), 5L)
  expect_false(file.exists(file.path(dir, "layer.shp")))
  withr::local_options(
    tigris_cache_format = "shapefile",
    tigris_refresh = FALSE
  )
  expect_identical(load_tiger(url), fresh)
  expect_false(file.exists(file.path(dir, "layer.tigris.parquet")))
  expect_equal(tigris_cache_info()$format, "shapefile")
})

test_that("invalid cache settings fail before download", {
  cache_fixture()
  local_mocked_bindings(tigris_download = function(...) {
    stop("unexpected download")
  })
  withr::local_options(tigris_cache_format = "invalid")
  expect_error(
    load_tiger("https://www2.census.gov/layer.zip"),
    "tigris_cache_format"
  )
  withr::local_options(tigris_use_cache = NA)
  expect_error(
    load_tiger("https://www2.census.gov/layer.zip"),
    "tigris_use_cache"
  )
})

test_that("clearing removes only the requested layer's managed files", {
  dir <- cache_fixture()
  file.create(file.path(
    dir,
    c("one.shp", "one.memo.shp", "two.shp", "keep.txt")
  ))
  writeLines(
    c(
      "tigris cache 1",
      "one.shp",
      "one.memo.shp",
      "two.shp",
      "keep.txt",
      "../outside.txt"
    ),
    file.path(dir, "one.tigris")
  )
  writeLines(c("unrelated file", "two.shp"), file.path(dir, "two.tigris"))
  expect_equal(tigris_cache_clear()$layer, "one")
  tigris_cache_clear(dry_run = FALSE)
  expect_setequal(
    list.files(dir),
    c("one.memo.shp", "two.shp", "two.tigris", "keep.txt")
  )
})

test_that("legacy true and false values still select the cache scope", {
  for (value in list(1, "TRUE", TRUE)) {
    withr::with_options(
      list(tigris_use_cache = value),
      expect_equal(cache_scope(), "persistent")
    )
  }
  for (value in list(0, "FALSE", FALSE)) {
    withr::with_options(
      list(tigris_use_cache = value),
      expect_equal(cache_scope(), "none")
    )
  }
})
