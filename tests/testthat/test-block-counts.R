# A Tarrant block split across two current counties and a Dallas block.
block_lines <- c(
  paste(names(block_columns), collapse = "|"),
  "48|439|1141.12|2002A|484391141122002A|895|0",
  "48|121|0203.20|2002B|484391141122002B|2|1",
  "48|113|0001.00|1000|481130001001000|0|0",
  "||||TOTAL|897|1"
)

block_cache <- function() {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_envvar(c(TIGRIS_CACHE_DIR = dir), .local_envir = parent.frame())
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

block_listing <- function(req) {
  links <- switch(
    basename(sub("/$", "", req$url)),
    addcountlisting = c("2020/", "2025/", "2026/"),
    "2025" = paste0(
      "48_Texas_AddressBlockCountList_",
      c("072025", "122025"),
      ".txt"
    ),
    "2026" = c(
      "48_Texas_AddressBlockCountList_072026.txt",
      "48_Texas_AddressBlockCountList_112026.txt",
      "48_Texas_AddressBlockCountList_122026.txt.bak",
      "48_Texas_AddressBlockCountList_122027.txt",
      "48_Texas_AddressBlockCountList_132026.txt",
      "09_Connecticut_AddressBlockCountList_122026.txt"
    ),
    stop("Unexpected URL ", req$url)
  )
  html <- paste0('<a href="', links, '">x</a>', collapse = "\n")
  httr2::response(200, body = charToRaw(html))
}

block_download <- function(url, path, ...) {
  stopifnot(endsWith(url, "/2026/48_Texas_AddressBlockCountList_112026.txt"))
  writeLines(block_lines, path)
}

test_that("block releases use actual state filenames and supported dates", {
  block_cache()
  httr2::local_mocked_responses(block_listing)
  expect_identical(find_block_file("48", NULL, FALSE)$release, "112026")
  expect_identical(find_block_file("48", "122025", FALSE)$release, "122025")
  expect_error(block_address_counts("TX", release = "112025"), "072025.*122025")
  expect_error(block_address_counts("TX", release = "062022"), "unavailable")
  expect_error(block_address_counts("TX", release = "132026"), "MMYYYY")
  expect_error(block_address_counts("TX", release = 112026), "MMYYYY")
  expect_error(block_address_counts("TX", release = NA_character_), "MMYYYY")
  expect_error(block_address_counts(c("TX", "RI")), "state")
  expect_error(block_address_counts("TX", c("Dallas", "zzzz")), "county")
  expect_error(block_address_counts("CT", "Capitol"), "former counties")
  expect_equal(block_counties("09", "Hartford"), "003")
})

test_that("an empty new year does not hide the latest published release", {
  block_cache()
  httr2::local_mocked_responses(function(req) {
    if (endsWith(req$url, "/2027/")) {
      return(httr2::response(200, body = charToRaw('<a href="../">Up</a>')))
    }
    if (endsWith(req$url, "/addcountlisting/")) {
      html <- '<a href="2027/">2027</a><a href="2026/">2026</a>'
      return(httr2::response(200, body = charToRaw(html)))
    }
    block_listing(req)
  })
  local_mocked_bindings(tigris_download = block_download)
  x <- block_address_counts("TX")
  expect_identical(attr(x, "release"), "112026")
  expect_error(block_address_counts("TX", release = "072027"), "072026.*112026")
})

test_that("table keeps suffixes and groups counties by 2020 ID", {
  block_cache()
  httr2::local_mocked_responses(block_listing)
  local_mocked_bindings(tigris_download = block_download)
  withr::local_options(tigris_year = 2020)
  tx <- block_address_counts("TX", "Tarrant")
  expect_s3_class(tx, "tbl_df")
  expect_identical(tx$COUNTY, c("439", "121"))
  expect_identical(tx$BLOCK, c("2002A", "2002B"))
  expect_identical(tx$TRACT, c("1141.12", "0203.20"))
  expect_identical(tx$BLOCK_GEOID, paste0("484391141122002", c("A", "B")))
  expect_identical(tx$GEOID20, rep("484391141122002", 2))
  expect_identical(tx$TOTAL_HOUSING_UNITS, c(895L, 2L))
  expect_identical(tx$TOTAL_GROUP_QUARTERS, c(0L, 1L))
  expect_identical(attr(tx, "release"), "112026")
  expect_identical(tigris_cache_info()$format, "text")

  local_mocked_bindings(
    block_directory = function(...) stop("offline"),
    tigris_download = function(...) stop("download")
  )
  expect_identical(block_address_counts(48, 439, "112026"), tx)
  expect_warning(all_tx <- block_address_counts("TX"), "cached release")
  expect_identical(nrow(all_tx), 3L)
  expect_identical(
    block_address_counts("TX", c("113", "439"), "112026"),
    all_tx
  )
  expect_error(block_address_counts("TX", refresh = TRUE), "offline")
  expect_error(block_address_counts("TX", release = "072026"), "offline")
  expect_error(block_address_counts("RI"), "offline")
})

test_that("the joined result agrees with a 2020 county table", {
  block_cache()
  httr2::local_mocked_responses(block_listing)
  local_mocked_bindings(
    tigris_download = block_download,
    load_tiger = function(...) {
      sf::st_sf(
        GEOID20 = c("481130001001000", "484391141122002"),
        COUNTYFP20 = c("113", "439"),
        geometry = sf::st_sfc(sf::st_point(c(1, 1)), sf::st_point(c(2, 2)))
      )
    }
  )
  raw <- block_address_counts("TX", "Tarrant")
  joined <- blocks("TX", "Tarrant", year = 2020, address_counts = TRUE)
  expect_identical(attr(joined, "release"), attr(raw, "release"))
  expect_identical(joined$GEOID20, unique(raw$GEOID20))
  expect_identical(joined$TOTAL_HOUSING_UNITS, sum(raw$TOTAL_HOUSING_UNITS))
  expect_identical(joined$TOTAL_GROUP_QUARTERS, sum(raw$TOTAL_GROUP_QUARTERS))
})

test_that("a failed refresh preserves the previously verified state table", {
  dir <- block_cache()
  httr2::local_mocked_responses(block_listing)
  local_mocked_bindings(tigris_download = block_download)
  original <- block_address_counts("TX")
  local_mocked_bindings(tigris_download = function(url, path, ...) {
    writeLines(block_lines[-3], path)
  })
  expect_error(block_address_counts("TX", "Tarrant", refresh = TRUE), "TOTAL")
  expect_identical(block_address_counts("TX"), original)
  expect_length(list.dirs(dir, recursive = FALSE), 0L)
})

test_that("block address validation includes headers, IDs, counts and totals", {
  path <- withr::local_tempfile()
  read <- function(lines) {
    writeLines(lines, path)
    read_block_counts(path, "48")
  }
  old <- block_lines
  old[1] <- sub(
    "TOTAL_GROUP_QUARTERS",
    "TOTAL GROUP QUARTERS",
    sub("TOTAL_HOUSING_UNITS", "TOTAL HOUSING UNITS", old[1])
  )
  expect_identical(read(old), read(block_lines))
  expect_error(read(sub("TRACT", "AREA", block_lines)), "column names")
  expect_error(read(block_lines[-5]), "TOTAL")
  expect_error(read(gsub("002B", "002A", block_lines)), "Duplicate")
  expect_error(read(gsub("002B", "002_", block_lines)), "BLOCK_GEOID")
  expect_error(read(sub("^48", "44", block_lines)), "state")
  expect_error(read(sub("897", "898", block_lines)), "TOTAL")
  expect_error(read(sub("895", "-1", block_lines)), "TOTAL")
  expect_warning(x <- read(sub("895", "", block_lines)), "NA")
  expect_true(is.na(x$TOTAL_HOUSING_UNITS[1]))
})

test_that("a cached text file converts in full, even on a county request", {
  skip_if_not_installed("arrow", "12.0.0")
  skip_if_not_installed("wk", "0.9.0")
  skip_if_not(
    arrow::arrow_with_parquet() &&
      arrow::arrow_with_dataset() &&
      arrow::codec_is_available("zstd")
  )
  block_cache()
  httr2::local_mocked_responses(block_listing)
  local_mocked_bindings(tigris_download = block_download)
  x <- block_address_counts("TX")
  local_mocked_bindings(tigris_download = function(...) stop("download"))
  withr::local_options(tigris_cache_format = "parquet")
  expect_equal(nrow(block_address_counts("TX", "439", "112026")), 2L)
  expect_identical(tigris_cache_info()$format, "parquet")
  expect_identical(block_address_counts("TX", release = "112026"), x)
})

test_that("bypassing caching looks up and downloads on each call", {
  block_cache()
  withr::local_options(tigris_use_cache = FALSE)
  reads <- 0L
  paths <- character()
  httr2::local_mocked_responses(function(req) {
    reads <<- reads + 1L
    block_listing(req)
  })
  local_mocked_bindings(tigris_download = function(url, path, ...) {
    paths <<- c(paths, path)
    block_download(url, path)
  })
  expect_identical(block_address_counts("TX"), block_address_counts("TX"))
  expect_length(paths, 2L)
  expect_false(any(dir.exists(dirname(paths))))
  expect_equal(reads, 4L)
})

test_that("American Samoa block addresses match the published totals", {
  skip_on_cran()
  block_cache()
  x <- block_address_counts("AS", release = "112026", progress_bar = FALSE)
  expect_equal(nrow(x), 565L)
  expect_equal(sum(x$TOTAL_HOUSING_UNITS), 11675)
  expect_equal(sum(x$TOTAL_GROUP_QUARTERS), 45)
})
