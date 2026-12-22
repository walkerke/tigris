# Keep shapes in a different order from the address file and include a
# block without a corresponding address record.
join_polygons <- function() {
  sf::st_sf(
    GEOID20 = c("481130001001000", "484391141122004", "484391141122002"),
    COUNTYFP20 = c("113", "439", "439"),
    HOUSING20 = c(0L, 15L, 730L),
    POP20 = c(0L, 50L, 2100L),
    geometry = sf::st_sfc(
      lapply(1:3, function(i) sf::st_point(c(i, i))),
      crs = 4269
    )
  )
}

join_addresses <- function() {
  data <- dplyr::tibble(
    GEOID20 = c("484391141122002", "484391141122002", "481130001001000"),
    TOTAL_HOUSING_UNITS = c(895L, 2L, 0L),
    TOTAL_GROUP_QUARTERS = c(0L, 1L, 0L)
  )
  attr(data, "release") <- "112026"
  data
}

test_that("invalid block join arguments fail before downloading", {
  local_mocked_bindings(
    load_tiger = function(...) stop("unexpected geometry download"),
    block_counts = function(...) stop("unexpected table download")
  )
  expect_error(blocks("RI", year = 2019, address_counts = TRUE), "2020")
  expect_error(blocks("RI", year = 2000, address_counts = TRUE), "2020")
  expect_error(blocks("RI", release = "112026"), "address_counts = TRUE")
  expect_error(blocks("RI", address_counts = 1), "TRUE or FALSE")
  expect_error(blocks("RI", address_counts = NA), "TRUE or FALSE")
  expect_error(
    blocks("CT", "Capitol", address_counts = TRUE),
    "former counties"
  )
  expect_error(blocks("CT", "110", year = 2025), "former counties")
})

test_that("a joined layer preserves geometry, native attributes and order", {
  x <- join_polygons()
  local_mocked_bindings(
    load_tiger = function(url, ...) {
      expect_match(url, "tl_2020_48_tabblock20")
      x
    },
    block_counts = function(state, county, release, download) {
      expect_identical(state, "48")
      expect_null(county)
      expect_identical(release, "112026")
      expect_identical(download, list(refresh = TRUE, progress_bar = FALSE))
      join_addresses()
    }
  )
  plain <- blocks("TX", NULL, 2020)
  expect_null(attr(plain, "release"))
  expect_identical(names(plain), names(x))
  joined <- blocks(
    "TX",
    year = 2020,
    address_counts = TRUE,
    release = "112026",
    refresh = TRUE,
    progress_bar = FALSE
  )
  expect_identical(attr(joined, "release"), "112026")
  expect_identical(attr(joined, "tigris"), "block")
  expect_s3_class(joined, "sf")
  for (field in names(x)) {
    expect_identical(joined[[field]], x[[field]])
  }
  expect_identical(joined$TOTAL_HOUSING_UNITS, c(0L, NA_integer_, 897L))
  expect_identical(joined$TOTAL_GROUP_QUARTERS, c(0L, NA_integer_, 1L))
})

test_that("a county request selects every piece before summing", {
  local_mocked_bindings(
    load_tiger = function(...) join_polygons()[c("GEOID20", "COUNTYFP20")],
    block_counts = function(state, county, release, download) {
      expect_identical(county, "439")
      expect_null(release)
      join_addresses()[1:2, ]
    }
  )
  x <- blocks("TX", "Tarrant", year = 2021, address_counts = TRUE)
  expect_equal(nrow(x), 2)
  expect_identical(x$TOTAL_HOUSING_UNITS, c(NA_integer_, 897L))
  expect_false("HOUSING20" %in% names(x))
  expect_false("POP20" %in% names(x))
})

test_that("lost address counts warn unless a spatial filter was supplied", {
  local_mocked_bindings(
    load_tiger = function(...) join_polygons()[1, ],
    block_counts = function(...) join_addresses()
  )
  expect_warning(
    x <- blocks("TX", address_counts = TRUE),
    "897 housing units and 1 group quarters",
    class = "tigris_unmatched_block_counts"
  )
  expect_no_warning(
    y <- blocks("TX", address_counts = TRUE, filter_by = c(0, 0, 1, 1))
  )
  expect_identical(x, y)
  z <- join_block_counts(
    join_polygons()[0, ],
    join_addresses(),
    filtered = TRUE
  )
  expect_equal(nrow(z), 0)
  expect_identical(z$TOTAL_HOUSING_UNITS, integer())
})

test_that("only known zeros can be omitted without warning", {
  # The unmatched Dallas record has zero counts in both fields.
  polygons <- join_polygons()[-1, ]
  data <- join_addresses()
  expect_no_warning(x <- join_block_counts(polygons, data))
  expect_identical(x$TOTAL_HOUSING_UNITS, c(NA_integer_, 897L))
  expect_identical(x$TOTAL_GROUP_QUARTERS, c(NA_integer_, 1L))

  for (field in c("TOTAL_HOUSING_UNITS", "TOTAL_GROUP_QUARTERS")) {
    for (value in c(1L, NA_integer_)) {
      changed <- data
      changed[[field]][3] <- value
      expect_warning(
        join_block_counts(polygons, changed),
        class = "tigris_unmatched_block_counts"
      )
    }
  }
})

test_that("partial counts propagate by field and duplicate polygons fail", {
  data <- join_addresses()
  data$TOTAL_HOUSING_UNITS[2] <- NA_integer_
  x <- join_block_counts(join_polygons(), data)
  expect_identical(x$TOTAL_HOUSING_UNITS, c(0L, NA_integer_, NA_integer_))
  expect_identical(x$TOTAL_GROUP_QUARTERS, c(0L, NA_integer_, 1L))
  expect_error(join_block_counts(join_polygons()[c(1, 1), ], data), "GEOID20")
  expect_error(join_block_counts(join_polygons()["POP20"], data), "GEOID20")
  empty <- join_block_counts(join_polygons(), data[0, ])
  expect_identical(empty$TOTAL_HOUSING_UNITS, rep(NA_integer_, 3))
})
