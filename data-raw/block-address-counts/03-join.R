# Run from the repository root. Use an independent rollup for the comparison.
pkgload::load_all(quiet = TRUE)
options(tigris_use_cache = NULL, tigris_year = 2025, tigris_class = "sf")

ct <- blocks("CT", progress_bar = FALSE)
x <- blocks(
  "CT",
  address_counts = TRUE,
  release = "112026",
  progress_bar = FALSE
)
raw <- block_address_counts("CT", release = "112026")
housing <- tapply(raw$TOTAL_HOUSING_UNITS, raw$GEOID20, sum)
quarters <- tapply(raw$TOTAL_GROUP_QUARTERS, raw$GEOID20, sum)
stopifnot(
  identical(x$GEOID20, ct$GEOID20),
  identical(sf::st_geometry(x), sf::st_geometry(ct)),
  nrow(x) == 49926L,
  !anyDuplicated(x$GEOID20),
  identical(attr(x, "release"), "112026"),
  all(x$TOTAL_HOUSING_UNITS == housing[x$GEOID20]),
  all(x$TOTAL_GROUP_QUARTERS == quarters[x$GEOID20]),
  x$TOTAL_HOUSING_UNITS[x$GEOID20 == "090093431011000"] == 120L
)
# The December 2023 address file omitted one block (not a recorded zero).
prior <- blocks(
  "CT",
  address_counts = TRUE,
  release = "122023",
  progress_bar = FALSE
)
stopifnot(
  identical(prior$GEOID20[is.na(prior$TOTAL_HOUSING_UNITS)], "090010740001012"),
  identical(prior$GEOID20[is.na(prior$TOTAL_GROUP_QUARTERS)], "090010740001012")
)
message("Connecticut polygons, summed counts and missing records passed.")
