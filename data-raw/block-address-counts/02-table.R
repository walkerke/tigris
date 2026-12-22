# Run from the repository root. This downloads address tables only.
pkgload::load_all(quiet = TRUE)
options(tigris_use_cache = NULL)

tx <- block_address_counts("TX", "Tarrant", release = "112026")
stopifnot(
  inherits(tx, "tbl_df"),
  nrow(tx) == 32220L,
  length(unique(tx$GEOID20)) == 31925L,
  sum(tx$TOTAL_HOUSING_UNITS) == 896749L,
  sum(tx$TOTAL_GROUP_QUARTERS) == 586L,
  sum(tx$COUNTY == "121") == 2L,
  all(startsWith(tx$GEOID20, "48439")),
  identical(attr(tx, "release"), "112026")
)

ct <- block_address_counts("CT", release = "122025")
hartford <- block_address_counts("CT", "Hartford", release = "122025")
stopifnot(
  identical(names(tx), names(ct)),
  length(unique(ct$GEOID20)) == 49926L,
  length(unique(hartford$GEOID20)) == 10938L,
  all(startsWith(hartford$GEOID20, "09003")),
  !any(hartford$COUNTY == "003")
)
message("Tarrant totals and Connecticut county assignments passed.")
