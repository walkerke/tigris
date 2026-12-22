# Run from the repository root with Rscript.
pkgload::load_all(quiet = TRUE)
options(tigris_use_cache = NULL, tigris_year = NULL)

# Use Census's small American Samoa release to exercise both argument names.
grid <- function(...) {
  census_grid("AS", ..., release = "112026", progress_bar = FALSE)
}

current <- grid(address_counts = TRUE)
warnings <- character()
previous <- withCallingHandlers(
  grid(counts = TRUE),
  tigris_counts_deprecated = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  }
)
stopifnot(
  identical(current, previous),
  length(warnings) == 1L,
  grepl("address_counts", warnings),
  nrow(current) == 1700L,
  sum(current$TOTAL_HOUSING) == 11675L,
  !("TOTAL_HOUSING" %in% names(grid()))
)
message("Both argument names return identical cells and counts.")
