# Run from the repository root, with optional layer names as arguments.
# The persistent cache is read-only here. Only tempdir() receives Parquet files.
pkgload::load_all(quiet = TRUE)
dir <- get_tigris_cache_dir(create = FALSE)
layers <- commandArgs(trailingOnly = TRUE)
if (!length(layers)) {
  layers <- c(
    "tl_2025_56_tabblock20",
    "tl_2025_56_bg",
    "tl_2025_48301_roads",
    "tl_2025_us_state",
    "cb_2025_us_county_500k"
  )
}
elapsed <- function(expr) unname(system.time(expr)["elapsed"])
benchmark <- function(layer) {
  if (!file.exists(file.path(dir, paste0(layer, ".shp")))) {
    stop("Missing ", layer)
  }
  out <- tempfile(fileext = ".parquet")
  on.exit(unlink(out))
  src <- sf::st_read(dir, layer = layer, quiet = TRUE, promote_to_multi = FALSE)
  bytes <- sum(file.size(file.path(dir, layer_files(dir, layer))))
  write <- elapsed(write_layer_parquet(src, out))
  bbox <- sf::st_bbox(src[1, ])
  rm(src)
  for (filter in list(character(), input_to_wkt(bbox), "POINT (0 0)")) {
    native <- elapsed(a <- tiger_read(dir, layer, filter))
    parquet <- elapsed(
      b <- finish_tiger(read_layer_parquet(out, filter), NULL, "sf")
    )
    if (!identical(a, b)) {
      print(head(all.equal(a, b), 5))
      stop(layer, " differs for ", filter)
    }
    cat(sprintf(
      "%s %d rows, native %.3fs / Parquet %.3fs\n",
      layer,
      nrow(a),
      native,
      parquet
    ))
    rm(a, b)
  }
  cat(sprintf(
    "Storage %.2f -> %.2f MiB, write and validate %.3fs\n",
    bytes / 2^20,
    file.size(out) / 2^20,
    write
  ))
}
for (layer in layers) {
  benchmark(layer)
}
