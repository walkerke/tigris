# Internal Parquet layout. Store features in source order, as WKB, with
# bounding boxes so spatial queries only decode candidate geometries.
#' Store and verify a complete spatial layer as compressed Parquet
#' @noRd
write_layer_parquet <- function(x, path) {
  geom <- st_geometry(x)
  crs <- st_crs(x)
  data <- st_drop_geometry(x)
  boxes <- as.data.frame(wk::wk_envelope(geom))
  names(boxes) <- paste0(".tigris_", names(boxes))
  if (any(startsWith(names(data), ".tigris_"))) {
    cli_abort("Reserved tigris cache column in source data.")
  }
  data <- cbind(data, boxes)
  data$.tigris_row <- seq_len(nrow(data))
  data$.tigris_wkb <- unclass(st_as_binary(geom))
  table <- arrow::Table$create(data)
  metadata <- list(
    tigris_version = "1",
    tigris_geometry = attr(x, "sf_column"),
    tigris_input = if (is.na(crs)) "" else crs$input,
    tigris_wkt = if (is.na(crs)) "" else crs$wkt
  )
  table <- table$ReplaceSchemaMetadata(c(table$schema$metadata, metadata))
  arrow::write_parquet(table, path, compression = "zstd", chunk_size = 8192L)

  # Check the staged copy before replacing any working cache entry.
  restored <- as.data.frame(arrow::read_parquet(path, mmap = FALSE))
  restored$.tigris_wkb <- as.list(restored$.tigris_wkb)
  if (!identical(data, restored)) {
    cli_abort(
      "Parquet conversion changed the source data. The cache was not updated."
    )
  }
}

#' Read the requested features from a cached Parquet layer
#' @noRd
read_layer_parquet <- function(path, wkt_filter = character()) {
  dataset <- arrow::open_dataset(path, format = "parquet", partitioning = NULL)
  meta <- dataset$schema$metadata
  if (!identical(meta$tigris_version, "1")) {
    cli_abort("Unknown Parquet cache version. Use {.code refresh = TRUE}.")
  }
  crs <- sf::NA_crs_
  if (nzchar(meta$tigris_wkt)) {
    crs <- structure(
      list(input = meta$tigris_input, wkt = meta$tigris_wkt),
      class = "crs"
    )
  }

  if (length(wkt_filter)) {
    # Match GDAL's planar WKT intersection, including edge contacts.
    filter <- st_as_sfc(wkt_filter)
    b <- as.numeric(st_bbox(filter))
    dataset <- dplyr::filter(
      dataset,
      .data$.tigris_xmin <= !!b[3],
      .data$.tigris_xmax >= !!b[1],
      .data$.tigris_ymin <= !!b[4],
      .data$.tigris_ymax >= !!b[2]
    )
  }
  data <- as.data.frame(dplyr::collect(dataset))
  if (is.unsorted(data$.tigris_row)) {
    data <- data[order(data$.tigris_row), ]
  }
  wkb <- structure(as.list(data$.tigris_wkb), class = "WKB")
  data <- data[!startsWith(names(data), ".tigris_")]
  geom <- if (length(wkb)) st_as_sfc(wkb) else st_sfc()
  if (length(wkt_filter) && length(geom)) {
    keep <- lengths(st_intersects(geom, filter)) > 0L
    data <- data[keep, , drop = FALSE]
    geom <- if (any(keep)) geom[keep] else st_sfc()
  }

  # st_read promotes mixed types only among the features actually read.
  if (inherits(geom, "sfc_GEOMETRY") && length(geom)) {
    types <- unique(as.character(st_geometry_type(geom)))
    for (type in c("POLYGON", "LINESTRING", "POINT")) {
      if (setequal(types, c(type, paste0("MULTI", type)))) {
        geom <- st_cast(geom, paste0("MULTI", type))
      }
    }
  }
  if (!length(geom)) {
    attr(geom, "single_type") <- TRUE
  }
  rownames(data) <- NULL
  data[[meta$tigris_geometry]] <- st_set_crs(geom, crs)
  st_as_sf(data, sf_column_name = meta$tigris_geometry)
}
