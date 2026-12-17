# The absence of an option is different from an explicit request to bypass
# the cache. Never use the persistent directory without an explicit opt-in.
#' Choose session storage, persistent storage or a cache bypass
#' @noRd
cache_scope <- function() {
  use <- getOption("tigris_use_cache")
  if (is.null(use)) {
    return("session")
  }
  # Keep accepting values understood by the original if (use_cache).
  if (length(use) != 1L || !is.atomic(use) || is.na(as.logical(use))) {
    cli_abort("{.arg tigris_use_cache} must be TRUE or FALSE.")
  }
  if (as.logical(use)) "persistent" else "none"
}

#' Locate the directory for a cache scope
#' @noRd
cache_path <- function(scope, create = TRUE) {
  if (scope == "persistent") {
    return(get_tigris_cache_dir(create))
  }
  path <- file.path(tempdir(), paste0("tigris-", Sys.getpid()))
  if (create && !dir.exists(path)) {
    dir.create(path)
  }
  path
}

#' Check support for the requested cache format
#' @noRd
cache_format <- function() {
  storage <- getOption("tigris_cache_format", "shapefile")
  if (identical(storage, "shapefile")) {
    return(storage)
  }
  if (!identical(storage, "parquet")) {
    cli_abort('{.arg tigris_cache_format} must be "shapefile" or "parquet".')
  }
  if (
    !requireNamespace("arrow", quietly = TRUE) ||
      !requireNamespace("wk", quietly = TRUE) ||
      utils::packageVersion("arrow") < "12.0.0" ||
      utils::packageVersion("wk") < "0.9.0" ||
      !arrow::arrow_with_parquet() ||
      !arrow::arrow_with_dataset() ||
      !arrow::codec_is_available("zstd")
  ) {
    cli_abort(c(
      "Parquet caching needs {.pkg wk} 0.9.0+ and {.pkg arrow} 12+.",
      "i" = "Arrow must support Dataset, Parquet and Zstandard.",
      "i" = 'Reset with {.code options(tigris_cache_format = "shapefile")}.'
    ))
  }
  storage
}

# Only files recorded when publishing a layer can be cleared. Keep old
# flat shapefile caches readable without claiming ownership of their files.
#' Match only recognized data files for one exact layer name
#' @noRd
layer_files <- function(dir, layer, files = list.files(dir)) {
  files <- files[startsWith(files, paste0(layer, "."))]
  suffix <- tolower(substring(files, nchar(layer) + 2L))
  allowed <- c(
    "shp",
    "shx",
    "dbf",
    "prj",
    "cpg",
    "qix",
    "sbn",
    "sbx",
    "gpkg",
    "txt",
    "tigris.parquet"
  )
  metadata <- grepl("^shp([.][[:alnum:]]+)*[.]xml$", suffix)
  files[suffix %in% allowed | metadata]
}

#' Record which files tigris is responsible for managing
#' @noRd
record_layer <- function(dir, layer, zip = NULL) {
  files <- layer_files(dir, layer)
  if (!is.null(zip)) {
    name <- basename(zip)
    if (!file.rename(zip, file.path(dir, name))) {
      cli_abort("Unable to retain {.file {name}}.")
    }
    files <- c(files, name)
  }
  writeLines(
    c("tigris cache 1", files),
    file.path(dir, paste0(layer, ".tigris"))
  )
}

#' Check an inventory against allowed filenames and files on disk
#' @noRd
managed_files <- function(dir, layer, files = list.files(dir)) {
  marker <- paste0(layer, ".tigris")
  path <- file.path(dir, marker)
  if (!file.exists(path) || dir.exists(path)) {
    return(character())
  }
  listed <- readLines(path, warn = FALSE)
  if (!identical(listed[1], "tigris cache 1")) {
    return(character())
  }
  allowed <- c(
    layer_files(dir, layer, files),
    paste0(layer, c(".zip", "_shp.zip"))
  )
  files <- unique(c(marker, intersect(listed, allowed)))
  files[file.exists(file.path(dir, files))]
}

#' Choose which cache to inspect or clear
#' @noRd
inventory_scope <- function(scope) {
  if (is.null(scope)) {
    return(if (cache_scope() == "persistent") "persistent" else "session")
  }
  match.arg(scope, c("session", "persistent"))
}

#' Identify the storage format from the data files in a cache entry
#' @noRd
cache_file_format <- function(paths) {
  if (any(endsWith(paths, ".parquet"))) {
    return("parquet")
  }
  if (any(endsWith(paths, ".gpkg"))) {
    return("gpkg")
  }
  if (any(endsWith(paths, ".shp"))) {
    return("shapefile")
  }
  "text"
}

#' Inspect and clear downloaded Census layers
#'
#' The default cache lasts for this R session. Use
#' `options(tigris_use_cache = TRUE)` to reuse downloads across sessions or
#' `options(tigris_use_cache = FALSE)` to bypass caching.
#' `options(tigris_cache_format = "parquet")` requests compressed Parquet
#' storage and requires the optional packages arrow and wk. The default is
#' `"shapefile"`. Cached address and population center text files are
#' converted on the next read. Use `refresh = TRUE` to replace an existing
#' shapefile with a different format. Grid polygons always use the original
#' Census GeoPackage.
#'
#' @param scope Which cache to inspect, `"session"` or `"persistent"`.
#'   Defaults to the persistent cache if
#'   enabled, otherwise the session cache.
#' @param layer Optional character vector of exact layer names from
#'   `tigris_cache_info()`. Defaults to all managed layers in the
#'   selected cache.
#' @param dry_run If TRUE, preview what would be removed. Set to FALSE to
#'   remove the selected files. Older caches without a tigris file inventory
#'   are listed as unmanaged and are left alone.
#' @return A tibble of layer names, storage formats, sizes in bytes,
#'   modification times and management status. Clearing returns the affected
#'   entries invisibly when `dry_run = FALSE`.
#' @examples
#' tigris_cache_info()
#' tigris_cache_clear(scope = "session") # preview only
#' @export
tigris_cache_info <- function(scope = NULL) {
  scope <- inventory_scope(scope)
  dir <- cache_path(scope, create = FALSE)
  files <- list.files(dir)
  index <- grep("^[[:alnum:]_-]+[.](shp|tigris)$", files, value = TRUE)
  layers <- unique(sub("[.][^.]+$", "", index))
  by_layer <- split(files, sub("[.].*$", "", files))
  entries <- lapply(layers, function(layer) {
    paths <- managed_files(dir, layer, by_layer[[layer]])
    managed <- length(paths) > 0L
    if (!managed) {
      paths <- layer_files(dir, layer, by_layer[[layer]])
      if (!paste0(layer, ".shp") %in% paths) {
        return(NULL)
      }
    }
    info <- file.info(file.path(dir, paths))
    data.frame(
      layer = layer,
      format = cache_file_format(paths),
      bytes = sum(info$size),
      modified = max(info$mtime),
      managed = managed
    )
  })
  entries <- Filter(Negate(is.null), entries)
  if (length(entries)) {
    return(dplyr::as_tibble(do.call(rbind, entries)))
  }
  dplyr::tibble(
    layer = character(),
    format = character(),
    bytes = numeric(),
    modified = as.POSIXct(character()),
    managed = logical()
  )
}

#' @rdname tigris_cache_info
#' @export
tigris_cache_clear <- function(layer = NULL, scope = NULL, dry_run = TRUE) {
  scope <- inventory_scope(scope)
  entries <- tigris_cache_info(scope)
  entries <- entries[entries$managed, ]
  if (!is.null(layer)) {
    entries <- entries[entries$layer %in% layer, ]
  }
  if (!isFALSE(dry_run)) {
    return(entries)
  }
  dir <- cache_path(scope, create = FALSE)
  if (!nrow(entries)) {
    return(invisible(entries))
  }
  files <- list.files(dir)
  for (name in entries$layer) {
    paths <- file.path(dir, rev(managed_files(dir, name, files)))
    if (unlink(paths, expand = FALSE) != 0L) {
      cli_abort("Unable to remove all cached files for {.val {name}}.")
    }
  }
  invisible(entries)
}

#' Find a cached table or stage a new download for validation
#' @noRd
table_source <- function(url, layer, download) {
  scope <- cache_scope()
  dir <- if (scope == "none") tempdir() else cache_path(scope)
  parquet <- scope != "none" && cache_format() == "parquet"
  text <- paste0(layer, ".txt")
  path <- file.path(dir, text)
  out <- file.path(dir, paste0(layer, ".tigris.parquet"))

  if (scope != "none" && !download$refresh) {
    if (parquet && file.exists(out)) {
      return(list(path = out, stage = character()))
    }
    if (file.exists(path) && !parquet) {
      return(list(path = path, stage = character()))
    }
  }

  # When switching to Parquet, convert existing text locally. Only the
  # staged files may be replaced until the new table has been checked.
  stage <- tempfile("staging-", tmpdir = dir)
  dir.create(stage)
  on.exit(unlink(stage, recursive = TRUE))
  if (!parquet || download$refresh || !file.exists(path)) {
    path <- file.path(stage, text)
    tigris_download(url, path, progress = download$progress_bar)
  }
  on.exit(NULL)
  list(
    path = path,
    stage = stage,
    layer = layer,
    dir = if (scope == "none") NULL else dir,
    convert = parquet
  )
}

#' Write and verify a complete Parquet table before publication
#' @noRd
stage_table_parquet <- function(source, data) {
  out <- file.path(source$stage, paste0(source$layer, ".tigris.parquet"))
  data <- as.data.frame(data)
  arrow::write_parquet(data, out, compression = "zstd")
  restored <- as.data.frame(arrow::read_parquet(out, mmap = FALSE))
  if (!identical(data, restored)) {
    cli_abort("Parquet conversion changed the data. The cache was not updated.")
  }
  unlink(file.path(source$stage, basename(source$path)))
  out
}

#' Publish a validated table, checking the complete Parquet copy if requested
#' @noRd
publish_table <- function(source, data) {
  if (is.null(source$dir)) {
    return(invisible(NULL))
  }
  if (source$convert) {
    stage_table_parquet(source, data)
  }
  publish_staged_table(source)
}

#' Replace a table only after all requested rows have been verified
#' @noRd
publish_staged_table <- function(source) {
  if (!is.null(source$dir)) {
    record_layer(source$stage, source$layer)
    publish_cache(source$stage, source$layer, source$dir)
  }
}
