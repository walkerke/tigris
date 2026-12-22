#' Resolve the shared download arguments for Census address files
#' @noRd
address_download_options <- function(
  refresh = getOption("tigris_refresh", FALSE),
  progress_bar = TRUE
) {
  list(refresh = refresh, progress_bar = progress_bar)
}

#' Compare MMYYYY releases by year first
#' @noRd
latest_release <- function(releases) {
  dates <- paste0(substr(releases, 3, 6), substr(releases, 1, 2))
  releases[which.max(as.integer(dates))]
}

#' Find managed address files readable in the selected cache format
#' @noRd
cached_address_releases <- function(prefix) {
  dir <- cache_path(cache_scope(), create = FALSE)
  pattern <- paste0("^", prefix, "(0[1-9]|1[0-2])[0-9]{4}[.]tigris$")
  markers <- list.files(dir, pattern = pattern)
  layers <- sub("[.]tigris$", "", markers)
  suffix <- ".txt"
  if (cache_format() == "parquet") {
    suffix <- c(suffix, ".tigris.parquet")
  }
  files <- list.files(dir)
  layers <- Filter(
    function(layer) {
      managed <- managed_files(dir, layer, files)
      any(paste0(layer, suffix) %in% managed)
    },
    layers
  )
  substring(layers, nchar(prefix) + 1L)
}

#' Check the month and year before constructing an address file path
#' @noRd
check_address_release <- function(release) {
  if (
    !is.character(release) ||
      length(release) != 1L ||
      is.na(release) ||
      !grepl("^(0[1-9]|1[0-2])[0-9]{4}$", release)
  ) {
    cli_abort("Supply {.arg release} as six characters in MMYYYY format.")
  }
}
