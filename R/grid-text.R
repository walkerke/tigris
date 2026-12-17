# The Census address file is pipe-delimited and ends with a TOTAL row.
grid_columns <- list(
  GRID_ID = character(),
  TOTAL_HOUSING = integer(),
  TOTAL_GROUP_QUARTERS = integer(),
  STATEUSPS_LIST = character(),
  STATEFP_LIST = character(),
  AREALAND = numeric(),
  AREAWATER = numeric()
)

#' Read a block of address records with the Census column types
#' @noRd
grid_block <- function(con, n = 4096L) {
  scan(
    con,
    what = grid_columns,
    sep = "|",
    quote = "",
    quiet = TRUE,
    nmax = n,
    multi.line = FALSE,
    na.strings = ""
  )
}

#' Pack row and column into a single integer to check regional uniqueness
#' @noRd
grid_keys <- function(ids, prefix) {
  index <- grid_id_parse(ids, prefix)
  10000L * index$row + index$col
}

#' Keep the requested state or exact grid IDs within a block
#' @noRd
grid_block_rows <- function(x, state, ids) {
  if (!is.null(state)) {
    keep <- grid_in_state(x$STATEFP_LIST, state)
  } else if (!is.null(ids)) {
    keep <- x$GRID_ID %in% ids
  } else {
    return(x)
  }
  lapply(x, function(v) v[keep])
}

#' Verify the regional totals and all IDs before accepting a download
#' @noRd
check_grid_totals <- function(total, sums, keys) {
  if (is.null(total) || anyNA(total) || any(sums != total, na.rm = TRUE)) {
    cli_abort("Missing or inconsistent TOTAL row in the grid address file.")
  }
  if (anyNA(sums)) {
    cli_warn(
      "Missing counts left as NA. Regional totals could not be verified."
    )
  }
  if (!length(keys)) {
    cli_abort("The Census address file contains no grid cells.")
  }
  if (anyDuplicated(keys)) {
    cli_abort("Duplicate {.field GRID_ID} in the grid address file.")
  }
}

#' Validate the entire address file while collecting only the requested rows
#' @noRd
read_grid_counts <- function(path, prefix, state = NULL, ids = NULL) {
  con <- file(path, open = "rb")
  on.exit(close(con))
  header <- readLines(con, n = 1L)
  if (!identical(header, paste(names(grid_columns), collapse = "|"))) {
    cli_abort("The column names in the Census address file have changed.")
  }

  rows <- keys <- blocks <- list()
  sums <- c(0, 0)
  total <- NULL
  repeat {
    offset <- seek(con)
    x <- grid_block(con)
    n <- length(x$GRID_ID)
    if (!n) {
      break
    }
    if (!is.null(total)) {
      cli_abort("The address file contains data after the TOTAL row.")
    }
    if (identical(x$GRID_ID[n], "TOTAL")) {
      total <- c(x$TOTAL_HOUSING[n], x$TOTAL_GROUP_QUARTERS[n])
      x <- lapply(x, function(v) v[-n])
      n <- n - 1L
      if (!n) {
        next
      }
    }

    sums <- sums + c(sum(x$TOTAL_HOUSING), sum(x$TOTAL_GROUP_QUARTERS))
    key <- grid_keys(x$GRID_ID, prefix)
    i <- length(keys) + 1L
    keys[[i]] <- key
    # These file offsets last only for this session. Use ranges so the
    # lookup also works if the rows are out of order or contain gaps.
    blocks[[i]] <- list(
      offset = offset,
      n = n,
      first = min(key),
      last = max(key),
      states = paste(unique(x$STATEFP_LIST), collapse = "-")
    )
    rows[[i]] <- grid_block_rows(x, state, ids)
  }
  check_grid_totals(total, sums, unlist(keys, use.names = FALSE))
  list(data = dplyr::bind_rows(rows), blocks = dplyr::bind_rows(blocks))
}

#' Read only relevant blocks of a previously validated address file
#' @noRd
read_grid_blocks <- function(path, blocks, prefix, state, ids) {
  if (!is.null(state)) {
    keep <- grid_in_state(blocks$states, state)
  } else {
    # Restrict each block's exact lookup to its own key range. Rebuilding
    # a hash of an entire state's IDs for every block is expensive.
    keys <- grid_keys(ids, prefix)
    i <- order(keys, method = "radix")
    keys <- keys[i]
    ids <- ids[i]
    first <- findInterval(blocks$first - 1L, keys) + 1L
    last <- findInterval(blocks$last, keys)
    keep <- first <= last
  }
  if (!any(keep)) {
    return(dplyr::as_tibble(grid_columns))
  }

  con <- file(path, open = "rb")
  on.exit(close(con))
  rows <- lapply(which(keep), function(i) {
    seek(con, blocks$offset[i])
    x <- grid_block(con, blocks$n[i])
    if (!is.null(ids)) {
      return(grid_block_rows(x, NULL, ids[first[i]:last[i]]))
    }
    grid_block_rows(x, state, NULL)
  })
  dplyr::bind_rows(rows)
}
