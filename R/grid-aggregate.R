#' Assign 1 km cells to groups anchored at the regional northwest corner
#' @noRd
grid_group_key <- function(ids, prefix, size) {
  rc <- grid_id_parse(ids, prefix)
  row <- (rc$row - 1L) %/% size + 1L
  col <- (rc$col - 1L) %/% size + 1L
  10000L * row + col
}

#' Read the extent of the published GeoPackage without loading any polygons
#' @noRd
grid_extent <- function(path, info) {
  query <- sprintf(
    paste(
      "SELECT min_x, min_y, max_x, max_y",
      "FROM gpkg_contents WHERE table_name = '%s'"
    ),
    info$layer
  )
  extent <- st_read(path, query = query, quiet = TRUE)
  if (nrow(extent) != 1L || anyNA(extent)) {
    cli_abort("The Census GeoPackage is missing its regional grid extent.")
  }
  as.numeric(extent[1, ])
}

#' Split large reads along group boundaries so each group fits in one strip
#' @noRd
grid_strips <- function(bounds, info, size, target = 180000L) {
  anchor <- grid_id_parse(info$id, info$prefix)
  origin <- c(
    info$bbox[1] - (anchor$col - 1L) * 1000,
    info$bbox[4] + (anchor$row - 1L) * 1000
  )
  width <- size * 1000
  # Round outwards, including both sides of a filter on a grid line.
  lower <- floor((bounds[1:2] - origin - 0.001) / width)
  upper <- ceiling((bounds[3:4] - origin + 0.001) / width)
  columns <- upper[1] - lower[1]
  step <- max(1L, floor(target / (columns * size^2)))
  starts <- seq(lower[2], upper[2] - 1, by = step)
  lapply(starts, function(start) {
    end <- min(start + step, upper[2])
    # Inset the query by one metre to exclude edge-only hits in adjacent
    # strips. The returned polygons themselves are never clipped.
    c(origin, origin) +
      width * c(lower[1], start, upper[1], end) +
      c(1, 1, -1, -1)
  })
}

#' Find the 1 km cells satisfying all the original selection predicates
#' @noRd
grid_seed_cells <- function(x, county, filter, state_ids) {
  i <- seq_len(nrow(x))
  if (!is.null(county)) {
    i <- grid_overlap(county, st_geometry(x))
  } else if (!is.null(state_ids)) {
    i <- which(x$GRID_ID %in% state_ids)
  }
  if (length(i) && !is.null(filter)) {
    hits <- st_intersects(st_geometry(x)[i], filter)
    i <- i[lengths(hits) > 0L]
  }
  i
}

#' Combine state tokens once per group, preserving two-digit FIPS codes
#' @noRd
grid_state_lists <- function(values, group, first) {
  result <- values[first]
  # Most groups are entirely within a single state.
  different <- is.na(values) | is.na(result[group]) | values != result[group]
  if (any(different)) {
    mixed <- unique(group[different])
    rows <- which(group %in% mixed)
    pieces <- split(values[rows], match(group[rows], mixed))
    result[mixed] <- vapply(
      pieces,
      function(x) {
        if (anyNA(x)) {
          return(NA_character_)
        }
        tokens <- unlist(strsplit(unique(x), "-", fixed = TRUE))
        paste(sort(unique(tokens), method = "radix"), collapse = "-")
      },
      character(1)
    )
  }
  result
}

#' Sum whole-cell fields, propagating missing counts and areas
#' @noRd
grid_group_counts <- function(address, group, first) {
  fields <- c("TOTAL_HOUSING", "TOTAL_GROUP_QUARTERS", "AREALAND", "AREAWATER")
  sums <- rowsum(as.data.frame(address[fields]), group, reorder = FALSE)
  sums$STATEUSPS_LIST <- grid_state_lists(address$STATEUSPS_LIST, group, first)
  sums$STATEFP_LIST <- grid_state_lists(address$STATEFP_LIST, group, first)
  sums[setdiff(names(grid_columns), "GRID_ID")]
}

#' Dissolve only published polygons and compute centroids in native Albers
#' @noRd
grid_dissolve <- function(x, keys, prefix, size, address = NULL) {
  # Use the same member order in every selection, including shared groups.
  i <- order(keys, x$GRID_ID, method = "radix")
  first <- which(!duplicated(keys[i]))
  unique_keys <- keys[i[first]]
  group <- match(keys[i], unique_keys)
  polygons <- st_cast(st_geometry(x)[i], "MULTIPOLYGON", ids = group)
  geometry <- st_union(polygons, by_feature = TRUE, is_coverage = TRUE)
  centers <- st_coordinates(st_transform(st_centroid(geometry), 4269))
  data <- data.frame(
    AGG_ID = sprintf(
      "%s_%dkm_%04d_%04d",
      prefix,
      size,
      unique_keys %/% 10000L,
      unique_keys %% 10000L
    ),
    N_CELLS = tabulate(group),
    CENTLAT = centers[, 2],
    CENTLON = centers[, 1]
  )
  if (!is.null(address)) {
    data <- cbind(data, grid_group_counts(address[i, ], group, first))
  }
  st_sf(data, geometry = geometry)
}

#' Keep the aggregate schema and regional projection for empty selections
#' @noRd
grid_empty_groups <- function(crs, counts) {
  data <- data.frame(
    AGG_ID = character(),
    N_CELLS = integer(),
    CENTLAT = numeric(),
    CENTLON = numeric()
  )
  if (counts) {
    data <- cbind(data, as.data.frame(grid_columns[-1]))
  }
  st_sf(data, geometry = st_sfc(crs = crs))
}

#' Retain all published members of each qualifying group in a strip
#' @noRd
grid_aggregate_strip <- function(x, seed, location, selection, reader) {
  size <- selection$aggregate
  key <- grid_group_key(x$GRID_ID, location$prefix, size)
  keep <- key %in% key[seed]
  address <- NULL
  if (selection$counts) {
    address <- grid_group_addresses(reader, ids = x$GRID_ID[keep])
    if (!is.null(selection$geoids)) {
      # Neighbours added to complete a group can be in another state.
      matched <- match(x$GRID_ID[seed], address$GRID_ID)
      if (!all(grid_in_state(address$STATEFP_LIST[matched], location$state))) {
        cli_warn(
          "Some county cells lack the requested state in the address file."
        )
      }
    }
  }
  grid_dissolve(x[keep, ], key[keep], location$prefix, size, address)
}

#' Keep the query near the selection while allowing two filters to touch
#' different parts of a single 1 km cell
#' @noRd
grid_group_window <- function(extent, county, filter) {
  if (!is.null(county)) {
    box <- as.numeric(st_bbox(county))
    extent[1:2] <- pmax(extent[1:2], box[1:2])
    extent[3:4] <- pmin(extent[3:4], box[3:4])
  }
  if (!is.null(filter)) {
    box <- as.numeric(st_bbox(filter))
    extent[1:2] <- pmax(extent[1:2], box[1:2] - 1000)
    extent[3:4] <- pmin(extent[3:4], box[3:4] + 1000)
  }
  extent
}

#' Prepare the address source once, publishing only after all strips succeed
#' @noRd
grid_aggregate_cells <- function(path, info, location, selection, filter) {
  reader <- NULL
  if (!is.null(selection$release)) {
    source <- grid_count_source(location, selection$release, selection$download)
    on.exit(unlink(source$stage, recursive = TRUE))
    reader <- grid_group_reader(source, location$prefix)
  }
  result <- grid_read_groups(path, info, location, selection, filter, reader)
  if (!is.null(reader)) {
    grid_publish_addresses(source, location$prefix, reader$blocks)
  }
  result
}

#' Identify eligible state cells and county windows before reading strips
#' @noRd
grid_group_selection <- function(path, info, location, selection, reader) {
  state_ids <- NULL
  if (selection$by_state) {
    state_ids <- grid_address_rows(reader, state = location$state)$data$GRID_ID
    if (!length(state_ids)) {
      cli_abort(
        "The address file has no cells for state {.val {location$state}}."
      )
    }
    extent <- grid_window(state_ids, info)
  } else {
    extent <- grid_extent(path, info)
  }
  areas <- list(NULL)
  if (!is.null(selection$geoids)) {
    counties <- grid_county_areas(
      info,
      location,
      selection$geoids,
      selection$download
    )
    areas <- lapply(seq_along(counties), function(i) counties[i])
  } else if (is.null(selection$filter)) {
    n <- if (selection$by_state) {
      length(state_ids)
    } else {
      st_layers(path)$features[1]
    }
    minimum <- ceiling(n / selection$aggregate^2)
    if (isTRUE(minimum >= 250000L)) {
      size <- format(minimum, scientific = FALSE, big.mark = ",")
      cli_warn(c(
        "This request will return at least {size} groups.",
        "i" = "Consider a smaller area to reduce memory use."
      ))
    }
  }
  list(areas = areas, extent = extent, state_ids = state_ids)
}

#' Apply the original selection, then expand to whole groups before summing
#' @noRd
grid_read_groups <- function(path, info, location, selection, filter, reader) {
  region <- grid_group_selection(path, info, location, selection, reader)
  pieces <- list()
  selected <- 0
  for (county in region$areas) {
    bounds <- grid_group_window(region$extent, county, filter)
    if (any(bounds[1:2] > bounds[3:4])) {
      next
    }
    for (strip in grid_strips(bounds, info, selection$aggregate)) {
      x <- grid_read(path, info, strip)
      seed <- grid_seed_cells(x, county, filter, region$state_ids)
      if (length(seed)) {
        selected <- selected + length(seed)
        pieces[[length(pieces) + 1L]] <- grid_aggregate_strip(
          x,
          seed,
          location,
          selection,
          reader
        )
      }
    }
  }
  if (is.null(filter) && is.null(selection$geoids)) {
    check_grid_selection_count(selected, region$state_ids, reader$n)
  }
  grid_bind_groups(pieces, info$crs, selection$counts)
}

#' Check complete state or regional reads against the address file
#' @noRd
check_grid_selection_count <- function(selected, state_ids, regional_count) {
  if (!is.null(state_ids)) {
    if (selected != length(state_ids)) {
      cli_abort("Some state grid IDs are missing from the spatial layer.")
    }
  } else if (!is.null(regional_count) && selected != regional_count) {
    cli_abort("The regional grid and address files have different cell counts.")
  }
}

#' Keep each shared group once and sort by its regional ID
#' @noRd
grid_bind_groups <- function(pieces, crs, counts) {
  if (!length(pieces)) {
    return(grid_empty_groups(crs, counts))
  }
  result <- do.call(rbind, pieces)
  result <- result[!duplicated(result$AGG_ID), ]
  result <- result[order(result$AGG_ID, method = "radix"), ]
  rownames(result) <- NULL
  result
}
