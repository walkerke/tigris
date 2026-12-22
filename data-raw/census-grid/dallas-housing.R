# Run from the tigris project root on the census-grid branch.
pkgload::load_all(quiet = TRUE)
library(mapgl)

# Each full Census cell is 1 km², so its housing count is the density.
dallas <- census_grid(
  "TX",
  "Dallas",
  address_counts = TRUE,
  crs = NULL,
  release = "112026"
)
bars <- dallas[dallas$TOTAL_HOUSING > 0, "TOTAL_HOUSING"]
bars <- sf::st_buffer(bars, -55, joinStyle = "MITRE") # display gaps
bars$label <- paste(
  prettyNum(bars$TOTAL_HOUSING, big.mark = ","),
  "units / km²"
)
bars$height <- bars$TOTAL_HOUSING * 1.6

breaks <- c(0, 500, 1000, 2000, 4000, 7500)
ramp <- c("#253785", "#5659ED", "#AD52F0", "#FF5481", "#FF983F", "#FFF496")

map <- maplibre(
  style = carto_style("dark-matter"),
  projection = "mercator",
  center = c(-96.795, 32.748),
  zoom = 10.1,
  pitch = 58,
  bearing = -24
) |>
  add_source(
    "cells",
    bars,
    attribution = "U.S. Census Bureau · November 2026"
  ) |>
  add_fill_extrusion_layer(
    id = "housing",
    source = "cells",
    fill_extrusion_color = interpolate(
      "TOTAL_HOUSING",
      values = breaks,
      stops = ramp
    ),
    fill_extrusion_height = get_column("height"),
    tooltip = "label",
    tooltip_style = tooltip_style("dark")
  ) |>
  add_continuous_legend(
    "Dallas County · Housing units per km²",
    values = breaks,
    colors = ramp,
    width = 270,
    style = legend_style(
      background_color = "#10121A",
      text_color = "white",
      title_color = "white",
      title_size = 15,
      padding = 16
    )
  ) |>
  add_navigation_control(visualize_pitch = TRUE) |>
  add_reset_control()

dir.create("dev", showWarnings = FALSE)
withr::with_dir("dev", {
  htmlwidgets::saveWidget(
    map,
    "dallas-housing.html",
    title = "Dallas County · Housing density"
  )
})
map
