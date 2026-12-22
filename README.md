# tigris

<img src=tools/readme/tigris_sticker.png width="250">

[![R-CMD-check](https://github.com/walkerke/tigris/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/walkerke/tigris/actions/workflows/R-CMD-check.yaml) ![CRAN Badge](http://www.r-pkg.org/badges/version/tigris)  ![CRAN Downloads](http://cranlogs.r-pkg.org/badges/tigris)

__tigris__ is an R package that allows users to directly download and use TIGER/Line shapefiles (<https://www.census.gov/geographies/mapping-files/time-series/geo/tiger-line-file.html>) from the US Census Bureau.  

To install the package from CRAN, issue the following command in R: 

```
install.packages('tigris')
```

Or, get the development version from GitHub: 

```
devtools::install_github('walkerke/tigris')
```

Most __tigris__ functions return [simple features objects](https://r-spatial.github.io/sf/) with a default year of 2025. The address count functions return tibbles. To get started, choose a function from the table below and supply a state or county where required.

```r
library(tigris)
library(ggplot2)

manhattan_roads <- roads("NY", "New York")

ggplot(manhattan_roads) + 
  geom_sf() + 
  theme_void()
```

<img src=tools/readme/ny_roads.png>

TIGER/Line geometries usually use NAD83 (EPSG:4269). For US Census demographic data (optionally pre-joined to tigris geometries), try the [tidycensus package](https://walker-data.com/tidycensus/).  For help deciding on an appropriate coordinate reference system for your project, take a look at the [crsuggest package](https://github.com/walkerke/crsuggest).

To learn more about how to use __tigris__, read [Chapter 5 of the book _Analyzing US Census Data: Methods, Maps, and Models in R_](https://walker-data.com/census-r/census-geographic-data-and-applications-in-r.html). 

Python users may also be interested in [__pygris__, a Python port of the tigris package](https://walker-data.com/pygris/).  

### Block address counts

In the development version, use `block_address_counts()` to download the
[Census Address Count Listing Files](https://www.census.gov/geographies/reference-files/time-series/geo/addcountlisting.html)
without polygons. Use `blocks(address_counts = TRUE)` to map the counts on
2020 Census blocks.

```r
prior <- block_address_counts("TX", "Tarrant", release = "122025")
records <- block_address_counts("TX", "Tarrant", release = "112026")
tarrant <- blocks(
  "TX", "Tarrant", year = 2025, address_counts = TRUE, release = "112026"
)
```

The table keeps each current `BLOCK_GEOID`, including any letter suffix.
Several records can share a 15-digit `GEOID20`. The joined layer sums
`TOTAL_HOUSING_UNITS` and `TOTAL_GROUP_QUARTERS` by `GEOID20`, keeping
one row per polygon. Missing records give `NA`. Original fields such as
`HOUSING20` and `POP20` remain unchanged when present.

Both functions select counties by 2020 boundaries, including Connecticut's
former counties. To summarize by current planning region, request the
statewide table and group by `COUNTY`.

`year` selects the TIGER/Line file. Address counts require a file from
2020 onward. Independently, `release` selects the address file, defaulting
to the latest available. Use `attr(tarrant, "release")` to see which one.

#### Which address count releases are available?

Census publishes address counts **twice a year**. For an earlier file, pass
the quoted release code to `block_address_counts()` or to
`blocks(address_counts = TRUE)`. The second release month varies by year.

| Year | July | Second release |
| --- | --- | --- |
| 2023 | `"072023"` | December `"122023"` |
| 2024 | `"072024"` | December `"122024"` |
| 2025 | `"072025"` | December `"122025"` |
| 2026 | `"072026"` | November `"112026"` |

For newer files, open the year in the
[Census block archive](https://www2.census.gov/geo/pvs/addcountlisting/)
and use the six digits before `.txt` in your state's filename.

The [Census record layout](https://www.census.gov/programs-surveys/geography/technical-documentation/complete-technical-documentation/addcountlisting.html)
notes that housing counts exclude transitory units in 2023 and 2024 and
include them in later releases. Changes across that break may reflect
the definition change.

### Census Statistical Grid

The development version reads the [Census Statistical Grid](https://www.census.gov/geographies/grids.html)
as complete 1 km cells. Like most tigris layers, the result uses NAD83
longitude and latitude (EPSG:4269). Use the first argument for a state or
territory and `region` for a whole Census file.

```r
islands <- census_grid(region = "PRUSVI")
puerto_rico <- census_grid("PR", address_counts = TRUE, release = "112026")
addresses <- grid_address_counts("PR", release = "112026")
```

Grid address counts begin with November 2026 (`"112026"`). For
`grid_address_counts()` and `census_grid()`, find the six-digit release
code in your region's filename in the
[Census grid archive](https://www2.census.gov/geo/grids/2026/data/).

For a county, tigris keeps every cell with positive-area overlap. A cell
that overlaps several requested counties appears once. Address counts describe
the entire cell, so summing them does not give a county total.

```r
options(tigris_use_cache = TRUE)
dfw <- census_grid("TX", c("Dallas", "Tarrant"), address_counts = TRUE)
tarrant <- census_grid("TX", "Tarrant", crs = NULL)
```

For **area-weighted analysis**, use `crs = NULL` to keep the original
1,000 m squares in the region's Albers equal-area projection. Each measures
exactly 1 km² in that projection. In the default EPSG:4269 coordinates,
[`sf::st_area()`](https://r-spatial.github.io/sf/reference/geos_measures.html)
uses a spherical model when s2 is enabled. Measured areas can be slightly
above or below 1 km² depending on latitude. All selection happens in Albers,
so changing `crs` leaves the selected cells and counts unchanged.

**Larger grids are derived by tigris.** Leave `aggregate = NULL` for the
official 1 km Census cells. Set `aggregate` to 2, 5 or 10 to combine them
in fixed groups aligned to the regional grid.

```r
dfw_5km <- census_grid("TX", c("Dallas", "Tarrant"), address_counts = TRUE,
                       aggregate = 5, release = "112026")
dfw_5km$housing_per_km2 <- dfw_5km$TOTAL_HOUSING / dfw_5km$N_CELLS
```

If one cell qualifies, tigris includes every published cell in its group,
even across county or state lines. A group shared by Dallas and Tarrant has
the same `AGG_ID`, footprint and counts from either county for a given
release. Request both counties together to include it once. At coasts and
borders a 5 km group may have fewer than 25 cells. `N_CELLS` gives its
actual grid footprint in square kilometres. tigris computes these groups
locally on each call and returns `MULTIPOLYGON` geometry for every group.

The first CONUS request downloads a 311 MiB ZIP and extracts a roughly 2 GiB
GeoPackage. A county query also uses the national TIGER/Line county file.
State-only selections use the address file to identify cells even when
`address_counts = FALSE`. Use `grid_address_counts()` for a tibble without
geometry. Older calls using `counts` still work with a deprecation warning.
The first read validates the entire regional address file. Later requests in
the same session can jump to the relevant rows. Pin `release` to reproduce
results or use cached files offline. A county or region request with
`address_counts = FALSE` ignores `release`. With the default `release = NULL`,
`refresh = TRUE` checks for a newer release and downloads the files again.

### Reusing downloads

By default, tigris downloads each layer once per R session. The cache holds the
whole source layer, so you can change counties or `filter_by` without downloading
it again. Use `refresh = TRUE` to request a fresh copy.

```r
options(tigris_use_cache = TRUE)       # also reuse across R sessions
options(tigris_cache_format = "parquet")  # optional compressed storage
tigris_cache_info()
tigris_cache_clear()                   # preview only
```

Parquet requires the optional packages **arrow** (with Dataset, Parquet and
Zstandard support) and **wk**. The default format keeps shapefiles and text. Grid polygons
always use the official GeoPackage. Choosing Parquet converts cached address
and population center text files locally on the next read. To convert a shapefile cache
entry, select Parquet and request that layer with `refresh = TRUE`. Switching
back to the standard format downloads a fresh source if only Parquet exists.
The original Census download size stays the same.

Set `options(tigris_use_cache = FALSE)` to bypass both caches. Cache clearing
requires `dry_run = FALSE` and leaves older, unmanaged files alone. Geocoding
requests are never cached.

__Available datasets:__

Please note: cartographic boundary files in __tigris__ are not available for 2011 and 2012.  

| Function | Datasets available | Years available |
|------------------------------------------|------------------------------------------------|------------------------------|
| `nation()` | cartographic (1:5m; 1:20m) | 2013-2025 |
| `divisions()` | cartographic (1:500k; 1:5m; 1:20m) | 2013-2025 |
| `regions()` | cartographic (1:500k; 1:5m; 1:20m) | 2013-2025 |
| `states()` | TIGER/Line; cartographic (1:500k; 1:5m; 1:20m) | 1990, 2000, 2010-2025 |
| `counties()` | TIGER/Line; cartographic (1:500k; 1:5m; 1:20m) | 1990, 2000, 2010-2025 |
| `tracts()` | TIGER/Line; cartographic (1:500k) | 1990, 2000, 2010-2025 |
| `block_groups()` | TIGER/Line; cartographic (1:500k) | 1990, 2000, 2010-2025 |
| `blocks()` | TIGER/Line | 2000, 2010-2025 |
| `block_address_counts()` | Block Address Count Listing File (tibble) | 2023 onward |
| `census_grid()` | Census Statistical Grid (1 km polygons) | 2026 |
| `grid_address_counts()` | Grid Address Count Listing File (tibble) | 2026 |
| `places()` | TIGER/Line; cartographic (1:500k) | 2000 (TIGER/Line only), 2010-2025 |
| `pumas()` | TIGER/Line; cartographic (1:500k) | 2012-2025 |
| `school_districts()` | TIGER/Line; cartographic | 2011-2025 |
| `zctas()` | TIGER/Line; cartographic (1:500k) | 2000, 2010, 2012-2025 |
| `congressional_districts()` | TIGER/Line; cartographic (1:500k; 1:5m; 1:20m) | 2010-2025 (cartographic 2013 and later) |
| `state_legislative_districts()` | TIGER/Line; cartographic (1:500k) | 2000 (TIGER/Line only), 2010-2025 |
| `voting_districts()` | TIGER/Line | 2012, 2020 |
| `area_water()` | TIGER/Line | 2011-2025 |
| `linear_water()` | TIGER/Line | 2011-2025 |
| `coastline` | TIGER/Line() | 2013-2025 |
| `core_based_statistical_areas()` | TIGER/Line; cartographic (1:500k; 1:5m; 1:20m) | 2011-2021, 2023-2025 (not available for 2022) |
| `combined_statistical_areas()` | TIGER/Line; cartographic (1:500k; 1:5m; 1:20m) | 2011-2025 |
| `metro_divisions()` | TIGER/Line | 2011-2025 |
| `new_england()` | TIGER/Line; cartographic (1:500k) | 2011-2021 (no longer used by Census) |
| `county_subdivisions()` | TIGER/Line; cartographic (1:500k) | 2010-2025 |
| `urban_areas()` | TIGER/Line; cartographic (1:500k) | 2012-2025 |
| `primary_roads()` | TIGER/Line | 2010-2025 |
| `primary_secondary_roads()` | TIGER/Line | 2010-2025 |
| `roads()` | TIGER/Line | 2010-2025 |
| `rails()` | TIGER/Line | 2011-2025 |
| `native_areas()` | TIGER/Line; cartographic (1:500k) | 2011-2025 |
| `alaska_native_regional_corporations()` | TIGER/Line; cartographic (1:500k) | 2011-2025 |
| `tribal_block_groups()` | TIGER/Line | 2011-2025 |
| `tribal_census_tracts()` | TIGER/Line | 2011-2025 |
| `tribal_subdivisions_national()` | TIGER/Line | 2011-2025 |
| `landmarks()` | TIGER/Line | 2011-2025 |
| `military()` | TIGER/Line | 2011-2025 |
| `population_centers()` | Census reference files | 2000, 2010, 2020 |




 
