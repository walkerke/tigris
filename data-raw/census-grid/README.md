# Census Statistical Grid in tigris

Development branch, December 17, 2026.
[check.R](check.R) is a standalone feasibility test.

**Use official Census polygons throughout.** Reuse source files and compute
county membership on demand. The [package roadmap](../../ROADMAP.md) puts
shared caching first.

## Scope

- Use `census_grid()` with `address_counts = FALSE`. Keep ACS interpolation and MOE
  work separate. Start with the Census 1 km grid and address counts.
- Fetch data directly from Census. Ship and host no derived files. Reuse files
  in the R session and persist across sessions only by request.
- Keep complete cells and official IDs. A cell can overlap several counties.
  Counts describe the **whole cell**. Summing separate county results can
  double count addresses, and even a single result is not a county estimate.

```r
options(tigris_use_cache = TRUE)
tx <- census_grid(state = "TX", county = "Tarrant")
tx_counts <- census_grid(state = "48", county = "439", address_counts = TRUE,
                         release = "112026")
dfw <- census_grid(state = "TX", county = c("Dallas", "Tarrant"))
pr <- census_grid(state = "PR")
islands <- census_grid(region = "PRUSVI")
ri <- grid_address_counts(state = "RI", release = "112026")
```

## Interface

```r
census_grid(state = NULL, county = NULL, region = NULL, address_counts = FALSE,
            crs = 4269, release = NULL, year = NULL, aggregate = NULL, ...,
            counts = NULL)

grid_address_counts(state = NULL, region = NULL, release = NULL,
                    year = NULL, ...)
```

`counts` is a deprecated, named-only alias for `address_counts`.
Both functions accept `refresh` and `progress_bar` through `...`.
`census_grid()` also accepts `filter_by`. As with other tigris functions,
`census_grid("PR")` selects Puerto Rico and `census_grid("GU")` selects Guam.

Require a region or one state. Infer region from state, reject conflicts, and
never default to reading the entire country. Match region names and prefixes
case insensitively. Allow `hi`, `gu` and `pr` as region aliases. A region alias
selects the entire region, whereas a state selects just that jurisdiction.

| Region | ID prefix | State FIPS |
| --- | --- | --- |
| CONUS | CN | Contiguous states and DC |
| AK | AK | 02 |
| AS | AS | 60 |
| GUCNMI | GC | 66, 69 |
| HIMOI | HM | 15 for HI |
| PRUSVI | PV | 72, 78 |

Use [validate_state() and validate_county()](../../R/utils.R) for names,
abbreviations and FIPS. Require one state for one or more counties. Validate
each supplied value strictly, reject missing or unmatched values and check
the resulting five-digit GEOIDs against that year's TIGER file. In particular,
the lookup contains both former Connecticut counties and planning regions.
Never broaden a failed filter to the entire state or region.

By default return an `sf` object with `attr(x, "tigris") = "census_grid"`, one row per
`GRID_ID` (character), numeric `CENTLAT` and `CENTLON` in degrees, and an
active `geometry` column. Select in native Albers, then transform only the
result to NAD83 (EPSG:4269) by default. Use `crs = NULL` to keep the native
1,000 m squares for area calculations or to skip the final transformation.
Native Albers projections differ by region. The default allows spatial joins
with TIGER/Line and combining grids across regions.
Sort by ID. Valid empty spatial selections retain schema and CRS.
An internal ID parser checks the regional prefix and returns integer row and
column vectors. Validate the fixed `PP_RRRR_CCCC` format and known prefixes. Parsing
an ID does not establish that Census published it.

## Optional aggregation by tigris

With `aggregate = NULL` the 1 km polygons and IDs come directly from Census.
Set `aggregate` to 2, 5 or 10 to derive a larger grid in memory. The result
uses `attr(x, "tigris") = "census_grid_aggregate"` and an integer
`aggregate` attribute. Store only the source layers in the cache.

1. Group by region and the one-based row and column of the original ID.
   Each index maps to `(index - 1) %/% aggregate + 1`. For example,
   `CN_2097_2307` belongs to `AGG_ID = "CN_5km_0420_0462"`. Both 2 km and
   5 km groups nest in 10 km groups. They do not nest in each other.
2. A single source cell must pass all filters to select its group. Include
   every published member of each selected group, even across boundaries.
   Deduplicate shared groups within a call. Sum counts and areas, propagate
   missing values by field and combine the unique state tokens.
3. Read large windows in strips aligned to group boundaries. Dissolve the
   actual member polygons in native Albers, retaining gaps and disconnected
   parts. Compute centroids there and express them in decimal degrees.
   Transform the output geometry only after aggregation. Return
   `MULTIPOLYGON` for all groups so `sf::st_coordinates()` works on
   inland and coastal selections alike.
4. Return `N_CELLS` including zero-address cells. It gives the group's area
   in square kilometres of grid footprint. For land-only density, divide
   by `AREALAND / 1e6` where positive. Never fill gaps in the published grid.

With the November 2026 file, separate Dallas and Tarrant requests share
27, 11 and 6 groups at 2, 5 and 10 km. Their shared geometries and counts
agree at every size. The combined 5 km call returns 212 distinct groups.
American Samoa has 105 groups at 5 km, of which 66 have fewer than 25 cells.

The difference in footprint can matter most for small areas. DC selects
225 original cells. At 10 km it selects six groups covering 600 cells,
each group including parts of Maryland or Virginia. Tarrant County's
selected cells contain 912,063 housing units at 1 km and 949,240 at 5 km.
Both comparisons use the November 2026 address file. Request adjacent
counties in one call. `rbind_tigris()` preserves duplicate rows when
combining separate results.

With cached files, the 5 km Texas check returned 28,415 groups, including
eight with disconnected parts. `sf::st_coordinates()` worked on the
entire result. Reading and aggregating took 23 seconds in a local run
using Parquet counts. A separate review measured peak memory of about
1.2 GB for the 5 km result and 2.6 GB for the 1 km result. Aggregation
reads the source polygons in strips and adds time for dissolving them.

The full CONUS run at 10 km produced 82,115 groups from 8,108,548 cells.
Of these groups, 2,047 had fewer than 100 published cells. The summed
149,679,360 housing units and 246,731 group quarters matched the regional
TOTAL row. An independent grouping of the original address text in DuckDB
reproduced all five figures. The tigris run took 234 seconds on this Mac
using the cached GeoPackage and Parquet address file with `crs = NULL`.

## Which files are needed?

| Request | Required inputs before caching |
| --- | --- |
| Region or region with `filter_by` | Regional GeoPackage |
| State without county | Regional GeoPackage and address file for state membership |
| County within a state | Regional GeoPackage and full-resolution national TIGER/Line counties |
| Any spatial request with `address_counts = TRUE` | Also read the regional address file once |
| `grid_address_counts()` | Address file only |

A state-only query uses exact hyphen-delimited `STATEFP_LIST` tokens, including
multi-state cells. Even without count columns this path needs an address
release. With a county, state qualifies the GEOID and the county boundary
determines membership. Do not drop county matches based on another vintage's
state list. Report discrepancies when joining counts. Additional `filter_by`
conditions always narrow the result.

A cold Tarrant request needs roughly 311 MiB of grid ZIP and 80 MiB of
county ZIP. The optional counts file arrived gzip-compressed at 35.1 MiB
and occupied 260.5 MiB decoded in a local run. The unpacked CONUS GeoPackage
alone is 2,093,678,592 bytes. Report expected transfer and disk costs before
downloading. Warn before large materializations including states such as
Texas. For large windows count intersecting entries in the GeoPackage's
spatial index so empty ocean contributes no cells to the warning.
Budget roughly 1 KiB per cell plus working memory. A bbox limits
the read into R. The download is still regional.

## County selection and reuse

1. Use the same vintage as `year`. Start with [counties()](../../R/enumeration_units.R)
   using `cb = FALSE`, `class = "sf"` and explicit year. It reads a national
   layer before filtering. Benchmark pushing a validated GEOID filter into
   GDAL over that same source, as the feasibility test does.
2. Read layer metadata or SQL `LIMIT 1` to get the grid CRS. Transform each
   county to that CRS, then query its envelope using `sf::st_read(wkt_filter = ...)`.
   Expand outward for serialization precision. Use separate envelopes for
   distant parts when useful. Deduplicate candidates by ID.
3. Test for positive-area overlap on valid projected polygons with
   `sf::st_relate(county, cells, pattern = "2********")`. This excludes line
   and corner contacts. Include water within the legal county boundary.
   Avoid clipped geometries, centroid assignment and area allocation.
4. For speed use `st_contains_properly()` for interior cells and apply the
   exact test only to remaining `st_intersects()` candidates. Union requested
   counties by unique ID. Local tests returned the same IDs for Tarrant,
   Harris and San Bernardino. Predicate time in San Bernardino fell from
   2.56 to 0.24 seconds. Omit the county index and feature-ID replay.

For `filter_by`, retain the package's intersection semantics, including edge
contacts. Interpret bare numeric extents in EPSG:4269 first. Passing regional
Albers directly to [prep_input_sfc()](../../R/utils.R) for four numbers would
treat degrees as metres. Respect declared CRS on sf, sfc and bbox inputs,
reject unknown CRS, handle curved transformed bbox edges, and test the
antimeridian. Apply the exact predicate after the candidate read.

## Address data and cache

Use the [Census spatial directory](https://www2.census.gov/geo/grids/2026/spatial/)
and [address directory](https://www2.census.gov/geo/grids/2026/data/).
The observed patterns under `/geo/grids/{year}/` are
`spatial/{lower_region}_{year}_grid_gpkg.zip` and
`data/{REGION}_Grid_ACLF_{MMYYYY}.txt`.

- Use the package's year handling with a grid-specific default of 2026.
  Only 2026 is supported. An explicit year overrides `tigris_year`.
  Resolve `release = NULL` only when the address file is needed. Find the
  newest exact regional match by year then month and remember it within
  this session. Refresh and cache bypass force a new lookup. Pinning a
  release avoids the listing entirely. If discovery fails, warn before using
  the newest available cached file for the same region and year. Record
  the resolved release only when the address file is used. A county or
  region request with `address_counts = FALSE` ignores `release` and skips the
  address file entirely.
- Stream the pipe-delimited file in chunks. Exclude the `TOTAL` trailer,
  check regional sums before subsetting, preserve zero padding and blanks,
  and reject duplicate IDs or missing requested matches. Keep true zeroes
  distinct from missing data. Return a tibble keyed by `GRID_ID`.
  Keep a small list of file offsets, state lists and ID ranges in memory
  for the last validated text file in each region. Check file identity,
  size and timestamps before reuse. Recheck exact membership within each
  selected block. No index is written to disk.
  Join the same six fields for `address_counts = TRUE` without changing cell membership.
  Use integer `TOTAL_HOUSING` (includes transitory units) and
  `TOTAL_GROUP_QUARTERS`, character `STATEUSPS_LIST` and `STATEFP_LIST`,
  and numeric `AREALAND` and `AREAWATER` in square metres.
- Reuse [tigris_download()](../../R/request.R) with format-specific checks
  and [get_tigris_cache_dir()](../../R/helpers.R). Stage and validate each
  replacement before publishing it. Failed refreshes preserve good files.
  Use the package's session and persistent cache rules. Key source files by
  region, vintage, product and applicable release. Partial land and water
  coverage is valid. In CONUS 23,943 cells had less than 1 km² recorded
  land plus water. Preserve those values.

## Evidence and remaining work

Run [check.R](check.R) with the four small regions' original GeoPackage ZIPs
and November 2026 address files plus [tl_2026_us_county.zip](https://www2.census.gov/geo/tiger/TIGER2026/COUNTY/).
Keep Census filenames. Include the extracted `conus_2026_grid.gpkg` and
its address file to enable the optional CONUS checks.

```sh
Rscript --vanilla data-raw/census-grid/check.R /path/to/downloads
```

The December 16 local run used sf 1.1.2, GDAL 3.8.5 and GEOS 3.13.0.

| Region | Published cells | Counties or equivalents | Cells shared across counties |
| --- | ---: | ---: | ---: |
| AS | 1,700 | 5 | 30 |
| GUCNMI | 7,291 | 5 | 31 |
| HIMOI | 29,869 | 5 | 53 |
| PRUSVI | 16,331 | 81 | 2,479 |

All four regional address files matched their grids one-to-one after dropping
`TOTAL`. Counts summed to the trailers. Every county selection matched a
full-region intersects-minus-touches reference. Replaying saved IDs worked
for all 96 counties. All four lattices matched the 1 km corner checks and
maximum centroid error was under 0.077 m using the files' original CRS.

In CONUS, Tarrant returned 2,446 of 2,550 candidates, including 107 cells
with centers outside the county. All matched Texas address records. The
five Rhode Island counties yielded 4,228 distinct IDs, exactly the address
file's Rhode Island set. These are targeted checks of an 8,108,548-cell layer.
An independent review reported agreement for Alaska's 30 boroughs and
equivalents, including the Aleutians. It also reported exact state membership
for CT, DE, DC, MD, RI and TX. The full-region GEOS reference checks candidate
selection. The address file provides independent evidence of membership.
The centroid difference is consistent with rounding to six decimal places.
The saved-ID replay in the feasibility probe is a historical comparison.

### Package checks

The public functions reproduced all four small regional totals, 251 cells
for San Juan, 2,446 for Tarrant, 4,228 for RI and 699,001 for TX using
the November 2026 files. Aleutians West returned 39,207 cells. A separate
Alaska bbox crossing the date line selected cells on both sides of 180°.
Fresh downloads covered American Samoa, PRUSVI and GUCNMI. The remaining
regional checks used previously downloaded Census files in a temporary cache.

With the updated interface, positional PR and GU calls returned 14,258 and
1,590 cells respectively. Local checks validated all 39,207 Aleutians West
cells after transformation. A direct `sf::st_join()` between the default
Tarrant grid and `tracts("TX", "Tarrant")` matched all 2,446 grid IDs and
all 449 tract IDs. Transforming the Tarrant cells to EPSG:4269 took about
6 ms on this Mac. Transforming Texas's 699,001 cells took about 2.5 s.

The Texas IDs matched in both coordinate systems. With sf 1.1.2 and
s2 1.1.11 enabled, `sf::st_area()` returned 0.999737 to 1.001939 km²
across those 699,001 cells in EPSG:4269. All measured 1 km² in native
Albers. The [sf measurement documentation](https://r-spatial.github.io/sf/reference/geos_measures.html)
explains how the area calculation changes with the coordinate system and
the s2 setting.

With local Census files, a 120-cell Fort Worth window with counts took
7.18 s on first use and 0.05 s on repeat. The two results were identical.
The lookup for the entire CONUS address file occupied about 161 KiB in R.
Subsequent spatial queries took 0.36 s for Rhode Island and 0.08 s for DC.
These are individual macOS measurements excluding downloads.

The geometry cache stores the GeoPackage even in Parquet mode. The optional
Arrow cache for CONUS addresses occupied about 23 MiB and took about
12 seconds to create from local text. Repeated state queries filter the
Parquet dataset before collecting it into R. The two formats returned
identical address tibbles for Rhode Island, DC and Texas.

### Acceptance checks

1. Test release discovery across year boundaries, totals, duplicate and
   missing IDs, blank fields, hyphenated state lists and failed refreshes.
2. Compare optimized selection to the exact predicate, including islands,
   slivers, holes, empty results, edge-only contacts and the antimeridian.
   Require identical IDs and geometry after a cache hit or filter change.
3. Validate the regional Albers definitions against Census's NAD83
   specification. Five files have unnamed datums. Compare full CRS objects
   when combining regions. Never assume missing EPSG codes imply equality.
4. Measure elapsed time, peak memory, disk and network separately. Test
   state-only reads against the official address IDs. Keep live downloads
   out of CRAN tests. Document costs, border cases and release pinning.
5. Use the lattice only for validation and query planning. Return the actual
   published shapes, including Census's documented gaps near the Rio Grande.

See the [Census Statistical Grid and FAQ](https://www.census.gov/geographies/grids.html),
[spatial record layout](https://www2.census.gov/geo/pdfs/grids/grid_spatial_products_record_layout.pdf),
and [address record layout](https://www2.census.gov/geo/pdfs/grids/grid_address_products_record_layout.pdf).
