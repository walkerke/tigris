# tigris roadmap

## In review · faster repeat access across the package

- Reuse whole Census downloads within one R session. Keep cross-session
  storage opt-in, honor explicit cache bypass and preserve existing caches.
- Offer compressed Parquet storage for users who choose it. Preserve source
  attributes, order, CRS and geometry. Keep the ordinary path independent of
  optional packages. Provide a cache inventory and selective removal.
- Before release, test across macOS, Windows and Linux with and without
  optional dependencies. Measure peak conversion memory on the largest layers
  and test overlapping writers to a shared cache.

### Local validation

[Run the comparison](data-raw/cache/benchmark.R) from the package root using
`Rscript --vanilla data-raw/cache/benchmark.R`. It reads existing source
files and writes only temporary Parquet files. Pass layer names as arguments
to select other cached shapefiles.

In the December 16 macOS run, all 11 layers tested matched for full, spatially
filtered and empty reads, including historical blocks. These are select
measurements from the Arrow implementation. Times exclude network access,
extraction and conversion and are single observations.

| Layer | Native MiB | Parquet MiB | Native full read | Parquet full read |
| --- | ---: | ---: | ---: | ---: |
| Wyoming blocks, 2025 | 135.01 | 112.14 | 503 ms | 441 ms |
| Wyoming block groups, 2025 | 7.54 | 5.85 | 18 ms | 25 ms |
| Loving County roads, 2025 | 0.38 | 0.16 | 5 ms | 5 ms |
| US primary roads, 2024 | 57.97 | 50.46 | 138 ms | 212 ms |
| US counties, 2025 | 127.20 | 107.78 | 241 ms | 680 ms |

Keep Parquet optional. It usually saved space, while spatially filtered
reads were generally faster with the original shapefiles.

## In review · Census Statistical Grid

The [grid implementation](data-raw/census-grid/README.md) reads official
GeoPackages with indexed spatial filters and exact county boundary tests.
The grid defaults to EPSG:4269. Use `crs = NULL` for native Albers squares.
Address data can be used separately or joined by cell ID. The first text
read validates the whole region and remembers file offsets during the R
session to accelerate subsequent selections. Check memory and file seeking
on additional platforms before release. ACS interpolation and MOE work
remain separate.

The opt-in `aggregate` argument derives 2, 5 or 10 km groups in R.
Use stable regional alignment and all published members of each selected
group. Report `AGG_ID` and `N_CELLS` so coastal coverage is explicit.
Keep only the source layers in the cache.

## Later · choose storage per product

Benchmark the address file and grid separately using the package backend.

A local CONUS experiment with DuckDB, spatial sorting and Zstandard reduced
the unpacked geometry from 1,997 to 127 MiB and address data from 261 to
27 MiB. All 8,108,548 IDs, geometries and attributes matched in that run.
GeoPackage reads were faster for two of three county envelopes. A local
conversion still needs the original Census transfer. Measure other layers
independently before changing defaults.
