# Apply a climatekit Index Function Over a SpatRaster

Compute a daily climatekit index function for every cell in a SpatRaster
`x` whose layers represent successive days, and return the per-period
results as a SpatRaster. The supplied function `fun` must accept a
numeric vector and a Date vector and return a data frame with `period`
and `value` columns (the standard climatekit shape).

## Usage

``` r
ck_apply_grid(x, fun, dates, ...)
```

## Arguments

- x:

  A SpatRaster. Layers correspond one-to-one with `dates`.

- fun:

  A `ck_*` function (or any function with the same signature: numeric
  vector + Date vector + optional named arguments, returning a data
  frame with `period` and `value`).

- dates:

  Date vector of length `terra::nlyr(x)`.

- ...:

  Additional named arguments forwarded to `fun` (for example
  `period = "annual"`, `ref_start`, `ref_end`). A `lat` given here is
  used for every cell.

## Value

A SpatRaster with one layer for each period returned for any cell (layer
names are the period labels).

## Details

Many indices depend on latitude, which sets the season or the day
length. Where `fun` has a `lat` argument and you give none, each cell
gets the latitude of its centre. That needs a raster in longitude and
latitude; on any other grid give `lat` yourself. A grid that crosses the
equator can then have two sets of layers, because the seasons of the two
hemispheres start on different dates: a heatwave summer is labelled 1
May in the north and 1 November in the south, and each layer is `NA` in
the other half.

All cells must share the same `dates`. Cells that are entirely `NA` are
returned as `NA`. Run-time scales linearly with the number of cells; for
very large grids consider sub-setting first.

Results are placed by period. Where missing data leaves a cell without
some periods, as with
[`ck_spi()`](https://charlescoverdale.github.io/climatekit/reference/ck_spi.md),
those layers are `NA` for that cell and the others are unaffected. A
cell where `fun` stops with an error, for example because its record is
too short, is `NA` with one warning for the whole grid; if it stops in
every cell, so does this function.

## Examples

``` r
# \donttest{
  if (requireNamespace("terra", quietly = TRUE)) {
    dates <- seq(as.Date("2024-01-01"), as.Date("2024-12-31"), by = "day")
    n <- length(dates)
    # Tiny 2x2 SpatRaster of synthetic daily Tmax
    r <- terra::rast(nrows = 2, ncols = 2, nlyrs = n,
                     xmin = 0, xmax = 2, ymin = 0, ymax = 2)
    set.seed(1)
    terra::values(r) <- matrix(rnorm(4 * n, 15, 5), nrow = 4)
    txx_r <- ck_apply_grid(r, ck_txx, dates = dates, period = "annual")
    terra::nlyr(txx_r)
  }
#> [1] 1
# }
```
