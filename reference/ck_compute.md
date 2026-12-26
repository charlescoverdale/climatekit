# Compute a Climate Index by Name

A generic dispatcher that calls the appropriate `ck_*` function based on
a string index name. Useful for programmatic workflows where the index
is selected at runtime.

## Usage

``` r
ck_compute(data, index, ...)
```

## Arguments

- data:

  A named list or data frame containing the required input vectors.
  Names should match function argument names (e.g. `tmin`, `tmax`,
  `precip`, `dates`). Any other element that matches an argument of the
  index function is passed on too, such as `lat`, `wind` or `rh_min`;
  the rest are ignored. In a data frame, a column for an argument that
  takes one value, such as `lat`, must be constant.

- index:

  Character. Name of the index to compute (e.g. `"frost_days"`). Use
  [`ck_available()`](https://charlescoverdale.github.io/climatekit/reference/ck_available.md)
  to see valid names.

  Where ETCCDI and ET-SCI share an acronym, `climatekit` follows the
  meaning its own `ck_*` function carries: `"cwd"` is ET-SCI cold-wave
  duration
  ([`ck_cwd()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwd.md)),
  not ETCCDI consecutive wet days, and `"cdd"` is ETCCDI consecutive dry
  days
  ([`ck_dry_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_dry_days.md)),
  not cooling degree days. The unambiguous aliases
  `"consecutive_wet_days"`, `"consecutive_dry_days"` and
  `"cold_wave_duration"` are also accepted.

- ...:

  Additional arguments passed to the underlying function (e.g. `period`,
  `threshold`, `base`). These take precedence over elements of `data`
  with the same name.

## Value

A data frame as returned by the underlying `ck_*` function.

## Examples

``` r
set.seed(1)
dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
d <- data.frame(
  dates = dates,
  tmin = 4 - 7 * cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365) +
    rnorm(length(dates), sd = 3)
)
ck_compute(d, "frost_days")
#>       period value      index unit
#> 1 2023-01-01    99 frost_days days
#> 2 2024-01-01   112 frost_days days
```
