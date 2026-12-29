# Growing Degree Days

Sum of `(Tavg - base)` for all days where daily average temperature is
above the base temperature (default 10 degrees C).

## Usage

``` r
ck_growing_degree_days(tavg, dates, base = 10, period = "annual")
```

## Arguments

- tavg:

  Numeric vector of daily average temperatures (degrees C).

- dates:

  Date vector of the same length as `tavg`.

- base:

  Numeric. Base temperature in degrees C (default 10).

- period:

  Character. Aggregation period: `"annual"` (default) or `"monthly"`.

## Value

A data frame with columns `period`, `value`, `index`, and `unit`.

## Missing data

A missing day is not a dry, frost-free or average day. Every index that
aggregates daily data over a period follows the ETCCDI completeness rule
(Zhang and Yang 2004; `max.missing.days` in climdex.pcic): a month with
more than 3 missing days is `NA`, and so is a year with more than 15
missing days or with any month that fails. Seasonal indices need every
month of their season to pass the monthly rule; the heatwave and
cold-wave families and
[`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
need no more than 15 missing days in the year or season. A day is
missing when its value is `NA` or its date is absent from `dates`, so
the partial first and last years of a record are `NA` too. Rows may be
in any order; a date that is `NA` or repeated is an error. Use
[`ck_completeness()`](https://charlescoverdale.github.io/climatekit/reference/ck_completeness.md)
to see which periods pass, and `options(climatekit.missing = "ignore")`
to compute over whatever days are present, as `climatekit` did before
0.3.0 (a period with no data at all is still `NA`).
[`ck_spi()`](https://charlescoverdale.github.io/climatekit/reference/ck_spi.md)
and
[`ck_spei()`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md)
always need complete months, because a partial monthly total cannot be
fitted.

## References

McMaster, G. S., & Wilhelm, W. W. (1997). Growing degree-days: one
equation, two interpretations. *Agricultural and Forest Meteorology*,
87(4), 291-300.
[doi:10.1016/S0168-1923(97)00027-0](https://doi.org/10.1016/S0168-1923%2897%2900027-0)

## Examples

``` r
set.seed(1)
dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
tavg <- 12 + 9 * season + rnorm(length(dates), sd = 3)
ck_growing_degree_days(tavg, dates)
#>       period    value               index        unit
#> 1 2023-01-01 1493.798 growing_degree_days degree-days
#> 2 2024-01-01 1468.072 growing_degree_days degree-days
```
