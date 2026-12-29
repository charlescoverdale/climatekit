# Frost Days

Count the number of days where minimum temperature is below 0 degrees C.

## Usage

``` r
ck_frost_days(tmin, dates, period = "annual")
```

## Arguments

- tmin:

  Numeric vector of daily minimum temperatures (degrees C).

- dates:

  Date vector of the same length as `tmin`.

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

ETCCDI. Climate change indices: definitions of the 27 core indices.
<https://etccdi.pacificclimate.org/list_27_indices.shtml>

## Examples

``` r
set.seed(1)
dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
tmin <- 4 + 7 * season + rnorm(length(dates), sd = 3)
ck_frost_days(tmin, dates)
#>       period value      index unit
#> 1 2023-01-01    99 frost_days days
#> 2 2024-01-01   112 frost_days days
head(ck_frost_days(tmin, dates, period = "monthly"))
#>             period value      index unit
#> 2023-01 2023-01-01    27 frost_days days
#> 2023-02 2023-02-01    22 frost_days days
#> 2023-03 2023-03-01    12 frost_days days
#> 2023-04 2023-04-01     2 frost_days days
#> 2023-05 2023-05-01     0 frost_days days
#> 2023-06 2023-06-01     0 frost_days days
```
