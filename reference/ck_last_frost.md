# Last Frost Date

Day of year of the last spring frost (Tmin \< 0 degrees C) in each year.
Hemisphere is selected by `lat`: in the Northern Hemisphere the search
runs from 1 January to 1 July (30 June in a leap year); in the Southern
Hemisphere it covers the whole calendar year, because southern spring
frosts fall as late as December.

## Usage

``` r
ck_last_frost(tmin, dates, lat = 50)
```

## Arguments

- tmin:

  Numeric vector of daily minimum temperatures (degrees C).

- dates:

  Date vector of the same length as `tmin`.

- lat:

  Numeric. Latitude in decimal degrees, used to select the hemisphere
  convention. Default 50 (Northern Hemisphere).

## Value

A data frame with columns `period`, `value` (day of year), `date` (the
frost date), `index`, and `unit`.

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

## Examples

``` r
set.seed(1)
dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
tmin <- 4 + 8 * season + rnorm(length(dates), sd = 3)
ck_last_frost(tmin, dates)
#>       period value       date      index        unit
#> 1 2023-01-01    99 2023-04-09 last_frost day of year
#> 2 2024-01-01   107 2024-04-16 last_frost day of year
```
