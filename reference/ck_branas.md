# Branas Hydrothermal Index

The Branas index combines temperature and precipitation during the
growing season to estimate disease pressure (especially downy mildew) in
vineyards. It is the sum of (monthly mean temperature) times (monthly
precipitation total) over the five months of the growing season:
April-August in the Northern Hemisphere; October-February in the
Southern Hemisphere. The Southern Hemisphere season spans two calendar
years and is reported under the year in which it starts. Some authors
run the northern season to September.

## Usage

``` r
ck_branas(precip, tavg, dates, lat = 50)
```

## Arguments

- precip:

  Numeric vector of daily precipitation (mm).

- tavg:

  Numeric vector of daily mean temperatures (degrees C).

- dates:

  Date vector of the same length as `precip`.

- lat:

  Numeric. Latitude in decimal degrees, used to select the hemisphere
  convention. Default 50 (Northern Hemisphere).

## Value

A data frame with columns `period`, `value`, `index`, and `unit`.

## Missing data

A missing day is not a dry, frost-free or average day. Every index that
aggregates daily data over a period follows the ETCCDI completeness rule
(Zhang and Yang 2004; `max.missing.days` in climdex.pcic): a month with
more than 3 missing days is `NA`, and so is a year with more than 15
missing days or with any month that fails. Seasonal indices need every
month of their season to pass the monthly rule; the heatwave family and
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

Branas, J., Bernon, G., & Levadoux, L. (1946). *Elements de viticulture
generale*.

## Examples

``` r
dates <- seq(as.Date("2024-04-01"), as.Date("2024-08-31"), by = "day")
set.seed(42)
tavg <- rnorm(length(dates), mean = 12, sd = 3)
precip <- rgamma(length(dates), shape = 0.5, rate = 0.2)
ck_branas(precip, tavg, dates)
#> ℹ Taking the seasons of the northern hemisphere. Set `lat` for a place in the
#>   south.
#> This message is displayed once per session.
#>       period    value  index  unit
#> 1 2024-01-01 4246.801 branas mm·°C
```
