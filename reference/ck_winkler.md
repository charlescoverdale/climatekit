# Winkler Index

The Winkler index (also called growing degree days for viticulture)
accumulates daily mean temperature above 10 degrees C during the growing
season: April to October in the Northern Hemisphere, October to April in
the Southern Hemisphere. Amerine and Winkler (1944) defined it for
California; the southern season mirrors theirs. It spans two calendar
years and is reported under the year in which it starts.

## Usage

``` r
ck_winkler(tavg, dates, lat = 50)
```

## Arguments

- tavg:

  Numeric vector of daily average temperatures (degrees C).

- dates:

  Date vector of the same length as `tavg`.

- lat:

  Numeric. Latitude in decimal degrees, used to select the growing
  season. Default 50 (Northern Hemisphere).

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

Amerine, M. A., & Winkler, A. J. (1944). Composition and quality of
musts and wines of California grapes. *Hilgardia*, 15(6), 493-675.
[doi:10.3733/hilg.v15n06p493](https://doi.org/10.3733/hilg.v15n06p493)

## Examples

``` r
dates <- seq(as.Date("2024-04-01"), as.Date("2024-10-31"), by = "day")
set.seed(42)
tavg <- rnorm(length(dates), mean = 18, sd = 4)
ck_winkler(tavg, dates)
#>       period    value   index        unit
#> 1 2024-01-01 1689.349 winkler degree-days
```
