# Huglin Heliothermal Index

The Huglin index is used in viticulture to characterise the thermal
potential of a region for grape growing. It is computed over the growing
season (April 1 to September 30 in the Northern Hemisphere; October 1 to
March 31 in the Southern Hemisphere, reported under the year in which it
starts).

## Usage

``` r
ck_huglin(tmin, tmax, dates, lat)
```

## Arguments

- tmin:

  Numeric vector of daily minimum temperatures (degrees C).

- tmax:

  Numeric vector of daily maximum temperatures (degrees C).

- dates:

  Date vector of the same length as `tmin`.

- lat:

  Numeric. Latitude in decimal degrees (used to determine hemisphere and
  day-length coefficient).

## Value

A data frame with columns `period`, `value`, `index`, and `unit`.

## Details

The sum is multiplied by Huglin's day-length coefficient, which depends
on latitude in steps: 1.00 up to 40 degrees, 1.02 up to 42, 1.03 up to
44, 1.04 up to 46, 1.05 up to 48 and 1.06 up to 50. The published table
stops at 50 degrees; beyond it no adjustment is made (1.00), as
documented in the Python package xclim, so values either side of 50
degrees are not comparable.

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

Huglin, P. (1978). Nouveau mode d'evaluation des possibilites
heliothermiques d'un milieu viticole. *Comptes Rendus de l'Academie
d'Agriculture de France*, 64, 1117-1126.

## Examples

``` r
dates <- seq(as.Date("2024-04-01"), as.Date("2024-09-30"), by = "day")
set.seed(42)
tmin <- rnorm(length(dates), mean = 12, sd = 3)
tmax <- tmin + runif(length(dates), 8, 15)
ck_huglin(tmin, tmax, dates, lat = 45)
#>       period    value  index        unit
#> 1 2024-01-01 1976.338 huglin degree-days
```
