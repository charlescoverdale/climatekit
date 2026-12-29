# Growing Season Length

Compute the growing season length (GSL) following the ETCCDI definition:
the number of days between the first span of at least 6 consecutive days
with daily mean temperature above 5 degrees C and the first span after
mid-year of at least 6 consecutive days with daily mean temperature
below 5 degrees C.

## Usage

``` r
ck_growing_season(tavg, dates, lat = 50)
```

## Arguments

- tavg:

  Numeric vector of daily mean temperatures (degrees C).

- dates:

  Date vector of the same length as `tavg`.

- lat:

  Numeric. Latitude in decimal degrees, used to determine the hemisphere
  and so the GSL year. Default 50 (Northern Hemisphere).

## Value

A data frame with columns `period`, `value`, `index`, and `unit`.

## Details

In the Northern Hemisphere (`lat >= 0`) the GSL year is the calendar
year: the start is searched from 1 January and the end from 1 July. In
the Southern Hemisphere (`lat < 0`) the GSL year runs from 1 July to 30
June: the start is searched from 1 July and the end from 1 January of
the following year. The `period` column gives the first day of each GSL
year (1 January in the north, 1 July in the south), so a Southern
Hemisphere period of 2001-07-01 is the season from 1 July 2001 to 30
June 2002. If no cold spell ends the season, it runs to the end of the
GSL year.

## Missing data

A missing day (an `NA` in `tavg`, or a day absent from `dates`) counts
as neither warm nor cold, so it breaks any spell it falls in, as in
climdex.pcic. A GSL year with more than 15 missing days, or with a month
missing more than 3, returns `NA`, the ETCCDI annual completeness rule.
Days of the GSL year outside the record count as missing, so partial
years at either end of a record return `NA`.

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

Zhang, X. et al. (2011). Indices for monitoring changes in extremes
based on daily temperature and precipitation data. *WIREs Climate
Change*, 2(6), 851-870.
[doi:10.1002/wcc.147](https://doi.org/10.1002/wcc.147)

## Examples

``` r
dates <- as.Date("2024-01-01") + 0:364
tavg <- sin(seq(0, 2 * pi, length.out = 365)) * 15 + 5
ck_growing_season(tavg, dates)
#>       period value          index unit
#> 1 2024-01-01   182 growing_season days

# Southern Hemisphere: the GSL year runs from 1 July to 30 June
dates_sh <- seq(as.Date("2001-07-01"), as.Date("2002-06-30"), by = "day")
doy <- as.integer(format(dates_sh, "%j"))
tavg_sh <- 12 + 10 * cos(2 * pi * (doy - 15) / 365)
ck_growing_season(tavg_sh, dates_sh, lat = -35)
#>       period value          index unit
#> 1 2001-07-01   273 growing_season days
```
