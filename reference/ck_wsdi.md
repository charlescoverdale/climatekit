# Warm Spell Duration Index (WSDI)

ETCCDI canonical index WSDI. Annual count of days in spans of at least
six consecutive days where daily Tmax exceeds the 90th percentile of the
calendar-day distribution from a reference period (default 1961 to
1990). The threshold is computed using a 5-day window centred on each
calendar day, pooled across the reference period. Annual aggregation
only.

## Usage

``` r
ck_wsdi(
  tmax,
  dates,
  ref_start = 1961L,
  ref_end = 1990L,
  min_spell = 6L,
  span_years = TRUE
)
```

## Arguments

- tmax:

  Numeric vector of daily maximum temperatures (degrees C).

- dates:

  Date vector of the same length as `tmax`. Must contain data covering
  the reference period.

- ref_start, ref_end:

  Integer. Reference period boundary years (inclusive). Defaults to 1961
  and 1990.

- min_spell:

  Integer. Minimum spell length in days (default 6, the ETCCDI
  standard).

- span_years:

  Logical. If `TRUE` (default), a spell that crosses 31 December counts
  in full in the year in which it ends. If `FALSE`, spells are cut at 31
  December.

## Value

A data frame with columns `period`, `value`, `index`, and `unit`.

## Spells across the year end

A spell belongs to the year in which it ends. That is the rule of the
RClimDex manual (Zhang and Yang 2004, Appendix C): a cold spell from 31
December 2000 to 6 January 2001 is counted towards 2001, so it adds
seven days to 2001 and none to 2000. A spell still running on the last
day of the record counts as ending there. A year wholly inside a longer
spell is `NA`, because no spell ends in it.

climdex.pcic does not have this rule. By default it cuts spells at 31
December, which `span_years = FALSE` reproduces: each side then needs
six days of its own. With `spells.can.span.years = TRUE` it keeps the
spell and gives each year the days that fall in it.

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

Zhang, X. et al. (2011). Indices for monitoring changes in extremes
based on daily temperature and precipitation data. *WIREs Climate
Change*, 2(6), 851-870.
[doi:10.1002/wcc.147](https://doi.org/10.1002/wcc.147)

Zhang, X., & Yang, F. (2004). *RClimDex (1.0) User Manual*. Climate
Research Branch, Environment Canada, Downsview, Ontario.
<https://etccdi.pacificclimate.org/RClimDex/RClimDexUserManual.doc>

## Examples

``` r
set.seed(1)
dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
tmax <- 15 + 10 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
        rnorm(length(dates))
tail(ck_wsdi(tmax, dates))
#>        period value index unit
#> 26 1986-01-01     0  wsdi days
#> 27 1987-01-01     0  wsdi days
#> 28 1988-01-01     0  wsdi days
#> 29 1989-01-01     0  wsdi days
#> 30 1990-01-01     0  wsdi days
#> 31 1991-01-01     0  wsdi days
```
