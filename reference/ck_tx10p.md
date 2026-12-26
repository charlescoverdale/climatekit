# Percentage of Cool Days (TX10p)

ETCCDI canonical index TX10p. Percentage of days where daily Tmax falls
below the 10th percentile of the calendar-day distribution from a
reference period (default 1961 to 1990). The threshold is computed using
a 5-day window centred on each calendar day, pooled across the reference
period.

## Usage

``` r
ck_tx10p(
  tmax,
  dates,
  ref_start = 1961L,
  ref_end = 1990L,
  period = "annual",
  bootstrap = FALSE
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

- period:

  Character. Aggregation period: `"annual"` (default) or `"monthly"`.

- bootstrap:

  Logical. If `TRUE`, apply the Zhang (2005) in-base bootstrap
  correction. Default `FALSE` for backward compatibility and speed.

## Value

A data frame with columns `period`, `value`, `index`, and `unit`.

## Details

Thresholds follow the calendar date on a 365-day calendar, as in
climdex.pcic: 29 February uses the threshold of 28 February and is left
out of the reference sample, so other dates keep the same threshold in
leap years.

Set `bootstrap = TRUE` to apply the Zhang et al. (2005) in-base
leave-one-out bootstrap, which removes the self-inclusion bias for years
inside the reference period. The bootstrap is computationally expensive
(roughly N^2 percentile fits for an N-year reference) but is the
canonical climdex.pcic / climpact behaviour and is required for
climate-change attribution work that spans the base.

## Missing data

A missing day is not a dry, frost-free or average day. Every index that
aggregates daily data over a period follows the ETCCDI completeness rule
(Zhang et al. 2011; `max.missing.days` in climdex.pcic): a month with
more than 3 missing days is `NA`, and so is a year with more than 15
missing days or with any month that fails. Seasonal indices need every
month of their season to pass the monthly rule; the heatwave and
cold-wave families and
[`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
need no more than 15 missing days in the year or season. A day is
missing when its value is `NA` or its date is absent from `dates`, so
the partial first and last years of a record are `NA` too. Rows may be
in any order; a missing or repeated date is an error. Use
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

Zhang, X., Hegerl, G. C., Zwiers, F. W., & Kenyon, J. (2005). Avoiding
inhomogeneity in percentile-based indices of temperature extremes.
*Journal of Climate*, 18(11), 1641-1651.
[doi:10.1175/JCLI3366.1](https://doi.org/10.1175/JCLI3366.1) .

## Examples

``` r
set.seed(1)
dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
tmax <- 15 + 10 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
        rnorm(length(dates))
tail(ck_tx10p(tmax, dates))
#>        period     value index unit
#> 26 1986-01-01  7.397260 tx10p    %
#> 27 1987-01-01 10.136986 tx10p    %
#> 28 1988-01-01  7.103825 tx10p    %
#> 29 1989-01-01  9.589041 tx10p    %
#> 30 1990-01-01  7.945205 tx10p    %
#> 31 1991-01-01 12.876712 tx10p    %
```
