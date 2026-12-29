# Warm Spell Days (Series-Quantile Approximation)

Count the number of days in warm spells, where a warm spell is defined
as at least six consecutive days with Tmax above the `threshold`
quantile of the full input series. This is a quick approximation driven
by a single series-wide quantile, and does not require a reference
period. A spell can cross a month or year end, and each day counts in
the period it falls in.

## Usage

``` r
ck_warm_spell(tmax, dates, threshold = 0.9, period = "annual")
```

## Arguments

- tmax:

  Numeric vector of daily maximum temperatures (degrees C).

- dates:

  Date vector of the same length as `tmax`.

- threshold:

  Numeric. Quantile threshold (default 0.9, i.e. 90th percentile).

- period:

  Character. Aggregation period: `"annual"` (default) or `"monthly"`.

## Value

A data frame with columns `period`, `value`, `index`, and `unit`.

## Details

For the canonical ETCCDI WSDI definition (1961-1990 calendar-day base,
six-day spell rule), use
[`ck_wsdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_wsdi.md).

The quantile is estimated with the Hyndman and Fan type 8 estimator,
matching every other percentile in `climatekit`. Before v0.2.1 this
function alone used R's default type 7. The two estimators differ by
order 1/n, so counts rarely change on multi-year daily series.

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
dates <- as.Date("2024-01-01") + 0:364
set.seed(42)
tmax <- rnorm(365, mean = 20, sd = 5)
ck_warm_spell(tmax, dates)
#>       period value      index unit
#> 1 2024-01-01     0 warm_spell days
```
