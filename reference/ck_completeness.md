# Data completeness by period

Counts the missing days in each year or month of a daily series and says
whether the period passes the completeness rule that every
period-aggregated `climatekit` index applies.

## Usage

``` r
ck_completeness(x, dates, period = "annual")
```

## Arguments

- x:

  Numeric vector of daily values.

- dates:

  Date vector of the same length as `x`.

- period:

  Character. `"annual"` (default) or `"monthly"`.

## Value

A data frame with columns `period`, `n_days` (days in the calendar
period), `n_missing` and `complete`. A year with 15 or fewer missing
days is still not complete if more than 3 fall in one month.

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
`ck_completeness()` to see which periods pass, and
`options(climatekit.missing = "ignore")` to compute over whatever days
are present, as `climatekit` did before 0.3.0 (a period with no data at
all is still `NA`).
[`ck_spi()`](https://charlescoverdale.github.io/climatekit/reference/ck_spi.md)
and
[`ck_spei()`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md)
always need complete months, because a partial monthly total cannot be
fitted.

## References

Zhang, X., Alexander, L., Hegerl, G. C., Jones, P., Klein Tank, A.,
Peterson, T. C., Trewin, B., & Zwiers, F. W. (2011). Indices for
monitoring changes in extremes based on daily temperature and
precipitation data. *WIREs Climate Change*, 2(6), 851-870.
[doi:10.1002/wcc.147](https://doi.org/10.1002/wcc.147)

## Examples

``` r
dates <- seq(as.Date("2020-01-01"), as.Date("2021-12-31"), by = "day")
tmin <- rep(1, length(dates))
tmin[1:40] <- NA # 40 days missing in 2020
ck_completeness(tmin, dates)
#>       period n_days n_missing complete
#> 1 2020-01-01    366        40    FALSE
#> 2 2021-01-01    365         0     TRUE
ck_completeness(tmin, dates, period = "monthly")[1:3, ]
#>       period n_days n_missing complete
#> 1 2020-01-01     31        31    FALSE
#> 2 2020-02-01     29         9    FALSE
#> 3 2020-03-01     31         0     TRUE
```
