# Maximum 5-Day Precipitation

Maximum precipitation total over any 5 consecutive days per period. This
is the ETCCDI **Rx5day** index.

## Usage

``` r
ck_max_5day_precip(precip, dates, period = "annual")
```

## Arguments

- precip:

  Numeric vector of daily precipitation (mm).

- dates:

  Date vector of the same length as `precip`.

- period:

  Character. Aggregation period: `"annual"` (default) or `"monthly"`.

## Value

A data frame with columns `period`, `value`, `index`, and `unit`.

## Details

A five-day total belongs to the period that holds its last day, the
ETCCDI definition (Zhang et al. 2011), so a storm that crosses a month
or year end counts in full in the later period. Totals that include a
missing day are left out. By default `climdex.rx5day()` in climdex.pcic
assigns each total to its middle day instead; it agrees with this
function when called with `center.mean.on.last.day = TRUE`.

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
precip <- ifelse(runif(length(dates)) < 0.4,
                 rgamma(length(dates), shape = 0.8, rate = 0.15), 0)
ck_max_5day_precip(precip, dates)
#>       period    value           index unit
#> 1 2023-01-01 55.04279 max_5day_precip   mm
#> 2 2024-01-01 46.02655 max_5day_precip   mm
```
