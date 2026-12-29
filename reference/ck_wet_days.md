# Maximum Consecutive Wet Days

Maximum number of consecutive days with precipitation at or above a
threshold. This is the ETCCDI **CWD** index.

## Usage

``` r
ck_wet_days(precip, dates, threshold = 1, period = "annual", span_years = TRUE)
```

## Arguments

- precip:

  Numeric vector of daily precipitation (mm).

- dates:

  Date vector of the same length as `precip`.

- threshold:

  Numeric. Wet day threshold in mm (default 1).

- period:

  Character. Aggregation period: `"annual"` (default) or `"monthly"`.

- span_years:

  Logical. If `TRUE` (default), an annual value counts the whole of a
  spell that began in an earlier year. If `FALSE`, spells are cut at 31
  December.

## Value

A data frame with columns `period`, `value`, `index`, and `unit`.

## Details

Note: the same letters CWD also denote the **cold-wave duration** index,
which is unrelated and is implemented in
[`ck_cwd()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwd.md).
In
[`ck_compute()`](https://charlescoverdale.github.io/climatekit/reference/ck_compute.md)
the name `"cwd"` resolves to cold-wave duration, not to this function;
use `"wet_days"` or the unambiguous alias `"consecutive_wet_days"` for
consecutive wet days.

## Spells across the year end

A wet spell belongs to the year in which it ends and keeps its full
length, the rule of the RClimDex manual (Zhang and Yang 2004, Appendix
C) and the default in climdex.pcic (`spells.can.span.years = TRUE`), so
a value can exceed 366 days. A spell still running on the last day of
the record counts as ending there. A year that is wet throughout, inside
a longer spell, is `NA` because no spell ends in it. Use
`span_years = FALSE` to count only days within the year, as `climatekit`
did before 0.3.0. Monthly values always count days within the month.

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
ck_wet_days(precip, dates)
#>       period value    index unit
#> 1 2023-01-01     5 wet_days days
#> 2 2024-01-01     7 wet_days days
```
