# Total Wet-Day Precipitation (PRCPTOT)

Annual or monthly total precipitation in wet days, where a wet day is a
day with precipitation at or above `wet_day_threshold` mm (default 1 mm,
the ETCCDI standard). This is the canonical ETCCDI 'PRCPTOT' definition
(Alexander et al. 2006; Zhang et al. 2011).

## Usage

``` r
ck_total_precip(precip, dates, period = "annual", wet_day_threshold = 1)
```

## Arguments

- precip:

  Numeric vector of daily precipitation (mm).

- dates:

  Date vector of the same length as `precip`.

- period:

  Character. Aggregation period: `"annual"` (default) or `"monthly"`.

- wet_day_threshold:

  Numeric (mm). Days with precipitation strictly below this threshold
  are excluded from the sum. Default 1.

## Value

A data frame with columns `period`, `value`, `index`, and `unit`.

## Details

Sub-threshold trace amounts are excluded. Pass `wet_day_threshold = 0`
to recover the previous behaviour of summing all daily values.

A missing day is not a dry day. A month with more than 3 missing days is
`NA`, and so is a year with more than 15 or with any month that fails:
the ETCCDI completeness rule (Zhang et al. 2011), as in climdex.pcic. A
day is missing when its value is `NA` or its date is absent from
`dates`, so a partial first or last year of a record is `NA` too.

## References

ETCCDI. Climate change indices: definitions of the 27 core indices.
<https://etccdi.pacificclimate.org/list_27_indices.shtml>

## Examples

``` r
set.seed(1)
dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
precip <- rgamma(length(dates), shape = 0.5, rate = 0.2)
ck_total_precip(precip, dates)
#>       period    value        index unit
#> 1 2023-01-01 859.5446 total_precip   mm
#> 2 2024-01-01 896.4499 total_precip   mm

# A year with more than 15 missing days has no total
precip[1:20] <- NA
ck_total_precip(precip, dates)
#>       period    value        index unit
#> 1 2023-01-01       NA total_precip   mm
#> 2 2024-01-01 896.4499 total_precip   mm
```
