# Excess Heat Factor (EHF, Nairn & Fawcett 2013)

Annual summary of the daily Excess Heat Factor heatwave intensity
metric. EHF combines a 3-day mean daily temperature anomaly above the
95th percentile of the reference period with an acclimatisation term
(3-day mean minus previous 30-day mean). A positive EHF indicates
heatwave conditions; larger values indicate more severe or
less-acclimatised events. This is the operational heatwave metric used
by the Australian Bureau of Meteorology.

## Usage

``` r
ck_ehf(
  tmax,
  tmin,
  dates,
  ref_start = 1961L,
  ref_end = 1990L,
  stat = c("max", "n_positive", "sum_positive"),
  season = c("calendar", "july_june")
)
```

## Arguments

- tmax:

  Numeric vector of daily maximum temperatures (degrees C).

- tmin:

  Numeric vector of daily minimum temperatures (degrees C).

- dates:

  Date vector of the same length as `tmax`. Must contain data covering
  the reference period.

- ref_start, ref_end:

  Integer. Reference period boundary years (inclusive). Defaults to 1961
  and 1990.

- stat:

  One of `"max"`, `"n_positive"`, or `"sum_positive"`.

- season:

  Character. `"calendar"` (default) summarises calendar years.
  `"july_june"` summarises years starting 1 July, the Australian
  heatwave season, so a southern summer is not split at 31 December;
  `period` is then the 1 July on which the year starts.

## Value

A data frame with columns `period`, `value`, `index`, and `unit`.

## Details

Each day's EHF uses the mean of that day and the two before it. Nairn
and Fawcett (2013) label the same three days by the first of them, so
their dates are two days earlier. Their reference period is 1971 to
2000; the default here is 1961 to 1990.

The mean temperature of a day is that of its maximum and its minimum, as
in climpact. Nairn and Fawcett average the maximum with the minimum of
the night after it, which Australian records date to the next day. For
that, pass `tmin = pmin(c(tmin[-1], NA), tmax)` with one row for every
day. The [`pmin()`](https://rdrr.io/r/base/Extremes.html) is for the
rare night that is warmer than the day before it. At Adelaide Airport
the yearly sum is then 6 percent lower on average.

Three annual summaries are exposed via the `stat` argument:

- `"max"` (default): peak EHF in the year. Strongest single-day
  intensity.

- `"n_positive"`: count of days with `EHF > 0`. This is fewer than the
  number of days in heatwaves: each value covers three days, so climpact
  also counts the two days before the first.

- `"sum_positive"`: sum of EHF on days with `EHF > 0`. A
  severity-weighted total.

EHF needs all three days of the 3-day mean, so one missing day leaves
three days without EHF; the 30-day mean uses the days available. A year
with more than 15 days of missing EHF is `NA`. EHF also needs the 32
preceding days, so the first year of a record is usually `NA` and a
record of fewer than 33 days is an error.

## References

Nairn, J. R., & Fawcett, R. J. B. (2013). Defining heatwaves: heatwave
defined as a heat-impact event servicing all community and business
sectors in Australia. *CAWCR Technical Report No. 060*.

Perkins, S. E., & Alexander, L. V. (2013). On the measurement of heat
waves. *Journal of Climate*, 26(13), 4500-4517.
[doi:10.1175/JCLI-D-12-00383.1](https://doi.org/10.1175/JCLI-D-12-00383.1)
.

## Examples

``` r
set.seed(1)
dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
s <- 2 * pi * as.integer(format(dates, "%j")) / 365
tmax <- 20 + 10 * sin(s) + rnorm(length(dates))
tmin <- 10 +  8 * sin(s) + rnorm(length(dates))
tail(ck_ehf(tmax, tmin, dates))
#>        period     value   index unit
#> 26 1986-01-01 0.5258570 ehf_max °C^2
#> 27 1987-01-01 0.4771864 ehf_max °C^2
#> 28 1988-01-01 0.3107052 ehf_max °C^2
#> 29 1989-01-01 1.6303299 ehf_max °C^2
#> 30 1990-01-01 0.6692313 ehf_max °C^2
#> 31 1991-01-01 1.2386427 ehf_max °C^2
```
