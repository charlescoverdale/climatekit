# Cold-Wave Number (CWN)

Number of cold waves in each winter, where a cold wave is a run of at
least three days with daily Tmin below the 10th percentile for the
calendar day, taken over a 15-day window in a reference period (default
1961 to 1990). Winter is November to March in the north and May to
September in the south, so `lat` is needed.

## Usage

``` r
ck_cwn(
  tmin,
  dates,
  ref_start = 1961L,
  ref_end = 1990L,
  min_spell = 3L,
  season = c("winter", "calendar", "july_june"),
  lat = NULL
)
```

## Arguments

- tmin:

  Numeric vector of daily minimum temperatures (degrees C).

- dates:

  Date vector of the same length as `tmax`. Must contain data covering
  the reference period.

- ref_start, ref_end:

  Integer. Reference period boundary years (inclusive). Defaults to 1961
  and 1990.

- min_spell:

  Integer. Minimum spell length in days (default 3, as for heatwaves).

- season:

  Character. The part of the year searched. `"winter"` (default) is
  November to March in the north and May to September in the south, the
  mirror of the heatwave summer. `"calendar"` and `"july_june"` search
  the whole year, from 1 January or from 1 July, and so count unusually
  cool spells in summer too. Seasons are labelled by their first day, so
  the 2009-10 northern winter is `period` 2009-11-01.

- lat:

  Numeric latitude, needed for `season = "winter"`: its sign picks the
  hemisphere.

## Value

A data frame with columns `period`, `value`, `index`, and `unit`.

## Details

This is the heatwave definition of
[`ck_hwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwn.md)
turned round. It is not the ET-SCI cold wave, which is defined by the
Excess Cold Factor of Nairn and Fawcett (2013) and computed by climpact.

With `season = "winter"`, a cold wave counts if any of its days falls in
the season; days before the season, and those more than 14 days after
its end, are left out. With `"calendar"` and `"july_june"`, a cold wave
belongs to the year in which it starts and keeps its full length. A gap
in `dates` breaks a cold wave. A season with more than 15 missing days
is `NA` (see
[`ck_completeness()`](https://charlescoverdale.github.io/climatekit/reference/ck_completeness.md)).

## References

Nairn, J. R., & Fawcett, R. J. B. (2013). Defining heatwaves: heatwave
defined as a heat-impact event servicing all community and business
sectors in Australia. *CAWCR Technical Report No. 060*.

## Examples

``` r
set.seed(1)
dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
tmin <- 5 - 8 * cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365) +
        as.numeric(arima.sim(list(ar = 0.7), length(dates), sd = 2))
tail(ck_cwn(tmin, dates, lat = 51))
#>        period value index   unit
#> 27 1986-11-01     1   cwn events
#> 28 1987-11-01     2   cwn events
#> 29 1988-11-01     0   cwn events
#> 30 1989-11-01     2   cwn events
#> 31 1990-11-01     4   cwn events
#> 32 1991-11-01    NA   cwn events
```
