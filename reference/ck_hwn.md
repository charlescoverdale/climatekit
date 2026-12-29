# Heatwave Number (HWN)

ET-SCI heatwave family index. Annual count of distinct heatwave events,
where a heatwave is a span of at least three consecutive days with daily
Tmax above the 90th percentile of the calendar-day distribution from a
reference period (default 1961 to 1990).

## Usage

``` r
ck_hwn(
  tmax,
  dates,
  ref_start = 1961L,
  ref_end = 1990L,
  min_spell = 3L,
  season = c("calendar", "july_june", "summer"),
  lat = NULL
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

  Integer. Minimum spell length in days (default 3, the ET-SCI
  standard).

- season:

  Character. The period each value covers. `"calendar"` (default) is the
  calendar year. `"july_june"` is the year starting 1 July, which keeps
  a Southern Hemisphere summer in one period. `"summer"` is the extended
  summer of Perkins and Alexander (2013) and climpact, May to September
  in the north and November to March in the south: only days in it can
  be part of a heatwave, as in climpact. Seasons are labelled by their
  first day, so the 2019-20 southern summer is `period` 2019-11-01.

- lat:

  Numeric latitude, needed for `season = "summer"`: its sign picks the
  hemisphere.

## Value

A data frame with columns `period`, `value`, `index`, and `unit`.

## Details

This is the definition based on daily maximum temperature. Perkins and
Alexander (2013) also define heatwaves by daily minimum temperature and
by the Excess Heat Factor. climpact computes all three, and
[`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
gives the Excess Heat Factor here.

Each heatwave belongs to the season in which it starts and keeps its
full length, so a heatwave running across the end of a season is counted
once. A gap in `dates` breaks a heatwave. A season with more than 15
missing days is `NA` (see
[`ck_completeness()`](https://charlescoverdale.github.io/climatekit/reference/ck_completeness.md)).

## Comparison with climpact

`season = "summer"` follows climpact's definition of HWN, HWF and HWD,
as does `mode = "absolute"` for HWM and HWA. Values can still differ,
because climpact takes its percentiles over a 15-day window (5 days
here), counts the last day or two of a heatwave that began before the
season, and cuts a heatwave that outlasts the season 14 days after its
end.

## References

Perkins, S. E., & Alexander, L. V. (2013). On the measurement of heat
waves. *Journal of Climate*, 26(13), 4500-4517.
[doi:10.1175/JCLI-D-12-00383.1](https://doi.org/10.1175/JCLI-D-12-00383.1)

## Examples

``` r
set.seed(1)
dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
tmax <- 15 + 10 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
        rnorm(length(dates))
tail(ck_hwn(tmax, dates))
#>        period value index   unit
#> 26 1986-01-01     0   hwn events
#> 27 1987-01-01     1   hwn events
#> 28 1988-01-01     0   hwn events
#> 29 1989-01-01     0   hwn events
#> 30 1990-01-01     0   hwn events
#> 31 1991-01-01     1   hwn events

# Southern Hemisphere extended summers (November to March)
tail(ck_hwn(tmax, dates, season = "summer", lat = -34))
#>        period value index   unit
#> 27 1986-11-01     0   hwn events
#> 28 1987-11-01     1   hwn events
#> 29 1988-11-01     0   hwn events
#> 30 1989-11-01     0   hwn events
#> 31 1990-11-01     0   hwn events
#> 32 1991-11-01    NA   hwn events
```
