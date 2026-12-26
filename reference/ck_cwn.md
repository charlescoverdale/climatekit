# Cold-Wave Number (CWN)

ET-SCI cold-wave family index. Annual count of distinct cold-wave
events, where a cold wave is a span of at least three consecutive days
with daily Tmin below the 10th percentile of the calendar-day
distribution from a reference period (default 1961 to 1990).

## Usage

``` r
ck_cwn(
  tmin,
  dates,
  ref_start = 1961L,
  ref_end = 1990L,
  min_spell = 3L,
  season = c("calendar", "july_june", "winter"),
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

  Integer. Minimum spell length in days (default 3, the ET-SCI
  standard).

- season:

  Character. The period each value covers. `"calendar"` (default) is the
  calendar year. `"july_june"` is the year starting 1 July. `"winter"`
  is the extended winter, November to March in the north and May to
  September in the south (the mirror of the heatwave extended summer):
  only days in it can be part of a cold wave. It keeps a Northern
  Hemisphere winter in one period. Seasons are labelled by their first
  day, so the 2009-10 northern winter is `period` 2009-11-01.

- lat:

  Numeric latitude, needed for `season = "winter"`: its sign picks the
  hemisphere.

## Value

A data frame with columns `period`, `value`, `index`, and `unit`.

## Details

Each cold wave belongs to the season in which it starts and keeps its
full length, so a cold wave running across the end of a season is
counted once. A gap in `dates` breaks a cold wave. A season with more
than 15 missing days is `NA` (see
[`ck_completeness()`](https://charlescoverdale.github.io/climatekit/reference/ck_completeness.md)).

## Examples

``` r
set.seed(1)
dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
tmin <- 5 + 8 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
        rnorm(length(dates))
tail(ck_cwn(tmin, dates))
#>        period value index   unit
#> 26 1986-01-01     0   cwn events
#> 27 1987-01-01     0   cwn events
#> 28 1988-01-01     1   cwn events
#> 29 1989-01-01     0   cwn events
#> 30 1990-01-01     0   cwn events
#> 31 1991-01-01     0   cwn events
```
