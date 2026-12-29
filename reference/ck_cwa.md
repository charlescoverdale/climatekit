# Cold-Wave Amplitude (CWA)

Lowest Tmin in the winter's coldest cold wave, which is the one with the
lowest mean Tmin, the mirror image of
[`ck_hwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwa.md).
`mode = "excess"` gives the largest (threshold - Tmin) on any cold-wave
day, a positive number. Returns `NA` for winters with no cold waves. See
[`ck_cwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwn.md)
for the definition, which is not the ET-SCI one.

## Usage

``` r
ck_cwa(
  tmin,
  dates,
  ref_start = 1961L,
  ref_end = 1990L,
  min_spell = 3L,
  mode = c("absolute", "excess"),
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

- mode:

  One of `"absolute"` (default), the temperature in degrees C, or
  `"excess"`, in degrees below the threshold.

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

## Examples

``` r
set.seed(1)
dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
tmin <- 5 - 8 * cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365) +
        as.numeric(arima.sim(list(ar = 0.7), length(dates), sd = 2))
tail(ck_cwa(tmin, dates, lat = 51))
#>        period      value index unit
#> 27 1986-11-01 -11.364917   cwa   °C
#> 28 1987-11-01 -10.817196   cwa   °C
#> 29 1988-11-01         NA   cwa   °C
#> 30 1989-11-01  -7.761672   cwa   °C
#> 31 1990-11-01  -8.285661   cwa   °C
#> 32 1991-11-01         NA   cwa   °C
```
