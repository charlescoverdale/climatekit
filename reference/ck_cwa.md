# Cold-Wave Amplitude (CWA)

Peak intensity of the year's cold waves. `mode = "excess"` (default)
gives the largest (threshold - Tmin) on any cold-wave day, a positive
number. `mode = "absolute"` gives the lowest Tmin in the coldest cold
wave, which is the one with the lowest mean Tmin, the mirror image of
[`ck_hwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwa.md).
Returns `NA` for years with no cold waves.

## Usage

``` r
ck_cwa(
  tmin,
  dates,
  ref_start = 1961L,
  ref_end = 1990L,
  min_spell = 3L,
  mode = c("excess", "absolute"),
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

- mode:

  One of `"excess"` (default), in degrees below the threshold, or
  `"absolute"`, in degrees C.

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

## Examples

``` r
set.seed(1)
dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
tmin <- 5 + 8 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
        rnorm(length(dates))
tail(ck_cwa(tmin, dates))
#>        period     value index unit
#> 26 1986-01-01        NA   cwa   °C
#> 27 1987-01-01        NA   cwa   °C
#> 28 1988-01-01 0.5085637   cwa   °C
#> 29 1989-01-01        NA   cwa   °C
#> 30 1990-01-01        NA   cwa   °C
#> 31 1991-01-01        NA   cwa   °C
```
