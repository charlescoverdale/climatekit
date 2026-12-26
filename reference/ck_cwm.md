# Cold-Wave Magnitude (CWM)

Mean intensity of the year's cold waves. `mode = "excess"` (default)
gives the mean of (threshold - Tmin) over all cold-wave days, a positive
number. `mode = "absolute"` gives the mean over cold waves of each one's
mean Tmin, the mirror image of
[`ck_hwm()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwm.md).
Returns `NA` for years with no cold waves.

## Usage

``` r
ck_cwm(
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
tail(ck_cwm(tmin, dates))
#>        period     value index unit
#> 26 1986-01-01        NA   cwm   °C
#> 27 1987-01-01        NA   cwm   °C
#> 28 1988-01-01 0.2670737   cwm   °C
#> 29 1989-01-01        NA   cwm   °C
#> 30 1990-01-01        NA   cwm   °C
#> 31 1991-01-01        NA   cwm   °C
```
