# Heatwave Amplitude (HWA)

Peak intensity of the year's heatwaves. `mode = "excess"` (default)
gives the largest (Tmax - threshold) on any heatwave day.
`mode = "absolute"` gives the ET-SCI index, the highest Tmax in the
hottest heatwave, which is the one with the highest mean Tmax (Perkins
and Alexander 2013), as climpact does. A hotter day in a heatwave with a
lower mean does not count. Returns `NA` for years with no heatwaves.

## Usage

``` r
ck_hwa(
  tmax,
  dates,
  ref_start = 1961L,
  ref_end = 1990L,
  min_spell = 3L,
  mode = c("excess", "absolute"),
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

- mode:

  One of `"excess"` (default), in degrees above the threshold, or
  `"absolute"`, the ET-SCI definition in degrees C.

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
tail(ck_hwa(tmax, dates))
#>        period     value index unit
#> 26 1986-01-01        NA   hwa   °C
#> 27 1987-01-01 0.7728518   hwa   °C
#> 28 1988-01-01        NA   hwa   °C
#> 29 1989-01-01        NA   hwa   °C
#> 30 1990-01-01        NA   hwa   °C
#> 31 1991-01-01 0.7418877   hwa   °C
```
