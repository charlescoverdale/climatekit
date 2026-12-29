# Heatwave Magnitude (HWM)

Average temperature of the summer's heatwaves, the ET-SCI index
Tx90-HWM: the mean over heatwaves of each one's mean Tmax, so a short
heatwave counts as much as a long one. Returns `NA` for summers with no
heatwaves. See
[`ck_hwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwn.md)
for the heatwave definition.

## Usage

``` r
ck_hwm(
  tmax,
  dates,
  ref_start = 1961L,
  ref_end = 1990L,
  min_spell = 3L,
  mode = c("absolute", "excess"),
  season = c("summer", "calendar", "july_june"),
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

  One of `"absolute"` (default), the ET-SCI definition, or `"excess"`,
  in degrees above the threshold. Both are in degrees C.

- season:

  Character. The part of the year searched. `"summer"` (default) is the
  ET-SCI extended summer: May to September in the north, November to
  March in the south. `"calendar"` and `"july_june"` search the whole
  year, from 1 January or from 1 July. They count unusually warm spells
  at any time of year, including mild spells in winter, and are not
  ET-SCI indices. Seasons are labelled by their first day, so the
  2019-20 southern summer is `period` 2019-11-01.

- lat:

  Numeric latitude, needed for `season = "summer"`: its sign picks the
  hemisphere.

## Value

A data frame with columns `period`, `value`, `index`, and `unit`.

## Details

`mode = "excess"` gives the mean of (Tmax - threshold) over all heatwave
days instead. It is useful for comparing places with different climates,
but it is not the ET-SCI index.

## Which days count

With `season = "summer"`, a heatwave counts if any of its days falls in
the season. The days before the season are left out, and so are those
more than 14 days after its end, as in climpact. With `"calendar"` and
`"july_june"`, a heatwave belongs to the year in which it starts and
keeps its full length. A gap in `dates` breaks a heatwave. A season with
more than 15 missing days is `NA` (see
[`ck_completeness()`](https://charlescoverdale.github.io/climatekit/reference/ck_completeness.md)).

## Comparison with climpact

The definitions are those of the climpact user guide, Appendix D.1. The
five heatwave indices equal those of climpact's own code in every summer
at New York (1950 to 2024), Melbourne (1900 to 2014) and Adelaide (1955
to 2025), with one exception. climpact drops 29 February, so a heatwave
of 27 to 29 February 1972 at Adelaide has only two days there and does
not count. climpact also leaves a summer missing when days are missing
elsewhere in its calendar year.

## References

Perkins, S. E., & Alexander, L. V. (2013). On the measurement of heat
waves. *Journal of Climate*, 26(13), 4500-4517.
[doi:10.1175/JCLI-D-12-00383.1](https://doi.org/10.1175/JCLI-D-12-00383.1)

Climpact user guide, Appendix D: heatwave calculations.
<https://github.com/ARCCSS-extremes/climpact/blob/master/www/user_guide/Climpact_user_guide.md>

## Examples

``` r
set.seed(1)
dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
tmax <- 15 - 10 * cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365) +
        as.numeric(arima.sim(list(ar = 0.7), length(dates), sd = 2))
tail(ck_hwm(tmax, dates, lat = 51))
#>        period    value index unit
#> 26 1986-05-01 21.53168   hwm   °C
#> 27 1987-05-01 27.75611   hwm   °C
#> 28 1988-05-01 29.75396   hwm   °C
#> 29 1989-05-01 29.40061   hwm   °C
#> 30 1990-05-01 26.22819   hwm   °C
#> 31 1991-05-01       NA   hwm   °C
```
