# Heat Index

Compute the heat index (apparent temperature) using the Rothfusz
regression equation used by the US National Weather Service, with its
adjustments for very dry and very humid air. As in the NWS procedure, a
simpler formula is used, without adjustment, when it gives less than 80
degrees F (26.7 degrees C). Below 40 degrees F (4.4 degrees C) the heat
index is the air temperature, the rule in the version of the algorithm
published with the NCAR Command Language.

## Usage

``` r
ck_heat_index(tavg, humidity)
```

## Arguments

- tavg:

  Numeric vector of temperatures (degrees C).

- humidity:

  Numeric vector of relative humidity (percent, 0-100).

## Value

A data frame with columns `value`, `index`, and `unit`.

## Details

The NWS says that the regression does not hold in extreme heat and
humidity, beyond the data behind it, and its chart stops at 137 degrees
F (58.3 degrees C). Take higher values as a sign of danger, not a
measurement.

## References

Rothfusz, L. P. (1990). The heat index "equation" (or, more than you
ever wanted to know about heat index). NWS Southern Region Technical
Attachment SR 90-23.

National Weather Service. The heat index equation.
<https://www.wpc.ncep.noaa.gov/html/heatindex_equation.shtml>

NCAR Command Language. heat_index_nws.
<https://www.ncl.ucar.edu/Document/Functions/Contributed/heat_index_nws.shtml>

## Examples

``` r
ck_heat_index(tavg = c(30, 35, 40), humidity = c(60, 70, 50))
#>      value      index unit
#> 1 32.83203 heat_index   °C
#> 2 50.34058 heat_index   °C
#> 3 54.76795 heat_index   °C
```
