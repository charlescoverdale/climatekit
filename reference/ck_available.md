# List All Available Climate Indices

Returns a data frame listing every index that `climatekit` can compute,
along with its category, unit, and a short description.

## Usage

``` r
ck_available()
```

## Value

A data frame with columns `index`, `category`, `unit`, and
`description`.

## Examples

``` r
ck_available()
#>                  index      category          unit
#> 1           frost_days   temperature          days
#> 2             ice_days   temperature          days
#> 3          summer_days   temperature          days
#> 4      tropical_nights   temperature          days
#> 5                  txx   temperature            °C
#> 6                  tnx   temperature            °C
#> 7                  txn   temperature            °C
#> 8                  tnn   temperature            °C
#> 9                tx10p   temperature             %
#> 10               tn10p   temperature             %
#> 11               tx90p   temperature             %
#> 12               tn90p   temperature             %
#> 13                wsdi   temperature          days
#> 14                csdi   temperature          days
#> 15       diurnal_range   temperature            °C
#> 16      growing_season   temperature          days
#> 17                 hwn   temperature        events
#> 18                 hwf   temperature          days
#> 19                 hwd   temperature          days
#> 20                 hwm   temperature            °C
#> 21                 hwa   temperature            °C
#> 22                 ehf   temperature          °C^2
#> 23 heating_degree_days   temperature   degree-days
#> 24 cooling_degree_days   temperature   degree-days
#> 25 growing_degree_days   temperature   degree-days
#> 26        total_precip precipitation            mm
#> 27            dry_days precipitation          days
#> 28            wet_days precipitation          days
#> 29        heavy_precip precipitation          days
#> 30   very_heavy_precip precipitation          days
#> 31     max_1day_precip precipitation            mm
#> 32     max_5day_precip precipitation            mm
#> 33    precip_intensity precipitation        mm/day
#> 34                r95p precipitation            mm
#> 35                r99p precipitation            mm
#> 36                 spi       drought dimensionless
#> 37                spei       drought dimensionless
#> 38                 pet       drought            mm
#> 39              pet_pm       drought            mm
#> 40              huglin  agroclimatic   degree-days
#> 41             winkler  agroclimatic   degree-days
#> 42              branas  agroclimatic         mm·°C
#> 43         first_frost  agroclimatic   day of year
#> 44          last_frost  agroclimatic   day of year
#> 45          heat_index       comfort            °C
#> 46             humidex       comfort      unitless
#> 47          wind_chill       comfort            °C
#>                                                                                                 description
#> 1                                                                            Count of days where Tmin < 0°C
#> 2                                                                            Count of days where Tmax < 0°C
#> 3                                                                           Count of days where Tmax > 25°C
#> 4                                                                           Count of days where Tmin > 20°C
#> 5                                                      Annual or monthly maximum of daily Tmax (ETCCDI TXx)
#> 6                                       Annual or monthly maximum of daily Tmin (ETCCDI TNx, warmest night)
#> 7                                         Annual or monthly minimum of daily Tmax (ETCCDI TXn, coldest day)
#> 8                                       Annual or monthly minimum of daily Tmin (ETCCDI TNn, coldest night)
#> 9                           Percentage of cool days (ETCCDI TX10p, Tmax below calendar-day 10th percentile)
#> 10                        Percentage of cool nights (ETCCDI TN10p, Tmin below calendar-day 10th percentile)
#> 11                          Percentage of warm days (ETCCDI TX90p, Tmax above calendar-day 90th percentile)
#> 12                        Percentage of warm nights (ETCCDI TN90p, Tmin above calendar-day 90th percentile)
#> 13                            Warm spell duration index (ETCCDI WSDI, 1961-1990 calendar-day Tmax 90p base)
#> 14                            Cold spell duration index (ETCCDI CSDI, 1961-1990 calendar-day Tmin 10p base)
#> 15                                                               Mean daily temperature range (Tmax - Tmin)
#> 16                                              Growing season length (ETCCDI: 6-day spells of Tmean > 5°C)
#> 17 Number of summer heatwaves (ET-SCI HWN; Tmax above the calendar-day 90th percentile for at least 3 days)
#> 18                                                          Number of days in summer heatwaves (ET-SCI HWF)
#> 19                                                       Length of the longest summer heatwave (ET-SCI HWD)
#> 20       Mean temperature of summer heatwaves: the mean over heatwaves of each one's mean Tmax (ET-SCI HWM)
#> 21                              Highest Tmax in the summer heatwave with the highest mean Tmax (ET-SCI HWA)
#> 22                                Excess Heat Factor, the Bureau of Meteorology operational heatwave metric
#> 23                                                     Sum of (base - Tavg) for days below base temperature
#> 24                                                     Sum of (Tavg - base) for days above base temperature
#> 25                                                     Sum of (Tavg - base) for days above base temperature
#> 26                                                              Total precipitation on days of 1 mm or more
#> 27                                                        Maximum consecutive dry days (precip < threshold)
#> 28                                                       Maximum consecutive wet days (precip >= threshold)
#> 29                                                            Count of days with precipitation >= threshold
#> 30                                                            Count of days with precipitation >= threshold
#> 31                                                                              Maximum 1-day precipitation
#> 32                                                                        Maximum 5-day precipitation total
#> 33                                                                    Mean precipitation on wet days (SDII)
#> 34     Annual total precipitation on days above 95th percentile of 1961-1990 wet-day baseline (ETCCDI R95p)
#> 35     Annual total precipitation on days above 99th percentile of 1961-1990 wet-day baseline (ETCCDI R99p)
#> 36                                                                         Standardised Precipitation Index
#> 37                                                      Standardised Precipitation-Evapotranspiration Index
#> 38                                                         Potential evapotranspiration (Hargreaves method)
#> 39                                             Reference evapotranspiration (FAO-56 Penman-Monteith method)
#> 40                                                                Huglin heliothermal index for viticulture
#> 41                                                     Winkler index (growing degree days for wine regions)
#> 42                                                                                Branas hydrothermal index
#> 43                                                                  Date of first autumn frost (Tmin < 0°C)
#> 44                                                                   Date of last spring frost (Tmin < 0°C)
#> 45                                                                        Heat index (apparent temperature)
#> 46                                                                                         Canadian humidex
#> 47                                                                                   Wind chill temperature
```
