# climatekit

[![CRAN
status](https://www.r-pkg.org/badges/version/climatekit)](https://CRAN.R-project.org/package=climatekit)
[![CRAN
downloads](https://cranlogs.r-pkg.org/badges/climatekit)](https://CRAN.R-project.org/package=climatekit)
[![Total
Downloads](https://cranlogs.r-pkg.org/badges/grand-total/climatekit)](https://CRAN.R-project.org/package=climatekit)
[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![License:
MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://opensource.org/licenses/MIT)

**climatekit** turns daily weather records into climate indices: frost
days, heatwaves, droughts, growing seasons and 50 more.

## Seventy-five years of weather is a lot of rows

A weather station writes down the same few numbers every day: the
highest temperature, the lowest, and the rain. Seventy-five years of
that is more than 27,000 rows, and nobody can read a trend in them.

A climate index boils those rows down to one number a year that means
something. How many nights froze? How long was the longest dry spell?
How hot was the worst heatwave? Two expert teams working under the World
Meteorological Organization have written down exact definitions, so that
an answer from Kenya can be set beside one from Kent:

- **ETCCDI**, the Expert Team on Climate Change Detection and Indices,
  has the best known set: 27 indices of extreme heat, cold and rain
- **ET-SCI**, the Expert Team on Sector-specific Climate Indices, added
  others for health, farming and water, such as heatwaves

The definitions look simple until you compute them. What happens to a
dry spell that runs over New Year? Is a missing day a day without frost?
Which part of the year is summer in Adelaide? Two scripts that answer
these differently give different climates. `climatekit` follows the
published definitions, says what it does in each case, and works on
ordinary columns of a data frame.

## How is this different from what already exists?

Each index is one function. Give it numbers and dates, and it returns a
data frame:

``` r

ck_frost_days(weather$tmin, weather$date)
```

R has several good packages for this, and the best choice depends on the
job:

| Package | What it is best at |
|----|----|
| [climdex.pcic](https://github.com/pacificclimate/climdex.pcic) | The long-standing code for the 27 ETCCDI indices. Data go into an object of its own first. It left CRAN in 2023 and is maintained on GitHub |
| [climpact](https://github.com/ARCCSS-extremes/climpact) | The ET-SCI indices, with an app you can use without writing code. On GitHub |
| [ClimInd](https://CRAN.R-project.org/package=ClimInd) | 138 indices, including snow, wind and cloud. Last updated in 2021 |
| [SPEI](https://CRAN.R-project.org/package=SPEI) | Drought indices, with more ways of fitting them, by the authors of the SPEI |
| [xclim](https://github.com/Ouranosinc/xclim) | More than 180 indicators and large gridded data sets, in Python |

`climatekit` is for the case in between: an analyst with a table of
daily weather who wants standard indices from CRAN, a trend test and a
check for missing days, without learning a new class of object. The 27
ETCCDI indices have been compared with climdex.pcic on the record below:
once the same options are set they agree, except in a few months with a
day exactly on a percentile threshold.
[`vignette("climdex-migration")`](https://charlescoverdale.github.io/climatekit/articles/climdex-migration.md)
lists where the defaults differ, and how each package treats a missing
day.

## Installation

``` r

install.packages("climatekit")

# Or install the development version from GitHub
# install.packages("pak")
pak::pak("charlescoverdale/climatekit")
```

This page describes the development version. The heatwave counts and
some other results differ from version 0.2.4 on CRAN: see the [change
log](https://charlescoverdale.github.io/climatekit/news/).

## Examples

All five use one record: Central Park in New York, every day from 1950
to 2024. Its companion
[readnoaa](https://github.com/charlescoverdale/readnoaa) downloads it
from NOAA, the US weather agency, with no key:

``` r

library(climatekit)
library(readnoaa)

weather <- noaa_daily("USW00094728", "1950-01-01", "2024-12-31",
                      datatypes = c("TMAX", "TMIN", "PRCP"))
```

Any table with a column of dates and columns of numbers will do.
Temperatures are in degrees Celsius and rain is in millimetres.

### 1. Is New York losing its frosty nights?

``` r

frost <- ck_frost_days(weather$tmin, weather$date)
tail(frost, 3)
#>        period value      index unit
#> 73 2022-01-01    67 frost_days days
#> 74 2023-01-01    23 frost_days days
#> 75 2024-01-01    47 frost_days days
```

``` r

year <- as.integer(format(frost$period, "%Y"))
early <- mean(frost$value[year <= 1979])
late <- mean(frost$value[year >= 1995])

par(mar = c(2.5, 4, 2.5, 1), las = 1, bty = "l")
plot(year, frost$value, type = "h", lwd = 5, lend = 1, col = "#a9bfd8", ylim = c(0, 110), yaxs = "i",
     xlab = "", ylab = "Nights below 0\u00b0C")
segments(c(1950, 1995), c(early, late), c(1979, 2024), lwd = 3, col = "#1f4e79")
text(c(1964.5, 2009.5), 102, sprintf("Average: %.0f", c(early, late)), col = "#1f4e79", font = 2)
title("Frosty nights in Central Park, New York", adj = 0, font.main = 1)
```

![Bar chart of the number of nights below freezing in Central Park each
year from 1950 to 2024, with the average of the first and last thirty
years. The average falls from about 71 to about 59
nights.](reference/figures/README-frost-1.png)

New York averaged 71 nights below freezing a year in the first 30 years,
and 59 in the last 30. Part of that may be the city itself, which stores
heat and gives it back at night.

### 2. Could that just be luck?

Single years jump about, so test the whole series.
[`ck_trend()`](https://charlescoverdale.github.io/climatekit/reference/ck_trend.md)
runs the Mann-Kendall test, a common choice for climate records, and
gives the slope with a 95 per cent interval:

``` r

indices <- rbind(frost,
                 ck_tropical_nights(weather$tmin, weather$date),
                 ck_total_precip(weather$prcp, weather$date),
                 ck_txx(weather$tmax, weather$date))
trends <- ck_trend(indices, correction = "pw")
trends[c("index", "p_value", "slope", "slope_lower", "slope_upper", "unit")]
#>             index      p_value      slope slope_lower slope_upper
#> 1      frost_days 0.0007399664 -2.3076923  -3.5714286   -0.952381
#> 2    total_precip 0.0108330689 43.6842105  22.1515152   66.064516
#> 3 tropical_nights 0.0010015719  3.3333333   2.0370370    4.603175
#> 4             txx 0.1485750231 -0.1276596  -0.3333333    0.000000
#>              unit
#> 1 days per decade
#> 2   mm per decade
#> 3 days per decade
#> 4   °C per decade
```

Frosty nights have fallen by 2.3 a decade, and nights that never drop to
20°C (`tropical_nights`) have risen by 3.3. It has become wetter, by 44
mm a decade. The hottest day of the year (`txx`) shows no clear trend:
here the cold nights have changed more clearly than the hottest days.
`correction = "pw"` allows for one year being like the next, which
otherwise makes luck look like a trend.

### 3. How bad was the worst heatwave?

The Excess Heat Factor (EHF), devised for heatwave forecasts in
Australia, compares three days in a row with two things: the hottest 5
per cent of days in the past, and the month just gone, because sudden
heat does more harm. Anything above zero is a heatwave.

``` r

heat <- ck_ehf(weather$tmax, weather$tmin, weather$date, ref_start = 1961, ref_end = 1990, stat = "max")
head(heat[order(-heat$value), c("period", "value", "unit")], 3)
#>        period    value unit
#> 50 1999-01-01 53.94100 °C^2
#> 61 2010-01-01 46.28542 °C^2
#> 52 2001-01-01 44.94244 °C^2
```

The most intense in this record was in 1999.
[`ck_hwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwn.md),
[`ck_hwd()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwd.md)
and their relatives count the heatwaves of each summer and measure how
long they last. They need `lat`, to know when summer is.

### 4. How deep was the worst drought?

The Standardised Precipitation Index (SPI) compares the rain of the last
twelve months with what is normal for that time of year. Zero is normal,
-1 is dry and -2 is extremely dry:

``` r

spi <- ck_spi(weather$prcp, weather$date, scale = 12)

par(mar = c(2.5, 4, 2.5, 1), las = 1, bty = "l")
plot(spi$period, spi$value, type = "h", col = ifelse(spi$value < 0, "#c0392b", "#1f4e79"),
     ylim = c(-3.2, 3.2), yaxs = "i", xlab = "", ylab = "SPI, 12 months")
abline(h = 0)
title("Wet and dry years in Central Park, New York", adj = 0, font.main = 1)
```

![Chart of the twelve-month Standardised Precipitation Index for Central
Park from 1950 to 2024, red below zero and blue above. The deepest and
longest red stretch is in the
1960s.](reference/figures/README-drought-1.png)

``` r

spi[which.min(spi$value), c("period", "value")]
#>         period     value
#> 196 1966-04-01 -2.725157
```

The index was lowest in April 1966, late in a run below normal from
August 1961 to June 1967: 71 months.
[`ck_spei()`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md)
also counts the water lost to evaporation, which
[`ck_pet()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet.md)
estimates from temperature.

### 5. How do I get many indices at once?

[`ck_compute()`](https://charlescoverdale.github.io/climatekit/reference/ck_compute.md)
takes an index by name, so a loop does the rest:

``` r

weather <- data.frame(dates = weather$date, precip = weather$prcp, tmax = weather$tmax, tmin = weather$tmin)
wanted <- c("frost_days", "ice_days", "summer_days", "tropical_nights", "dry_days", "max_1day_precip")
all <- do.call(rbind, lapply(wanted, function(i) ck_compute(weather, i)))
subset(all, period == "2024-01-01")
#>         period value           index unit
#> 75  2024-01-01    47      frost_days days
#> 150 2024-01-01     6        ice_days days
#> 225 2024-01-01   113     summer_days days
#> 300 2024-01-01    52 tropical_nights days
#> 375 2024-01-01    41        dry_days days
#> 450 2024-01-01    93 max_1day_precip   mm
```

[`ck_available()`](https://charlescoverdale.github.io/climatekit/reference/ck_available.md)
lists all 54 names, and `ck_browse("health")` picks out those for one
use.

## Functions

### Heat and cold

| Function | Description |
|----|----|
| [`ck_frost_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_frost_days.md), [`ck_ice_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_ice_days.md) | Days with a minimum, or a maximum, below 0°C |
| [`ck_summer_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_summer_days.md), [`ck_tropical_nights()`](https://charlescoverdale.github.io/climatekit/reference/ck_tropical_nights.md) | Days above 25°C, and nights that stay above 20°C |
| [`ck_txx()`](https://charlescoverdale.github.io/climatekit/reference/ck_txx.md), [`ck_tnx()`](https://charlescoverdale.github.io/climatekit/reference/ck_tnx.md), [`ck_txn()`](https://charlescoverdale.github.io/climatekit/reference/ck_txn.md), [`ck_tnn()`](https://charlescoverdale.github.io/climatekit/reference/ck_tnn.md) | Hottest day, warmest night, coldest day, coldest night |
| [`ck_tx90p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tx90p.md), [`ck_tn90p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tn90p.md), [`ck_tx10p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tx10p.md), [`ck_tn10p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tn10p.md) | Share of days and nights that are unusually warm or cold for the date |
| [`ck_wsdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_wsdi.md), [`ck_csdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_csdi.md), [`ck_warm_spell()`](https://charlescoverdale.github.io/climatekit/reference/ck_warm_spell.md) | Days in long warm or cold spells |
| [`ck_diurnal_range()`](https://charlescoverdale.github.io/climatekit/reference/ck_diurnal_range.md) | Average gap between day and night |
| [`ck_growing_season()`](https://charlescoverdale.github.io/climatekit/reference/ck_growing_season.md) | Length of the growing season |

### Heatwaves and cold waves

| Function | Description |
|----|----|
| [`ck_hwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwn.md), [`ck_hwf()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwf.md), [`ck_hwd()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwd.md) | Number of heatwaves each summer, days in them, and length of the longest |
| [`ck_hwm()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwm.md), [`ck_hwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwa.md) | Average and peak temperature of heatwaves |
| [`ck_cwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwn.md), [`ck_cwf()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwf.md), [`ck_cwd()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwd.md), [`ck_cwm()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwm.md), [`ck_cwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwa.md) | The same five for cold waves in winter |
| [`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md) | Excess Heat Factor |

### Rain and drought

| Function | Description |
|----|----|
| [`ck_total_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_total_precip.md), [`ck_precip_intensity()`](https://charlescoverdale.github.io/climatekit/reference/ck_precip_intensity.md) | Total rain, and average rain on a wet day |
| [`ck_max_1day_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_max_1day_precip.md), [`ck_max_5day_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_max_5day_precip.md) | Wettest day, and wettest five days in a row |
| [`ck_heavy_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_heavy_precip.md), [`ck_very_heavy_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_very_heavy_precip.md) | Days with at least 10 mm, or 20 mm, or a limit of your own |
| [`ck_r95p()`](https://charlescoverdale.github.io/climatekit/reference/ck_r95p.md), [`ck_r99p()`](https://charlescoverdale.github.io/climatekit/reference/ck_r99p.md) | Rain that fell on very wet, and extremely wet, days |
| [`ck_dry_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_dry_days.md), [`ck_wet_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_wet_days.md) | Longest dry spell and longest wet spell |
| [`ck_spi()`](https://charlescoverdale.github.io/climatekit/reference/ck_spi.md), [`ck_spei()`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md) | Drought indices from rain, and from rain less evaporation |
| [`ck_pet()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet.md), [`ck_pet_pm()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet_pm.md) | Evaporation from temperature alone (Hargreaves), or with humidity, wind and sun (Penman-Monteith) |

### Farming, energy and comfort

| Function | Description |
|----|----|
| [`ck_last_frost()`](https://charlescoverdale.github.io/climatekit/reference/ck_last_frost.md), [`ck_first_frost()`](https://charlescoverdale.github.io/climatekit/reference/ck_first_frost.md) | Last frost of spring and first frost of autumn |
| [`ck_growing_degree_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_growing_degree_days.md) | Warmth for crops, added up over the year |
| [`ck_huglin()`](https://charlescoverdale.github.io/climatekit/reference/ck_huglin.md), [`ck_winkler()`](https://charlescoverdale.github.io/climatekit/reference/ck_winkler.md), [`ck_branas()`](https://charlescoverdale.github.io/climatekit/reference/ck_branas.md) | Wine-growing indices |
| [`ck_heating_degree_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_heating_degree_days.md), [`ck_cooling_degree_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_cooling_degree_days.md) | Demand for heating and for cooling |
| [`ck_heat_index()`](https://charlescoverdale.github.io/climatekit/reference/ck_heat_index.md), [`ck_humidex()`](https://charlescoverdale.github.io/climatekit/reference/ck_humidex.md), [`ck_wind_chill()`](https://charlescoverdale.github.io/climatekit/reference/ck_wind_chill.md) | What the temperature feels like |
| [`ck_fire_danger()`](https://charlescoverdale.github.io/climatekit/reference/ck_fire_danger.md) | A simple fire weather score |

### Trends and missing days

| Function | Description |
|----|----|
| [`ck_trend()`](https://charlescoverdale.github.io/climatekit/reference/ck_trend.md) | Mann-Kendall test and Sen’s slope for any index with one value a year |
| [`ck_completeness()`](https://charlescoverdale.github.io/climatekit/reference/ck_completeness.md) | Missing days in each month or year |

### Finding and computing indices

| Function | Description |
|----|----|
| [`ck_available()`](https://charlescoverdale.github.io/climatekit/reference/ck_available.md), [`ck_metadata()`](https://charlescoverdale.github.io/climatekit/reference/ck_metadata.md) | Every index by name, with its unit and meaning |
| [`ck_browse()`](https://charlescoverdale.github.io/climatekit/reference/ck_browse.md), [`ck_catalogue()`](https://charlescoverdale.github.io/climatekit/reference/ck_catalogue.md) | The catalogue, whole or for one use or standard |
| [`ck_etccdi_27()`](https://charlescoverdale.github.io/climatekit/reference/ck_etccdi_27.md) | The 27 ETCCDI codes and the function for each |
| [`ck_compute()`](https://charlescoverdale.github.io/climatekit/reference/ck_compute.md) | Compute an index by name |
| [`ck_apply_grid()`](https://charlescoverdale.github.io/climatekit/reference/ck_apply_grid.md), [`ck_from_netcdf()`](https://charlescoverdale.github.io/climatekit/reference/ck_from_netcdf.md) | Run an index of one variable over a grid, and read a netCDF file |
| [`ck_convert_temp()`](https://charlescoverdale.github.io/climatekit/reference/ck_convert_temp.md) | Celsius, Fahrenheit and Kelvin |

### Good to know

- **A missing day is not a frost-free day.** A month with more than 3
  missing days is `NA`, and so is a year with more than 15, or with any
  month that fails. That is the ETCCDI rule.
  [`ck_completeness()`](https://charlescoverdale.github.io/climatekit/reference/ck_completeness.md)
  shows where the gaps are, and `options(climatekit.missing = "ignore")`
  turns the rule off
- **One station at a time.** Rows can be in any order, but a date that
  is repeated, or is `NA`, is an error
- **The reference period matters** for anything measured against a
  percentile. The default is 1961 to 1990
- **South of the equator**, give a negative `lat` to the heatwave,
  frost, growing-season and wine functions, and `season = "july_june"`
  to
  [`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
- **[`ck_fire_danger()`](https://charlescoverdale.github.io/climatekit/reference/ck_fire_danger.md)
  is a rough guide only.** Use
  [cffdrs](https://CRAN.R-project.org/package=cffdrs) for the Canadian
  Fire Weather Index
- **[`clear_cache()`](https://charlescoverdale.github.io/climatekit/reference/clear_cache.md)
  does nothing** and will be removed: the package saves no files
- **Two things share the letters CWD**: consecutive wet days
  ([`ck_wet_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_wet_days.md))
  and how long a cold wave lasts
  ([`ck_cwd()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwd.md))

## Academic references

- Alexander, L. V., Zhang, X., Peterson, T. C. et al. (2006). Global
  observed changes in daily climate extremes of temperature and
  precipitation. *Journal of Geophysical Research: Atmospheres*,
  111(D5), D05109.
  [doi:10.1029/2005JD006290](https://doi.org/10.1029/2005JD006290).
  Applied the indices worldwide, for 1951 to 2003.
- Zhang, X., Alexander, L., Hegerl, G. C. et al. (2011). Indices for
  monitoring changes in extremes based on daily temperature and
  precipitation data. *WIREs Climate Change*, 2(6), 851-870.
  [doi:10.1002/wcc.147](https://doi.org/10.1002/wcc.147). A review of
  the indices and of the pitfalls in computing them.
- Zhang, X., Hegerl, G., Zwiers, F. W. and Kenyon, J. (2005). Avoiding
  inhomogeneity in percentile-based indices of temperature extremes.
  *Journal of Climate*, 18(11), 1641-1651.
  [doi:10.1175/JCLI3366.1](https://doi.org/10.1175/JCLI3366.1). Why
  percentile indices jump at the edge of the reference period, and the
  cure that `bootstrap = TRUE` applies.
- Nairn, J. R. and Fawcett, R. J. B. (2015). The Excess Heat Factor: a
  metric for heatwave intensity and its use in classifying heatwave
  severity. *International Journal of Environmental Research and Public
  Health*, 12(1), 227-253.
  [doi:10.3390/ijerph120100227](https://doi.org/10.3390/ijerph120100227).
  The method behind
  [`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md).

The help page of each index gives its source, where it has one. A
[working
paper](https://charlescoverdale.github.io/files/coverdale_climatekit_2026.pdf)
describes the package, and `citation("climatekit")` has the reference
for it.

## Related packages

| Package | What it adds |
|----|----|
| [readnoaa](https://github.com/charlescoverdale/readnoaa) | Daily weather from more than 100,000 stations, in the shape climatekit wants |
| [heatwaveR](https://CRAN.R-project.org/package=heatwaveR) | Heatwaves and cold spells in the sea and the air, one event at a time |
| [cffdrs](https://CRAN.R-project.org/package=cffdrs) | The Canadian Forest Fire Danger Rating System |
| [terra](https://CRAN.R-project.org/package=terra) | Maps and grids: [`ck_apply_grid()`](https://charlescoverdale.github.io/climatekit/reference/ck_apply_grid.md) runs an index of one variable over every cell |
| [carbondata](https://github.com/charlescoverdale/carbondata) | Prices and emissions in carbon markets |

## Licence

MIT. The weather in the examples is from NOAA’s Global Historical
Climatology Network Daily. Please report problems at [GitHub
Issues](https://github.com/charlescoverdale/climatekit/issues).

## Keywords

climate indices, climate extremes, ETCCDI, ET-SCI, frost days, heatwave,
excess heat factor, drought, SPI, SPEI, evapotranspiration, growing
degree days, climate change
