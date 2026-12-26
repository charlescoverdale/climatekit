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

A technical working paper for this package can be found
[here](https://charlescoverdale.github.io/files/coverdale_climatekit_2026.pdf).

An R package for computing climate indices from daily weather
observations. Takes vectors of temperature, precipitation, humidity, and
wind data and returns tidy data frames: no file wrangling, no class
coercion, no API calls.

## What are climate indices?

Standardised summary statistics that compress daily weather observations
into measures like frost-day counts, growing-season length, drought
severity, and heat-index exceedances. The definitions come from
international bodies (WMO ETCCDI 27, ET-SCI extensions) and from
individual research communities (SPI / SPEI for drought, Huglin /
Winkler for viticulture).

## Getting started: where to get the data

You bring the data, `climatekit` does the maths. If you already have a
CSV:

``` r

library(climatekit)
weather <- read.csv("my_weather_station.csv")
weather$date <- as.Date(weather$date)  # read.csv() gives text; dates must be Dates
ck_frost_days(weather$tmin, weather$date)
```

If you don’t have data yet, pair with
[`readnoaa`](https://github.com/charlescoverdale/readnoaa) for free NOAA
daily observations from 100,000+ stations. No API key:

``` r

install.packages("readnoaa")  # or devtools::install_github("charlescoverdale/readnoaa")
library(readnoaa)
library(climatekit)

# Step 1: Find a station near you
noaa_nearby(lat = 51.5, lon = -0.1, radius_km = 25)
#>        station                    name latitude longitude distance_km
#>   UKE00105915     LONDON WEATHER CENTRE   51.517    -0.117        1.4

# Step 2: Download daily data
weather <- noaa_daily("UKE00105915", "2020-01-01", "2024-12-31",
                      datatypes = c("TMAX", "TMIN", "PRCP"))

# Step 3: Compute indices
ck_frost_days(weather$tmin, weather$date, period = "annual")
ck_spi(weather$prcp, weather$date, scale = 3)
ck_heating_degree_days((weather$tmax + weather$tmin) / 2, weather$date)
```

### Common data sources

| Region | Source | Coverage | Access |
|----|----|----|----|
| Global | [NOAA GHCNd](https://www.ncei.noaa.gov/products/land-based-station/global-historical-climatology-network-daily) | 100,000+ stations worldwide | Free, no key. Use [`readnoaa`](https://github.com/charlescoverdale/readnoaa) |
| Global | [ERA5 reanalysis](https://cds.climate.copernicus.eu/) | Gridded, 0.25° resolution, 1940–present | Free, requires CDS account |
| UK | [Met Office MIDAS](https://catalogue.ceda.ac.uk/uuid/dbd451271eb04662beade68da43546e1) | ~1,000 UK stations, daily | Free via CEDA, requires registration |
| Europe | [ECA&D](https://www.ecad.eu/) | 20,000+ stations across Europe | Free download |
| US | [ACIS (RCC)](https://www.rcc-acis.org/) | All US cooperative & ASOS stations | Free, no key |
| Australia | Bureau of Meteorology (bom.gov.au/climate/data) | All BoM stations, daily | Free download |

------------------------------------------------------------------------

## Why does this package exist?

R has the methods scattered across packages with incompatible
interfaces:

| Package | Coverage | Limitation |
|----|----|----|
| `ClimInd` | Multi-family climate indices | Returns raw vectors with no metadata, dates, or units |
| `climdex.pcic` (archived from CRAN, 2023) | 27 ETCCDI core indices | Requires a custom `climdexInput` S4 object |
| `SPEI` | SPI + SPEI drought indices | Single-purpose |
| `heatwaveR` | Marine + atmospheric heatwaves | Single-purpose |
| `weathermetrics` | Unit conversions + heat index | No climate indices |

`climatekit` replaces these with a single interface: vectors in, tidy
data frames out, 50+ indices spanning temperature, precipitation,
drought, agroclimatic, and comfort categories.

``` r

library(climatekit)
ck_frost_days(tmin, dates)                      # data.frame
ck_spi(precip, dates, scale = 3)                # data.frame
ck_growing_degree_days(tavg, dates, base = 10)  # data.frame
ck_huglin(tmin, tmax, dates, lat = 45)          # data.frame
```

------------------------------------------------------------------------

## Installation

``` r

install.packages("climatekit")

# Or install the development version from GitHub
# install.packages("devtools")
devtools::install_github("charlescoverdale/climatekit")
```

------------------------------------------------------------------------

## Functions

### ETCCDI canonical 27

The full ETCCDI core set (Alexander et al. 2006; Zhang et al. 2011) is
implemented.
[`ck_etccdi_27()`](https://charlescoverdale.github.io/climatekit/reference/ck_etccdi_27.md)
returns an audit table mapping every code to its `climatekit` function.

| Code | Function | Description |
|----|----|----|
| FD | [`ck_frost_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_frost_days.md) | Days where Tmin \< 0 °C |
| ID | [`ck_ice_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_ice_days.md) | Days where Tmax \< 0 °C |
| SU | [`ck_summer_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_summer_days.md) | Days where Tmax \> 25 °C |
| TR | [`ck_tropical_nights()`](https://charlescoverdale.github.io/climatekit/reference/ck_tropical_nights.md) | Days where Tmin \> 20 °C |
| TXx | [`ck_txx()`](https://charlescoverdale.github.io/climatekit/reference/ck_txx.md) | Annual / monthly max of Tmax |
| TNx | [`ck_tnx()`](https://charlescoverdale.github.io/climatekit/reference/ck_tnx.md) | Annual / monthly max of Tmin (warmest night) |
| TXn | [`ck_txn()`](https://charlescoverdale.github.io/climatekit/reference/ck_txn.md) | Annual / monthly min of Tmax (coldest day) |
| TNn | [`ck_tnn()`](https://charlescoverdale.github.io/climatekit/reference/ck_tnn.md) | Annual / monthly min of Tmin (coldest night) |
| DTR | [`ck_diurnal_range()`](https://charlescoverdale.github.io/climatekit/reference/ck_diurnal_range.md) | Mean daily temperature range |
| GSL | [`ck_growing_season()`](https://charlescoverdale.github.io/climatekit/reference/ck_growing_season.md) | Growing season length |
| TX10p | [`ck_tx10p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tx10p.md) | % cool days (calendar-day base, optional Zhang 2005 bootstrap) |
| TN10p | [`ck_tn10p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tn10p.md) | % cool nights (calendar-day base, optional bootstrap) |
| TX90p | [`ck_tx90p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tx90p.md) | % warm days (calendar-day base, optional bootstrap) |
| TN90p | [`ck_tn90p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tn90p.md) | % warm nights (calendar-day base, optional bootstrap) |
| WSDI | [`ck_wsdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_wsdi.md) | Warm spell duration index |
| CSDI | [`ck_csdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_csdi.md) | Cold spell duration index |
| RX1day | [`ck_max_1day_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_max_1day_precip.md) | Max 1-day precipitation |
| RX5day | [`ck_max_5day_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_max_5day_precip.md) | Max 5-day precipitation |
| SDII | [`ck_precip_intensity()`](https://charlescoverdale.github.io/climatekit/reference/ck_precip_intensity.md) | Simple daily intensity index |
| R10mm | [`ck_heavy_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_heavy_precip.md) (default 10) | Days with precip \>= 10 mm |
| R20mm | [`ck_very_heavy_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_very_heavy_precip.md) (default 20) | Days with precip \>= 20 mm |
| Rnnmm | `ck_heavy_precip(threshold = nn)` | Days with precip \>= nn mm |
| CDD | [`ck_dry_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_dry_days.md) | Max consecutive dry days |
| CWD | [`ck_wet_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_wet_days.md) | Max consecutive wet days |
| R95p | [`ck_r95p()`](https://charlescoverdale.github.io/climatekit/reference/ck_r95p.md) | Total precip on very-wet days |
| R99p | [`ck_r99p()`](https://charlescoverdale.github.io/climatekit/reference/ck_r99p.md) | Total precip on extremely-wet days |
| PRCPTOT | [`ck_total_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_total_precip.md) | Annual wet-day precip total |

### ET-SCI heatwave family

Period of \>= 3 consecutive days with TX above the calendar-day 90th
percentile, plus cold-wave duals (TN below 10th percentile). Each
function takes `season = "calendar"`, `"july_june"` or climpact’s
extended `"summer"` (`"winter"` for cold waves, both with `lat`), and
counts a spell once, in the season it starts.

| Code | Function | Description |
|----|----|----|
| HWN | [`ck_hwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwn.md) | Number of distinct heatwave events |
| HWF | [`ck_hwf()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwf.md) | Total days inside heatwave events |
| HWD | [`ck_hwd()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwd.md) | Longest heatwave duration |
| HWM | `ck_hwm(mode = "excess" / "absolute")` | Mean excess over the threshold, or mean event temperature |
| HWA | `ck_hwa(mode = "excess" / "absolute")` | Peak excess over the threshold, or peak of the hottest event |
| CWN | [`ck_cwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwn.md) | Cold-wave number |
| CWF | [`ck_cwf()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwf.md) | Cold-wave frequency |
| CWD | [`ck_cwd()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwd.md) | Cold-wave duration (note: ETCCDI also uses “CWD” for consecutive wet days, which is `ck_wet_days`) |
| CWM | [`ck_cwm()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwm.md) | Cold-wave magnitude |
| CWA | [`ck_cwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwa.md) | Cold-wave amplitude |
| EHF | [`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md) | Excess Heat Factor (Nairn & Fawcett 2013) |

### Drought, evapotranspiration

| Function | Description |
|----|----|
| `ck_spi(distribution = "gamma" / "pearsonIII")` | Standardized Precipitation Index |
| `ck_spei(distribution = "log-logistic" / "gev")` | Standardized Precipitation-Evapotranspiration Index |
| [`ck_pet()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet.md) | Reference evapotranspiration (Hargreaves) |
| [`ck_pet_pm()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet_pm.md) | Reference evapotranspiration (FAO-56 Penman-Monteith) |

### Agroclimatic, comfort, energy

| Function | Description |
|----|----|
| `ck_huglin(lat)` | Huglin heliothermal index (viticulture) |
| `ck_winkler(lat)` | Winkler index (wine region classification, NH or SH) |
| `ck_branas(lat)` | Branas hydrothermal index (disease pressure) |
| `ck_first_frost(lat)` | First autumn frost date (NH or SH) |
| `ck_last_frost(lat)` | Last spring frost date (NH or SH) |
| [`ck_growing_degree_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_growing_degree_days.md) | Accumulated GDD above base |
| [`ck_heating_degree_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_heating_degree_days.md) | Heating degree days |
| [`ck_cooling_degree_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_cooling_degree_days.md) | Cooling degree days |
| [`ck_warm_spell()`](https://charlescoverdale.github.io/climatekit/reference/ck_warm_spell.md) | Warm-spell days (series-quantile, simpler variant of WSDI) |
| [`ck_wind_chill()`](https://charlescoverdale.github.io/climatekit/reference/ck_wind_chill.md) | Wind chill (Environment Canada / NWS) |
| [`ck_heat_index()`](https://charlescoverdale.github.io/climatekit/reference/ck_heat_index.md) | Heat index (Rothfusz / NWS) |
| [`ck_humidex()`](https://charlescoverdale.github.io/climatekit/reference/ck_humidex.md) | Canadian humidex |
| [`ck_fire_danger()`](https://charlescoverdale.github.io/climatekit/reference/ck_fire_danger.md) | Simplified fire-danger proxy (use `cffdrs` for full FWI) |

### Trends and data quality

| Function | Description |
|----|----|
| `ck_trend(x, correction = "none" / "pw" / "tfpw" / "hamed_rao")` | Mann-Kendall test and Sen’s slope for any index series |
| [`ck_completeness()`](https://charlescoverdale.github.io/climatekit/reference/ck_completeness.md) | Missing days per year or month, against the ETCCDI completeness rule |

A missing day is not a dry or frost-free day: a month with more than 3
missing days is `NA`, and so is a year with more than 15 or with any
month that fails (the ETCCDI rule). Rows can be in any order; a missing
or repeated date is an error. `options(climatekit.missing = "ignore")`
turns this off.

### Discovery, dispatch, gridded

| Function | Description |
|----|----|
| [`ck_etccdi_27()`](https://charlescoverdale.github.io/climatekit/reference/ck_etccdi_27.md) | Canonical ETCCDI 27 audit table |
| [`ck_catalogue()`](https://charlescoverdale.github.io/climatekit/reference/ck_catalogue.md) | Full implementation catalogue |
| `ck_browse(sector, standard, search)` | Filter the catalogue |
| `ck_compute(data, index, ...)` | Dispatch any index by name |
| [`ck_available()`](https://charlescoverdale.github.io/climatekit/reference/ck_available.md), [`ck_metadata()`](https://charlescoverdale.github.io/climatekit/reference/ck_metadata.md) | Lightweight index lookups (all 54 indices) |
| [`ck_convert_temp()`](https://charlescoverdale.github.io/climatekit/reference/ck_convert_temp.md) | Celsius / Fahrenheit / Kelvin |
| `ck_apply_grid(x, fun, dates, ...)` | Apply any function over a [`terra::SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html) |
| `ck_from_netcdf(path, var)` | Thin reader for netCDF input |

------------------------------------------------------------------------

## Examples

### How many frost days does a location get?

``` r

library(climatekit)

# Daily minimum temperatures for a year
dates <- as.Date("2024-01-01") + 0:364
set.seed(42)
tmin <- sin(seq(0, 2 * pi, length.out = 365)) * 15 + 2

# Annual frost days
ck_frost_days(tmin, dates)
#>      period value      index unit
#>  2024-01-01   167 frost_days days

# Monthly breakdown
ck_frost_days(tmin, dates, period = "monthly")
#>      period value      index unit
#>  2024-01-01     0 frost_days days
#>  2024-02-01     0 frost_days days
#>  2024-03-01     0 frost_days days
#> ...
```

------------------------------------------------------------------------

### How much heating energy does a building need?

``` r

# Heating degree days: cumulative warmth deficit below the base (default 18C).
tavg <- sin(seq(0, 2 * pi, length.out = 365)) * 12 + 10
ck_heating_degree_days(tavg, dates, period = "monthly")
#>      period    value               index        unit
#>  2024-01-01 153.8846 heating_degree_days degree-days
#>  2024-02-01  11.3085 heating_degree_days degree-days
#>  2024-03-01   0.0000 heating_degree_days degree-days
#> ...

# Cooling degree days for air conditioning demand
ck_cooling_degree_days(tavg, dates, base = 22)
```

------------------------------------------------------------------------

### Is a region in drought?

``` r

# SPI standardises rolling-window precipitation totals to N(0, 1).
# Values below -1 = moderate, -1.5 = severe, -2 = extreme drought.
dates_long <- seq(as.Date("2015-01-01"), as.Date("2024-12-31"), by = "day")
set.seed(42)
precip <- rgamma(length(dates_long), shape = 2, rate = 0.5)

spi <- ck_spi(precip, dates_long, scale = 3)
head(spi)
#>      period      value index          unit
#>  2015-03-01 -0.1462898   spi dimensionless
#>  2015-04-01  0.5762994   spi dimensionless
#>  2015-05-01  0.7139364   spi dimensionless
#> ...

# SPEI adds evapotranspiration to capture temperature-driven drought
doy <- as.numeric(format(dates_long, "%j"))
tmin_long <- 6 + 6 * sin(2 * pi * (doy - 110) / 365) + rnorm(length(dates_long))
tmax_long <- tmin_long + 9
pet <- ck_pet(tmin_long, tmax_long, lat = 51.5, dates = dates_long)

# The default is the log-logistic of Vicente-Serrano et al. (2010); the GEV
# is the choice of Stagge et al. (2015) for Europe.
spei <- ck_spei(precip, pet$value, dates_long, scale = 3, distribution = "gev")
head(spei, 3)
#>      period      value index          unit
#>  2015-03-01 -0.3242512  spei dimensionless
#>  2015-04-01  0.5646723  spei dimensionless
#>  2015-05-01  0.6023488  spei dimensionless
```

------------------------------------------------------------------------

### What wine regions does a climate support?

``` r

# The Huglin heliothermal index classifies grape-growing potential:
# < 1500: too cool for viticulture
# 1500-1800: cool climate (Champagne, Mosel)
# 1800-2100: temperate (Burgundy, Oregon)
# 2100-2400: warm (Bordeaux, Napa)
# > 2400: hot (Barossa, Southern Spain)

dates_gs <- seq(as.Date("2024-04-01"), as.Date("2024-09-30"), by = "day")
set.seed(42)
tmin_gs <- rnorm(length(dates_gs), mean = 12, sd = 3)
tmax_gs <- tmin_gs + runif(length(dates_gs), 8, 15)

ck_huglin(tmin_gs, tmax_gs, dates_gs, lat = 45)
#>      period    value  index        unit
#>  2024-01-01 1976.338 huglin degree-days

# Winkler index (wine region classification): April to October, or October to
# April with a southern latitude such as lat = -35
dates_wk <- seq(as.Date("2024-04-01"), as.Date("2024-10-31"), by = "day")
set.seed(42)
tavg_wk <- rnorm(length(dates_wk), mean = 17, sd = 4)
ck_winkler(tavg_wk, dates_wk)
#>      period    value   index        unit
#>  2024-01-01 1481.527 winkler degree-days
```

------------------------------------------------------------------------

### When did frost season start and end?

``` r

dates_year <- as.Date("2024-01-01") + 0:364
set.seed(42)
tmin_year <- -10 + seq_along(dates_year) * 0.08 + rnorm(365, sd = 4)

ck_last_frost(tmin_year, dates_year)
#>      period value       date      index        unit
#>  2024-01-01   177 2024-06-25 last_frost day of year

ck_first_frost(tmin_year, dates_year)
```

------------------------------------------------------------------------

### How dangerous is a heatwave?

``` r

# Heat index = apparent temperature from T + RH. Above ~40C is dangerous.
ck_heat_index(tavg = c(30, 33, 36, 39), humidity = c(60, 55, 50, 40))
#>     value      index unit
#>  32.83203 heat_index   °C
#>  37.81307 heat_index   °C
#>  43.13664 heat_index   °C
#>  45.77358 heat_index   °C

# Wind chill for cold conditions
ck_wind_chill(tavg = c(-5, -10, -15), wind_speed = c(20, 30, 40))

# Fire weather risk
ck_fire_danger(tavg = 35, humidity = 15, wind_speed = 30, precip = 0)
```

------------------------------------------------------------------------

### Is it getting warmer?

``` r

# Sixty years of synthetic data with 0.3 degrees C of warming a decade
set.seed(1)
dates <- seq(as.Date("1961-01-01"), as.Date("2020-12-31"), by = "day")
warming <- 0.03 * (as.integer(format(dates, "%Y")) - 1961)
season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
tmin <- 4 + 7 * season + warming + rnorm(length(dates), sd = 3)
tmax <- tmin + 9

# Any index series goes straight into a Mann-Kendall test with Sen's slope.
# "pw" pre-whitening keeps serial correlation from faking a trend.
x <- rbind(ck_frost_days(tmin, dates), ck_txx(tmax, dates))
ck_trend(x, correction = "pw")[, c("index", "n", "p_value", "slope",
                                   "slope_lower", "slope_upper", "unit")]
#>       index  n  p_value  slope slope_lower slope_upper            unit
#>  frost_days 60 0.004824 -6.542      -7.436      -5.714 days per decade
#>         txx 60 0.000776  0.275       0.135       0.425   °C per decade
```

### Removing the in-base bias with the Zhang (2005) bootstrap

``` r

# Inside the reference period, each year biases its own threshold.
# bootstrap = TRUE applies Zhang (2005) leave-one-out resampling.
ck_tx10p(tmax, dates, ref_start = 1961L, ref_end = 1990L, bootstrap = TRUE)
```

### Operational heatwave intensity (Excess Heat Factor)

``` r

# EHF: 3-day mean anomaly above the 95th percentile + acclimatisation.
# Australian BoM operational metric; positive EHF = heatwave conditions.
ck_ehf(tmax, tmin, dates, ref_start = 1961L, ref_end = 1990L, stat = "max")
ck_ehf(tmax, tmin, dates, stat = "n_positive")    # heatwave-condition day count
ck_ehf(tmax, tmin, dates, stat = "sum_positive")  # severity-weighted total
ck_ehf(tmax, tmin, dates, stat = "max", season = "july_june") # southern summers whole
```

### FAO-56 Penman-Monteith reference evapotranspiration

``` r

# ck_pet() is Hargreaves (Tmin / Tmax / lat). ck_pet_pm() is FAO-56
# Penman-Monteith with optional humidity, wind, Rs, and elevation.
ck_pet_pm(tmin, tmax, lat = 45, dates = dates,
          elev = 200, wind = 2.5,
          rh_min = rh_min, rh_max = rh_max)
```

### Computing indices programmatically

``` r

# ck_compute() dispatches on a string index name. Useful in loops or apps.
weather <- data.frame(
  dates = as.Date("2024-01-01") + 0:364,
  tmin = sin(seq(0, 2 * pi, length.out = 365)) * 15 + 2,
  tmax = sin(seq(0, 2 * pi, length.out = 365)) * 15 + 12,
  precip = rgamma(365, shape = 0.5, rate = 0.2)
)

# Compute any index by name
ck_compute(weather, "frost_days")
ck_compute(weather, "total_precip", period = "monthly")

# See all available indices
ck_available()
#>                index      category          unit
#>           frost_days   temperature          days
#>             ice_days   temperature          days
#>          summer_days   temperature          days
#>      tropical_nights   temperature          days
#> ...
```

------------------------------------------------------------------------

## Related packages

| Package | Description |
|----|----|
| [`readnoaa`](https://github.com/charlescoverdale/readnoaa) | NOAA weather and climate data (pairs with climatekit for data acquisition) |
| [`carbondata`](https://github.com/charlescoverdale/carbondata) | Carbon market data (EU/UK ETS, voluntary registries) |
| [`cer`](https://github.com/charlescoverdale/cer) | Clean Energy Regulator data (Australia) |
| [`aemo`](https://github.com/charlescoverdale/aemo) | Australian Energy Market Operator data |

------------------------------------------------------------------------

## Migrating from `climdex.pcic`

`climdex.pcic` was the standard R implementation of the canonical ETCCDI
27 until it was archived from CRAN in 2023. `climatekit` covers the same
set with a simpler interface:

``` r

# climdex.pcic
ci <- climdexInput.raw(tmax, tmin, prec, ..., base.range = c(1961, 1990))
fd <- climdex.fd(ci)        # named numeric vector

# climatekit
fd <- ck_frost_days(tmin, dates)   # tidy data frame
```

See
[`vignette("climdex-migration", package = "climatekit")`](https://charlescoverdale.github.io/climatekit/articles/climdex-migration.md)
for the full function-name crosswalk and interface-shift notes.

## Citation

``` r

citation("climatekit")
```

For academic use, also cite Alexander et al. (2006) and Zhang et
al. (2011) (canonical ETCCDI), and Zhang et al. (2005) if you use the
in-base bootstrap. `inst/CITATION` and `CITATION.cff` carry the
bibentries.

## Issues

Please report bugs or requests at
<https://github.com/charlescoverdale/climatekit/issues>.

r, r-package, climate-indices, etccdi, climate-extremes,
temperature-extremes, precipitation-extremes, heatwave, cold-wave,
drought, spi, spei, evapotranspiration, penman-monteith, frost-days,
growing-degree-days, climate-change, climatology
