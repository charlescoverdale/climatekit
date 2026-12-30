# climatekit Index Catalogue

Returns the complete catalogue of climate indices implemented by
`climatekit`, with one row per `ck_*` function and columns covering the
canonical short code (where applicable), the full name, the index
family, the relevant sector, the unit, the source standard and where the
index comes from.

## Usage

``` r
ck_catalogue()
```

## Value

A data frame with columns `ck_function`, `code`, `name`, `category`,
`sector`, `unit`, `standard`, `citation_key` and `reference`, a short
form of the source. `sector` is `"agriculture"`, `"energy"`, `"health"`,
`"water"` or `NA`. `standard` is `"ETCCDI"`, `"ET-SCI"`,
`"agroclimatic"`, `"comfort"`, `"drought"` or `"energy"`.

## Examples

``` r
tab <- ck_catalogue()
head(tab)
#>          ck_function code                     name    category      sector unit
#> 1      ck_frost_days   FD               Frost days temperature agriculture days
#> 2        ck_ice_days   ID                 Ice days temperature        <NA> days
#> 3     ck_summer_days   SU              Summer days temperature      health days
#> 4 ck_tropical_nights   TR          Tropical nights temperature      health days
#> 5             ck_txx  TXx   Max Tmax (warmest day) temperature        <NA>   °C
#> 6             ck_tnx  TNx Max Tmin (warmest night) temperature        <NA>   °C
#>   standard        citation_key reference
#> 1   ETCCDI alexander2006global    ETCCDI
#> 2   ETCCDI alexander2006global    ETCCDI
#> 3   ETCCDI alexander2006global    ETCCDI
#> 4   ETCCDI alexander2006global    ETCCDI
#> 5   ETCCDI alexander2006global    ETCCDI
#> 6   ETCCDI alexander2006global    ETCCDI
# Tally indices by standard:
table(tab$standard)
#> 
#>       ET-SCI       ETCCDI agroclimatic      comfort      drought       energy 
#>            6           26            6            3            4            2 
# The indices for one use:
subset(tab, sector == "health", c(ck_function, name))
#>           ck_function                                  name
#> 3      ck_summer_days                           Summer days
#> 4  ck_tropical_nights                       Tropical nights
#> 9            ck_tx10p                             Cool days
#> 10           ck_tn10p                           Cool nights
#> 11           ck_tx90p                             Warm days
#> 12           ck_tn90p                           Warm nights
#> 13            ck_wsdi             Warm spell duration index
#> 14            ck_csdi             Cold spell duration index
#> 17             ck_hwn                       Heatwave number
#> 18             ck_hwf                    Heatwave frequency
#> 19             ck_hwd                     Heatwave duration
#> 20             ck_hwm                    Heatwave magnitude
#> 21             ck_hwa                    Heatwave amplitude
#> 22             ck_ehf                    Excess Heat Factor
#> 45      ck_heat_index Heat index (NWS apparent temperature)
#> 46         ck_humidex                      Canadian humidex
#> 47      ck_wind_chill                            Wind chill
```
