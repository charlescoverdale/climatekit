# A warming world in five weather stations

A climate index turns a daily weather record into one number a year that
means something: how many nights stayed hot, how many mornings froze,
how fierce the worst heatwave was. climatekit computes the standard set,
the 27 ETCCDI indices plus heatwave, drought and agroclimatic families,
from plain vectors of daily temperature and rainfall. It makes no API
calls of its own, so the data here comes from NOAA’s GHCN-Daily archive
through [readnoaa](https://charlescoverdale.github.io/readnoaa/). The
records here were downloaded on 29 December 2026 from GHCN-Daily version
3.35 and run to the end of 2025.

This article tells five stories with five long station records. Each
starts from the climatekit call that makes its index. The chart styling
is left out to keep the page readable; the [full
source](https://github.com/charlescoverdale/climatekit/blob/main/vignettes/articles/stations.Rmd.orig)
has every line.

``` r

library(climatekit)
library(readnoaa)
```

One helper does the fetching.

``` r

station_days <- function(id, from, to = "2025-12-31") {
  noaa_daily(id, from, to, datatypes = c("TMAX", "TMIN", "PRCP"))
}
```

Old records have gaps, and GHCN-Daily simply leaves out a day with no
observation. climatekit counts such a day as missing and never joins the
days either side of it. It follows the rule of the climate-extremes
community: a month with more than three missing days has no value, and
nor does a year with more than fifteen, or with any month that fails.
Those years come back as `NA`, and each chart below leaves them out.

## 1. Phoenix’s nights no longer cool off

A tropical night is one where the temperature never drops below 20°C.
Phoenix Sky Harbor Airport has kept daily records since 1933, through
the growth of a desert town into a metropolis of five million.

``` r

phx <- station_days("USW00023183", "1933-01-01")

nights <- ck_tropical_nights(phx$tmin, phx$date, period = "monthly")

nights <- nights[!is.na(nights$value), ]

nights$year  <- year_of(nights$period)
nights$month <- as.integer(format(nights$period, "%m"))

annual <- ck_tropical_nights(phx$tmin, phx$date)
annual$year <- year_of(annual$period)
then <- mean(annual$value[annual$year %in% 1948:1957], na.rm = TRUE)
now  <- mean(annual$value[annual$year %in% 2016:2025], na.rm = TRUE)
round(c(`1948-57` = then, `2016-25` = now))
#> 1948-57 2016-25 
#>      94     157
```

![Heat map of the share of nights above 20 degrees C at Phoenix, by
month from March to November and year from 1933 to 2025. In the 1950s
only July and August are dark; by the 2020s May to September are dark
and October is half filled. Phoenix averaged 94 tropical nights a year
in 1948 to 1957 and 157 in 2016 to
2025.](figures/stations-phx-chart-1.png)

In the 1950s Phoenix averaged 94 tropical nights a year; in the last ten
years it has averaged 157, about two months more. The season has
stretched at both ends. May went from 2.7 hot nights to 20.1, and
October from 1.4 to 12.7, and in each of the last ten years every July
and August night stayed above 20°C.

Two forces are at work and one record cannot separate them. The climate
has warmed, and the city has grown around the airport: asphalt and
concrete soak up the day’s heat and give it back at night, so an urban
heat island shows up first in the minimum temperature. Either way, the
nights are what matter for health, because they are when bodies recover
from the heat of the day.

## 2. New York’s frosts are disappearing

Central Park has one of the longest weather records in the United
States, with a reading for every day since 1870 (NOAA’s own checks
question a few dozen of them, too few to change what follows). Count the
frost days, when the minimum falls below 0°C, and a winter now looks
nothing like one in the 1870s.

``` r

nyc <- station_days("USW00094728", "1869-01-01")

frost <- ck_frost_days(nyc$tmin, nyc$date)
frost$year <- year_of(frost$period)
frost <- frost[!is.na(frost$value), ]

# Thirty-year averages at each end of the record
early <- mean(frost$value[frost$year %in% 1870:1899])
late  <- mean(frost$value[frost$year %in% 1996:2025])
round(c(`1870-99` = early, `1996-2025` = late))
#>   1870-99 1996-2025 
#>        89        59
```

![Bar chart of frost days a year in Central Park, New York, 1870 to
2025. A line marks the 30-year average at each end: 89 a year in 1870 to
1899 and 59 in 1996 to 2025. The fewest was 23 in
2023.](figures/stations-nyc-chart-1.png)

Over the last 30 years Central Park has averaged 59 frost days a year,
against 89 in its first 30: 30 fewer, a fall of 34%. Single winters
swing widely around that: 2023 had just 23. The frost-free season, from
the last spring frost
([`ck_last_frost()`](https://charlescoverdale.github.io/climatekit/reference/ck_last_frost.md))
to the first autumn one
([`ck_first_frost()`](https://charlescoverdale.github.io/climatekit/reference/ck_first_frost.md)),
has lengthened from 218 days to 240 over the same two periods. As in
Phoenix, some of this is the city: the park sits in the middle of
Manhattan, whose buildings and streets store the day’s heat and release
it overnight.

## 3. Oxford’s hottest day in two centuries

Weather has been measured at the Radcliffe Observatory in Oxford since
the eighteenth century, and GHCN-Daily carries its daily temperatures
from 1815. TXx, the hottest day of each year, is one line of climatekit.

``` r

ox <- station_days("UK000056225", "1814-01-01")

txx <- ck_txx(ox$tmax, ox$date)
txx$year <- year_of(txx$period)
txx <- txx[!is.na(txx$value), ]

# The record as it stood at the end of each year
txx$record <- cummax(txx$value)
txx[txx$value == txx$record & txx$year > 1900, c("year", "value")]
#>     year value
#> 98  1911  34.8
#> 119 1932  35.1
#> 177 1990  35.1
#> 206 2019  36.5
#> 209 2022  38.1
```

![Dot chart of the hottest day of each year at Oxford from 1815 to 2022,
with a step line tracing the record. The record stood at 35.1 degrees C
from 1932, then jumped to 36.5 in 2019 and 38.1 in 2022, far above every
earlier year.](figures/stations-ox-chart-1.png)

For 87 years Oxford’s hottest day on record was 35.1°C, set in 1932 and
equalled in 1990. Then the record fell twice: to 36.5°C in July 2019 and
to 38.1°C in July 2022, when the United Kingdom passed 40°C for the
first time. Once the series had a decade of readings behind it, the
record crept up by just 1.2°C in more than a century, from 33.9°C in
1825 to 35.1°C in 1932. In 2019 and 2022 it rose by 3.0°C.

Early readings come with a caveat: thermometers before the late
nineteenth century were not housed in the standard louvred screen, which
can bias summer maxima. The Radcliffe record has been carefully kept,
but its first decades are best read as approximate. Recent years have
gaps too, so 2023, 2024 and 2025 have too many missing days and are left
off the chart.

## 4. Heatwaves, measured the Australian way

The Australian Bureau of Meteorology measures heatwaves with the Excess
Heat Factor of Nairn and Fawcett (2013). It compares each three-day
spell with two baselines: the hottest 5% of days in a reference climate
(1961 to 1990), and the month just gone, because heat that arrives
suddenly does more harm than heat people have had weeks to adjust to.
Any day with a positive EHF is in a heatwave; summing those values over
a year gives one measure of how much heatwave a place endured. An
Australian summer runs over New Year, so `season = "july_june"` counts
from July to June and keeps each one in one piece. A calendar year would
join the end of one summer to the start of the next.

Adelaide Airport has a nearly complete record from 1955 that spans the
reference period.

``` r

adl <- station_days("ASN00023034", "1955-01-01")

ehf <- ck_ehf(adl$tmax, adl$tmin, adl$date, ref_start = 1961, ref_end = 1990,
              stat = "sum_positive", season = "july_june")
ehf$year <- year_of(ehf$period)
ehf$summer <- sprintf("%d-%02d", ehf$year, (ehf$year + 1) %% 100)
ehf <- ehf[!is.na(ehf$value), ]

worst <- head(ehf[order(-ehf$value), c("summer", "year", "value")], 10)
worst[c("summer", "value")]
#>     summer    value
#> 55 2008-09 512.9472
#> 35 1988-89 497.7909
#> 60 2013-14 469.4035
#> 46 1999-00 435.0499
#> 28 1981-82 426.2251
#> 54 2007-08 420.4880
#> 66 2019-20 411.5507
#> 27 1980-81 411.1924
#> 47 2000-01 399.8881
#> 43 1996-97 385.8058
```

![Bar chart of the sum of positive Excess Heat Factor at Adelaide
Airport in each year from July to June, 1955-56 to 2024-25. The ten
highest are highlighted; five of them are from 2000-01 onwards. The
highest are 2008-09 (513) and 1988-89
(498).](figures/stations-adl-chart-1.png)

The summers from 2000-01 make up 36% of the record but five of its ten
worst for heatwaves. The worst was 2008-09. In late January 2009 the
airport passed 40°C on four days running, peaking at 44.0°C; a week
later came the Black Saturday fires in Victoria. 1988-89, 20 summers
earlier, was almost as bad.
[`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
averages the maximum and minimum of the same date. Nairn and Fawcett use
the minimum of the night after, and with that 1988-89 comes third,
behind 2013-14:
[`?ck_ehf`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
says how to do it their way.

The hottest single day is a different question. That was 24 January
2019, at 45.8°C, in a summer that ranks only 18th for its heatwaves.
`stat = "max"` returns the most intense day of each year instead of the
sum, and `stat = "n_positive"` the number of days above zero.

## 5. Melbourne’s Millennium Drought

The Standardised Precipitation-Evapotranspiration Index (SPEI) asks
whether a place has had more or less water than usual, once evaporation
is taken out.
[`ck_pet()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet.md)
estimates the evaporative demand from daily temperatures (Hargreaves’
method), and
[`ck_spei()`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md)
fits the balance of rain minus that demand, month by month, to a
log-logistic distribution. Over twelve months, a value of −1 is a
moderate drought, −2 an extreme one.

The Melbourne Regional Office record runs from 1855 until the station
closed in January 2015.

``` r

mel <- station_days("ASN00086071", "1855-01-01", "2015-12-31")

pet  <- ck_pet(mel$tmin, mel$tmax, lat = -37.81, dates = mel$date)
spei <- ck_spei(mel$prcp, pet$value, mel$date, scale = 12)

spei[which.min(spei$value), c("period", "value")]
#>          period     value
#> 1826 2007-05-01 -2.527495
```

![Bar chart of the 12-month SPEI drought index at Melbourne, monthly
from 1856 to 2011, red below zero and blue above, with the Federation,
World War II and Millennium droughts shaded. The Millennium Drought
stands out: the index stayed below zero for 60 months from October 2005
to September 2010, the longest unbroken run in the record, and reached
its lowest value, -2.53, in May 2007.](figures/stations-mel-chart-1.png)

The Millennium Drought ran from about 1997 until the rains of 2010, and
its last five years were the worst. From October 2005 to September 2010
the twelve-month SPEI never once rose above zero: 60 months in a row,
the longest unbroken run in more than 150 years of record. The next
longest, 44 months, ran from February 1997 to September 2000, earlier in
the same drought. The lowest value of all, −2.53, came in May 2007.

One earlier run may have been longer. Every value from February 1865 to
May 1870 is below zero too, but twelve of those months have no value,
all because nobody wrote down the maximum temperature on 27 December
1867. Put any plausible number in its place and the run is 64 months.
The low of 2007 is still the lowest.

[`ck_spei()`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md)
uses a month only when every one of its days has a reading, because a
month with a missing week of rain would look like a dry month. That
leaves 43 gaps in the series, all in the 1850s and 1860s (the last in
November 1868), and ends it in January 2011, after which the station’s
final years are too patchy to use.

## Every index, the same way

Each index in this article is one call on two or three plain vectors and
a vector of dates, and returns a tidy data frame of `period`, `value`,
`index` and `unit`.
[`ck_available()`](https://charlescoverdale.github.io/climatekit/reference/ck_available.md)
lists the rest, and
[`ck_compute()`](https://charlescoverdale.github.io/climatekit/reference/ck_compute.md)
reaches any of them by name.
