# Changelog

## climatekit (development version)

### Eleven functions removed

Seven had no published source. The cold waves and the warm spell were
variations on published indices, and the fire score was the package’s
own. The other four repeated another function, did one line of
arithmetic, or did nothing.

| Removed | Use instead |
|----|----|
| `ck_fire_danger()` | The Canadian Fire Weather Index, from the cffdrs package |
| `ck_warm_spell()` | [`ck_wsdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_wsdi.md), the ETCCDI index of long warm spells |
| `ck_cwn()`, `ck_cwf()`, `ck_cwd()`, `ck_cwm()`, `ck_cwa()` | [`ck_csdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_csdi.md), the ETCCDI index of long cold spells. For the ET-SCI cold waves, which rest on the Excess Cold Factor, use Climpact |
| `ck_browse()` | `subset(ck_catalogue(), sector == "health")`, or `standard == "ETCCDI"`. To search: `subset(ck_catalogue(), grepl("heat", paste(ck_function, name), ignore.case = TRUE))` |
| `ck_metadata()` | [`ck_available()`](https://charlescoverdale.github.io/climatekit/reference/ck_available.md) for the unit and meaning. [`ck_catalogue()`](https://charlescoverdale.github.io/climatekit/reference/ck_catalogue.md) now has the `reference` as well: `subset(ck_catalogue(), ck_function == "ck_frost_days")` |
| `ck_convert_temp()` | To Celsius, `(x - 32) * 5 / 9` from Fahrenheit and `x - 273.15` from kelvin. From Celsius, `x * 9 / 5 + 32` and `x + 273.15` |
| `clear_cache()` | Nothing: the package saves no files, and this did nothing |

If you used them: 0.2.4 described the cold waves as ET-SCI indices, and
they were not. They were the heatwave definition turned round, and by
default they counted cool spells at any time of year, summer included.
`ck_warm_spell()` compared every day with one threshold for the whole
record, so it mostly counted long runs of summer days.

`ck_compute(data, "cwd")` is now an error. It gave cold-wave duration,
and in the ETCCDI list the same letters mean consecutive wet days: ask
for `"wet_days"`.

### Corrections from the last check

- [`ck_pet_pm()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet_pm.md)
  no longer lets the sky warm the ground on very dark days. FAO-56 gives
  the ratio that stands for cloud a range of about 0.33 to 1, and only
  the upper limit was applied. **Results change** for dark days: a polar
  night at 70 degrees north, from -5 to 0 degrees C, had 0.52 mm of
  evaporation and now has 0.22. In 75 years at Central Park the yearly
  total falls by 0.3 mm on average.

- [`?ck_ehf`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
  says that the daily mean uses the minimum of the same date, as
  climpact does, where Nairn and Fawcett use the night after.

- [`ck_winkler()`](https://charlescoverdale.github.io/climatekit/reference/ck_winkler.md),
  [`ck_branas()`](https://charlescoverdale.github.io/climatekit/reference/ck_branas.md),
  [`ck_first_frost()`](https://charlescoverdale.github.io/climatekit/reference/ck_first_frost.md),
  [`ck_last_frost()`](https://charlescoverdale.github.io/climatekit/reference/ck_last_frost.md)
  and
  [`ck_growing_season()`](https://charlescoverdale.github.io/climatekit/reference/ck_growing_season.md)
  say once per session that they take the northern hemisphere if `lat`
  is left out.

### Bug fixes

These come from checking every exported function against independent
calculations. Each fault was also in 0.2.4 unless the entry says
otherwise.

#### Installing

- `rlang` is now installed with the package. On a computer without it,
  every error message was replaced by “there is no package called
  ‘rlang’”.

#### Dates

- Days absent from `dates` now break spells and five-day windows in
  every index.
  [`ck_dry_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_dry_days.md),
  [`ck_wet_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_wet_days.md),
  [`ck_max_5day_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_max_5day_precip.md),
  [`ck_wsdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_wsdi.md)
  and
  [`ck_csdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_csdi.md)
  joined the days either side of a gap. **Results change** for records
  with missing rows: two ten-day dry spells with three absent days
  between them gave 20 dry days and now give 10. A year or month wholly
  absent from the middle of a record now appears as an `NA` row.

- Rows can be in any order, and results come back in date order.
  **Results change** for unsorted data: newest-first rows gave the last
  spring frost as early January, and shuffled rows gave almost no warm
  spells.
  [`ck_pet()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet.md)
  and
  [`ck_pet_pm()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet_pm.md)
  still return one row per input row, in the order given.

- A missing date is an error that gives its position. One `NA` in
  `dates` shifted the missing-day counts of later years, so a complete
  year became `NA` and an incomplete one got a value (new since 0.2.4);
  0.2.4 returned a row with no period.

- A repeated date is an error that names the date. Rows supplied twice
  were counted twice: 69 frost days became 114 with January to March
  repeated. Stacked stations now stop too, so run each one separately.

- A year is `NA` when any of its months has more than 3 missing days, as
  in climdex.pcic, as well as when it has more than 15 in all. **Results
  change**: a year with 15 days of July missing gave a TXx, and is now
  `NA`. This applies to every annual index,
  [`ck_growing_season()`](https://charlescoverdale.github.io/climatekit/reference/ck_growing_season.md)
  and `complete` in
  [`ck_completeness()`](https://charlescoverdale.github.io/climatekit/reference/ck_completeness.md).
  The heatwave indices and
  [`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
  keep the 15-day rule alone.

#### Percentile thresholds

- [`ck_tx10p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tx10p.md),
  [`ck_tn10p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tn10p.md),
  [`ck_tx90p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tx90p.md),
  [`ck_tn90p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tn90p.md),
  [`ck_wsdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_wsdi.md),
  [`ck_csdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_csdi.md)
  and the heatwave indices match each day to its threshold by calendar
  date, with 29 February using 28 February’s, as in climdex.pcic. They
  used day of year, which is one day out after February in a leap year,
  both when building the thresholds and when applying them. **Results
  change** slightly, up or down: in a 120-month test, 14 monthly TX90p
  values moved, by up to 6.5 percentage points. The percentile-day
  indices now equal climdex.pcic’s to rounding error, except where a day
  falls exactly on its threshold.

- `bootstrap` must be `TRUE` or `FALSE`. `NA` was taken as `FALSE`. With
  a reference period of one year the bootstrap cannot work, and is now
  an error; it was skipped without a word.

#### Warm and cold spells

- [`ck_wsdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_wsdi.md)
  and
  [`ck_csdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_csdi.md)
  count a spell that crosses 31 December in full in the year in which it
  ends, the rule of the RClimDex manual (Zhang and Yang 2004). Each year
  got the days that fell in it. **Results change** for years with a
  spell over New Year: on the manual’s own example the cold spell days
  were 1 and 6 and are now 0 and 7. `span_years = FALSE`, the new last
  argument, cuts spells at 31 December, the default in climdex.pcic.

#### Precipitation

- [`ck_dry_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_dry_days.md)
  (CDD) and
  [`ck_wet_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_wet_days.md)
  (CWD) keep a spell whole across 31 December and count it in the year
  it ends, as in climdex.pcic. **Results change**: a dry season from 1
  October to 31 May gave 151 days and now gives 243. A year inside one
  longer spell is `NA`. The new last argument `span_years = FALSE` gives
  the old annual values; monthly values still count days within the
  month.

- [`ck_max_5day_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_max_5day_precip.md)
  (Rx5day) gives a five-day total to the month or year that holds its
  last day, the ETCCDI definition. Totals that crossed a month or year
  end were left out. **Results change**: 400 mm from 29 December to 2
  January gave 240 mm for the old year and 160 mm for the new one; the
  new year now gets 400 mm.

#### Agroclimatic indices

- [`ck_winkler()`](https://charlescoverdale.github.io/climatekit/reference/ck_winkler.md)
  has a new last argument, `lat`. A negative latitude sums October to
  April, reported under the year in which it starts, as the help page
  said it did. It always summed April to October. **Results change** for
  southern sites once `lat` is given: a Barossa-like climate went from
  742 to 2,082 degree-days.

- [`ck_last_frost()`](https://charlescoverdale.github.io/climatekit/reference/ck_last_frost.md)
  searches to 31 December in the Southern Hemisphere. It stopped on 30
  September and so missed October to December frosts. **Results
  change**: with frosts on 20 September and 5 November it now returns 5
  November.

- [`ck_huglin()`](https://charlescoverdale.github.io/climatekit/reference/ck_huglin.md)
  uses Huglin’s published day-length steps: 1.00 up to 40 degrees, then
  1.02, 1.03, 1.04, 1.05 and 1.06 for each two degrees up to

  50. It used a sloping line from 1.02. Beyond 50 degrees, where the
      published table ends, the coefficient is 1.00, as documented in
      xclim. **Results change** by up to 2 per cent below 50 degrees
      (2,333 becomes 2,288 at 38 degrees) and by 6 per cent above it.

#### Drought and evapotranspiration

- [`ck_pet_pm()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet_pm.md)
  returns `NA` for a day with a missing input. It returned 0 mm, which
  then passed into
  [`ck_spei()`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md)
  as a real value. **Results change**: a July with 20 missing days gave
  43 mm and is now `NA`.

- `ck_spei(distribution = "gev")` gives a value beyond the bound of the
  fitted distribution an index of 3.09 or -3.09. It gave exactly 0, so
  the wettest or driest month on record could be reported as normal.
  **Results change**: that happened in 22 of 60 simulated 30-year
  records.

- `ck_spi(distribution = "pearsonIII")` fits the wet months and adds the
  share of dry months as a point mass, as the gamma does. **Results
  change** in dry climates: a dry January where 62 per cent are dry went
  from -0.36 to 0.30, the value the gamma gives. The help page no longer
  says that Stagge et al. (2015) prefer Pearson III in arid regions:
  they recommend the gamma for SPI.

- [`ck_spi()`](https://charlescoverdale.github.io/climatekit/reference/ck_spi.md)
  and
  [`ck_spei()`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md)
  keep to the documented range of about -3.09 to 3.09. Only
  probabilities of exactly 0 or 1 were bounded, so an extreme month
  could reach 4.98, and with Pearson III the driest month could rank as
  wetter than the next driest.

- [`ck_spi()`](https://charlescoverdale.github.io/climatekit/reference/ck_spi.md)
  and
  [`ck_spei()`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md)
  stop with an explanation when no calendar month has enough years to
  fit. They returned an empty table.

- `ck_spi(distribution = "pearsonIII")` is fitted by L-moments, as in
  the lmom and SPEI packages, and no longer by the method of moments. In
  simulated 40-year records the old fit put too few months below -2 and
  too many above 2. **Results change** for every value with this option:
  April 1950 at New York, -1.43 with the default gamma, was -3.09 and is
  now -1.79. The gamma is unchanged.

- [`ck_spi()`](https://charlescoverdale.github.io/climatekit/reference/ck_spi.md)
  with the Pearson III and
  [`ck_spei()`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md)
  warn when months lie beyond the limit of the fitted distribution.
  Those months get the lowest or highest value the index can take,
  however ordinary they are.

- [`ck_pet_pm()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet_pm.md)
  follows two limits in chapter 3 of FAO-56 that it left out. Radiation
  estimated from temperature is never more than on a clear day, and wind
  below 0.5 m/s counts as 0.5. **Results change** where the daily
  temperature range is large or the air is calm: 5 to 35 degrees C on 6
  July at 35 degrees north gave 8.42 mm and now gives 7.50.

#### Heat, cold and comfort

- [`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
  needs all three days of its three-day mean. It averaged whichever were
  present, so one warm day after two missing ones could count as a
  heatwave. **Results change** for records with gaps: a maximum EHF of
  7.62 next to a gap is now -3.02, the value of the complete record. A
  record under 33 days stops with an explanation.

- **The heatwave indices follow the ET-SCI definition by default, and
  need `lat`.**
  [`ck_hwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwn.md)
  to
  [`ck_hwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwa.md)
  were listed as ET-SCI indices but counted warm spells all year, winter
  included. They now cover the summer (May to September in the north,
  November to March in the south) with a threshold from a 15-day window,
  and
  [`ck_hwm()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwm.md)
  and
  [`ck_hwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwa.md)
  give temperatures. **Results change for everybody who uses them**: New
  York has 1.5 heatwaves a summer, not 3.5 a year, and the rise of 0.25
  a decade (p = 0.006) is gone (p = 0.79). All five equal climpact’s own
  code at New York, Melbourne and Adelaide, except in one summer where
  climpact drops 29 February. `season = "calendar"` still counts warm
  spells all year, and `mode = "excess"` gives degrees above the
  threshold.

- HWM is the mean of the heatwaves’ mean temperatures, and HWA the peak
  of the heatwave with the highest mean, as in climpact. With
  `mode = "absolute"`, 0.2.4 pooled all heatwave days: in one test HWM
  went from 34.83 to 35.89 and HWA from 40 to 38.

- [`ck_wsdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_wsdi.md),
  [`ck_csdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_csdi.md)
  and the heatwave counts are `NA` when the reference period holds no
  data for the calendar day, as on a grid cell whose record starts
  later. They were 0.

- [`ck_heat_index()`](https://charlescoverdale.github.io/climatekit/reference/ck_heat_index.md)
  applies the National Weather Service’s dry-air adjustment only where
  its regression is used. **Results change** near 27 degrees C in very
  dry air: 27.2 degrees and 5 per cent humidity gave 25.66 and now gives
  26.13.

- [`ck_heat_index()`](https://charlescoverdale.github.io/climatekit/reference/ck_heat_index.md)
  returns the air temperature below 40 degrees F (4.4 degrees C), the
  rule in the published NWS algorithm. **Results change** in the cold: 0
  degrees C with 50 per cent humidity gave -2.6 and now gives 0.

- [`ck_wind_chill()`](https://charlescoverdale.github.io/climatekit/reference/ck_wind_chill.md)
  returns `NA` for a day with a missing input. It stopped with an error,
  or set the value to `NA` only in some cases.

#### Grids, dispatch and trends

- [`ck_apply_grid()`](https://charlescoverdale.github.io/climatekit/reference/ck_apply_grid.md)
  matches each cell to layers by period, not by row number. With
  [`ck_spi()`](https://charlescoverdale.github.io/climatekit/reference/ck_spi.md),
  a missing day in one cell blanked the other cells or put values under
  the wrong month. **Results change**: with one day missing in cell 1 of
  4, cells 2 to 4 had no values and now have all

  360. A cell where the index stops with an error is `NA`, with one
       warning, instead of stopping the whole grid. On a raster with one
       column the cells also came back in the wrong places.

- [`ck_apply_grid()`](https://charlescoverdale.github.io/climatekit/reference/ck_apply_grid.md)
  gives each cell its own latitude when the index needs one and you give
  none. Every cell got the default, 50 degrees north. **Results change**
  for grids in the south: Melbourne’s temperatures gave a Winkler index
  of 739 degree-days in a cell at 20 degrees south and now give 1,789. A
  raster that is not in longitude and latitude stops and asks for `lat`,
  and so does one without a coordinate system, or on the rotated grid of
  a regional climate model such as EURO-CORDEX. A grid with cells on
  both sides of the equator says so.

- [`ck_from_netcdf()`](https://charlescoverdale.github.io/climatekit/reference/ck_from_netcdf.md)
  looks in the file for a rotated grid. terra takes some of them for
  ordinary longitude and latitude. The raster then has no coordinate
  system, and a warning says why.

- [`ck_compute()`](https://charlescoverdale.github.io/climatekit/reference/ck_compute.md)
  passes on any element of `data` that matches an argument of the index
  function. `lat`, `wind`, `rh_min`, `rh_max` and `rs` were ignored
  unless required, so a southern site could get a northern season.
  **Results change** when `data` holds them: a Penman-Monteith value of
  1.39 mm became 4.47 mm with the wind, humidity and radiation supplied.
  In a data frame, a column such as `lat` that varies is an error.

- [`ck_trend()`](https://charlescoverdale.github.io/climatekit/reference/ck_trend.md)
  stops when a group holds two values for one period, and suggests `by`.
  On two stacked stations the test statistic depended on which came
  first (new since 0.2.4).

- [`ck_trend()`](https://charlescoverdale.github.io/climatekit/reference/ck_trend.md)
  returns Kendall’s tau-b, which allows for tied values, as
  [`cor.test()`](https://rdrr.io/r/stats/cor.test.html) does. It divided
  by all pairs, ties included (new since 0.2.4). The test and slope do
  not change.

- [`ck_trend()`](https://charlescoverdale.github.io/climatekit/reference/ck_trend.md)
  warns when a series has more than one value a year. The test is not
  made for that: it misses real trends in monthly values and finds false
  ones in a 12-month SPI (new since 0.2.4).

#### Inputs

- The percentile indices,
  [`ck_r95p()`](https://charlescoverdale.github.io/climatekit/reference/ck_r95p.md),
  [`ck_r99p()`](https://charlescoverdale.github.io/climatekit/reference/ck_r99p.md),
  the heatwave and cold-wave families and
  [`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
  warn when fewer than 80 per cent of the years in the reference period
  hold data. A record from 1985 with the default 1961 to 1990 took its
  threshold from six years without a word.
  [`ck_apply_grid()`](https://charlescoverdale.github.io/climatekit/reference/ck_apply_grid.md)
  gives such a warning once, with the number of cells.

- A year or more of temperatures that are plainly Fahrenheit warns. A
  year at Oxford in Fahrenheit gave 358 tropical nights without a word.
  Values below -95 warn too, so the missing code -99.9 is caught; the
  limit was -100. `rs` in
  [`ck_pet_pm()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet_pm.md)
  above the radiation at the top of the atmosphere is an error: 255 W
  per square metre, taken as MJ, gave 45 mm of evaporation in a day.

- `lat` must lie between -90 and 90. `ck_pet(lat = 145)` returned 0 mm,
  and the vineyard and frost indices took a longitude for a latitude.

- `scale` in
  [`ck_spi()`](https://charlescoverdale.github.io/climatekit/reference/ck_spi.md)
  and
  [`ck_spei()`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md)
  must be a whole number. 2.7 was cut to 2.

- Humidity, wind and radiation are checked. A negative or infinite
  value, a `rh_min` above its `rh_max`, or only one of the two in
  [`ck_pet_pm()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet_pm.md)
  is an error; humidity above 100 per cent, humidity that looks like a
  share and a dewpoint above the temperature warn. A humidity of 0.6
  instead of 60 at 35 degrees C gave a heat index of 30.8 in place of
  45.1, and a lone `rh_min` was ignored.

- Base temperatures, thresholds, reference years and spell lengths must
  be single numbers. `min_spell` must be a whole number of days: 2.5 was
  cut to 2.
  [`ck_wsdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_wsdi.md)
  and the heatwave indices accepted 0.

- [`ck_wind_chill()`](https://charlescoverdale.github.io/climatekit/reference/ck_wind_chill.md),
  [`ck_heat_index()`](https://charlescoverdale.github.io/climatekit/reference/ck_heat_index.md)
  and
  [`ck_humidex()`](https://charlescoverdale.github.io/climatekit/reference/ck_humidex.md)
  return an empty table for empty input. They stopped with an internal
  error.

#### Documentation

- The vignette on moving from climdex.pcic said that the bootstrap was
  not implemented; it is, as `bootstrap = TRUE`. It now lists the
  settings under which the 27 ETCCDI indices agree on a real record, and
  what still differs. It named two functions that climdex.pcic does not
  have (`climdex.r95p()` and `climdex.r99p()`; they are
  `climdex.r95ptot()` and `climdex.r99ptot()`), and compared annual
  values with monthly ones, climdex.pcic’s default for TXx.

- [`?ck_hwn`](https://charlescoverdale.github.io/climatekit/reference/ck_hwn.md)
  said that Perkins and Alexander (2013) define a heatwave by maximum
  and minimum temperature together. They define three kinds: by maximum
  temperature, by minimum temperature, and by the Excess Heat Factor.

- [`?ck_ehf`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
  says how its dates compare with those of Nairn and Fawcett,
  [`?ck_spi`](https://charlescoverdale.github.io/climatekit/reference/ck_spi.md)
  what the index can and cannot show in a dry climate, and
  [`?ck_first_frost`](https://charlescoverdale.github.io/climatekit/reference/ck_first_frost.md)
  on which days the search starts and ends. Help pages without a source
  now have one, and the missing-data rule is credited to the RClimDex
  manual, which states it.

- [`?ck_ehf`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
  no longer says that `stat = "n_positive"` counts heatwave days: the
  two days before each positive run belong to a heatwave as well.
  [`?ck_etccdi_27`](https://charlescoverdale.github.io/climatekit/reference/ck_etccdi_27.md)
  says that the percentile indices need `bootstrap = TRUE` to follow
  ETCCDI in full,
  [`?ck_spi`](https://charlescoverdale.github.io/climatekit/reference/ck_spi.md)
  how long a record should be,
  [`?ck_humidex`](https://charlescoverdale.github.io/climatekit/reference/ck_humidex.md)
  when Canada reports it, and
  [`?ck_trend`](https://charlescoverdale.github.io/climatekit/reference/ck_trend.md)
  that the Hamed and Rao correction can narrow the slope interval as
  well as widen it.

- The first README example converts text dates with
  [`as.Date()`](https://rdrr.io/r/base/as.Date.html), and the Winkler
  example includes October.
  [`?ck_humidex`](https://charlescoverdale.github.io/climatekit/reference/ck_humidex.md)
  cites Masterton, not “Masterson”, and
  [`ck_available()`](https://charlescoverdale.github.io/climatekit/reference/ck_available.md)
  says that `total_precip` counts only days of 1 mm or more.

### Changes to results

- A missing day is no longer counted as a dry, frost-free or average
  day. Every index that aggregates daily data over a period now follows
  the ETCCDI completeness rule (Zhang and Yang 2004; `max.missing.days`
  in climdex.pcic): a month with more than 3 missing days is `NA`, and
  so is a year with more than 15 or with any month that fails. Before, a
  year with no data returned 0 frost days or 0 mm of rain, and a year
  with gaps returned a count or total biased low. Days absent from
  `dates` count as missing, so the partial first and last years of a
  record are `NA`. The viticulture indices
  ([`ck_huglin()`](https://charlescoverdale.github.io/climatekit/reference/ck_huglin.md),
  [`ck_winkler()`](https://charlescoverdale.github.io/climatekit/reference/ck_winkler.md),
  [`ck_branas()`](https://charlescoverdale.github.io/climatekit/reference/ck_branas.md))
  need every month of their season to pass the monthly rule, and the
  heatwave indices and
  [`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
  need no more than 15 missing days in the year or season. The rule does
  not affect complete records. Set
  `options(climatekit.missing = "ignore")` to switch it off.

- [`ck_total_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_total_precip.md)
  (PRCPTOT),
  [`ck_r95p()`](https://charlescoverdale.github.io/climatekit/reference/ck_r95p.md)
  and
  [`ck_r99p()`](https://charlescoverdale.github.io/climatekit/reference/ck_r99p.md)
  also stop turning a missing day into 0 mm before summing.

- [`ck_max_5day_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_max_5day_precip.md)
  skips five-day windows that contain a missing day. It summed them with
  the missing day as 0 mm.

- With `season = "calendar"`, heatwaves
  ([`ck_hwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwn.md)
  to
  [`ck_hwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwa.md))
  belong to the year in which they start and keep their full length. A
  spell running across 31 December was counted in both years and cut in
  two, so HWN was too high and HWD too short, worst for Southern
  Hemisphere summers. A gap in `dates` now breaks a spell instead of
  joining the days either side of it, and duplicated dates are an error.

- [`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
  now returns years in date order, with `NA` for a year with more than
  15 days of missing EHF. EHF needs the 32 preceding days, so the first
  year of a record is usually `NA`.

### New features

- [`ck_trend()`](https://charlescoverdale.github.io/climatekit/reference/ck_trend.md)
  tests any index series for a monotonic trend: the Mann-Kendall test
  with Sen’s slope and its Gilbert (1987) confidence interval, per
  decade or per year. It takes the output of any `ck_*` function,
  several stacked with [`rbind()`](https://rdrr.io/r/base/cbind.html),
  or several stations through `by`. Three corrections for serial
  correlation are offered: pre-whitening (`"pw"`, von Storch 1995),
  trend-free pre-whitening (`"tfpw"`, Yue et al.

  2002. and the Hamed and Rao (1998) variance correction. The
        documentation reports their false-positive rates: on
        autocorrelated noise, trend-free pre-whitening rejects more
        often than no correction, and plain pre-whitening holds 5 per
        cent.

- [`ck_completeness()`](https://charlescoverdale.github.io/climatekit/reference/ck_completeness.md)
  reports the missing days in each year or month and whether the period
  passes the completeness rule.

- The heatwave indices take `season`. `"summer"` is the default and
  needs `lat` to pick the hemisphere. `"calendar"` and `"july_june"`
  cover the whole year, from 1 January or 1 July. Seasons are labelled
  by their first day.

- [`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
  takes `season = "july_june"`, the Australian heatwave season, so a
  southern summer is not split at 31 December.

- [`ck_growing_season()`](https://charlescoverdale.github.io/climatekit/reference/ck_growing_season.md)
  now follows the ETCCDI Southern Hemisphere GSL year. With a negative
  `lat` it used calendar years and searched for the season’s end from 1
  January, so a season running from spring into autumn was cut off at
  the first cold spell of the new year (a smooth synthetic climate gave
  151 days where the season is 273). The GSL year now runs from 1 July
  to 30 June in the south, with the start searched from 1 July and the
  end from 1 January of the following year, and `period` gives the first
  day of the GSL year (1 July). Northern Hemisphere results are
  unchanged on complete records.

- [`ck_growing_season()`](https://charlescoverdale.github.io/climatekit/reference/ck_growing_season.md)
  no longer fails with “missing value where TRUE/FALSE needed” when an
  `NA` falls inside a 6-day window. A missing day now counts as neither
  warm nor cold, so it breaks a spell, as in climdex.pcic. A GSL year
  with more than 15 missing days is `NA`, the ETCCDI annual completeness
  rule. Days absent from `dates` count as missing too, so a gap no
  longer joins the days either side of it into one spell and partial
  years at the ends of a record are `NA`. Duplicated dates are now an
  error.

- [`ck_growing_season()`](https://charlescoverdale.github.io/climatekit/reference/ck_growing_season.md)
  ends the season at 6 days with mean temperature below 5 degrees C, as
  defined. A day at exactly 5 degrees C was counted as cold.

## climatekit 0.2.4

CRAN release: 2026-12-13

These changes follow an outside review: the climate_indices project read
climatekit 0.2.3 as one of fifteen SPI/SPEI implementations in its
comparator study and recorded four departures from the reference
definitions. Two changed results and two were documentation.

### Changes to results

- [`ck_spi()`](https://charlescoverdale.github.io/climatekit/reference/ck_spi.md)
  and
  [`ck_spei()`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md)
  no longer count a missing day as zero. Monthly totals were summed with
  `na.rm = TRUE`, so a month with missing days got a total biased low
  (and a month of all-missing days a total of zero) and was scored as
  drier than it was. A month’s total is now `NA` unless every day of the
  month has a non-missing value, and any window containing a missing
  month is `NA`, as in McKee et al. (1993), the SPEI package and the
  other reference implementations. Days absent from `dates` count as
  missing too, so partial first and last months are no longer used.
  Monthly input, which was silently treated as one-day months, and
  duplicated dates are now errors.

- The `scale`-month window now runs over calendar months. It summed the
  previous `scale` rows of the months present in `dates`, so a gap of a
  whole month joined the months either side of it: with June missing, a
  3-month September window covered May, July, August and September.
  Every calendar month from the first to the last date is now a row,
  missing months are `NA`, and windows that include them are `NA`.

Results on a complete daily record are unchanged.

### Documentation

- The gamma fit in
  [`ck_spi()`](https://charlescoverdale.github.io/climatekit/reference/ck_spi.md)
  is now described as what it is: Thom’s
  1958. closed-form approximation to the maximum-likelihood shape, the
        estimator of the original SPI programs. The internal docs had
        called it “consistent with the SPEI R package”, which fits the
        gamma by L-moments, so the two packages’ SPI values differ
        slightly. New “Monthly totals and accumulation” and “Fitting”
        sections in
        [`?ck_spi`](https://charlescoverdale.github.io/climatekit/reference/ck_spi.md)
        set out the missing-data rule, the estimators and the +/-3.09
        bound.
- The log-logistic fit in
  [`ck_spei()`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md)
  no longer shifts the water balance by `-min + 1` before the L-moment
  fit. The fit is location-equivariant, so the shift had no effect on
  the index (values move by less than 1e-12), but it read as a
  data-dependent transform that Vicente-Serrano et al. (2010) and the
  SPEI package do not apply. The
  [`?ck_spei`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md)
  text that said the log-logistic needs positive L-skewness, stale since
  0.2.3, is corrected.

## climatekit 0.2.3

CRAN release: 2026-11-01

### SPEI for months with negatively skewed water balance

[`ck_spei()`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md)
with the default log-logistic distribution returned `NA` for every value
in a calendar month whose climatic water balance had zero or negative
L-skewness, with the warning “L-skewness out of range”. The
three-parameter log-logistic of Vicente-Serrano et al. (2010) is the
generalised logistic distribution (Hosking 1997) with shape equal to
minus the L-skewness, but the package used the parameterisation
`beta = 1 / tau3`, which only exists for positive skewness. The fit now
uses the generalised logistic form, which covers any L-skewness between
-1 and 1, as the SPEI package does. Values for months with positive
skewness are unchanged (they agree to within 1e-13); months that were
`NA` now have values.

## climatekit 0.2.2

CRAN release: 2026-09-09

This release corrects three defects that produced wrong numbers in
default code paths. All three were found by an audit that checked each
index against its published definition rather than against the package’s
own tests.

### Bug fixes

- [`ck_spei()`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md)
  with the default `distribution = "log-logistic"` did not return a
  standardised index. On an 80-year synthetic series it gave mean 1.61
  and standard deviation 3.10, where a standardised index is standard
  normal by construction. Two errors in the L-moment fit were
  responsible: the shape parameter was computed as
  `tau3 * pi / (3 * sin(tau3 * pi / 3))` instead of `1 / tau3`, and the
  scale parameter omitted a factor of the shape parameter
  (Vicente-Serrano et al. 2010, appendix). Fitting to data simulated
  from a known log-logistic now recovers its parameters; output is mean
  0.00 and standard deviation 0.99.
  [`ck_spi()`](https://charlescoverdale.github.io/climatekit/reference/ck_spi.md)
  and `distribution = "gev"` were unaffected.
- The log-logistic fit now also rejects an L-skewness outside `(0, 1)`,
  the range in which a three-parameter log-logistic exists. Calendar
  months whose water balance is symmetric or left-skewed return `NA`
  with a warning instead of a value drawn from a distribution that does
  not describe them. Use `distribution = "gev"` for such series.
- [`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
  had the two Excess Heat Factor terms the wrong way round. It computed
  `max(EHIsig, 1) * EHIaccl`; Nairn and Fawcett (2013) define
  `EHIsig * max(EHIaccl, 1)`. The consequence was that the sign of the
  EHF was set by acclimatisation rather than by heat, so any spell
  warmer than the preceding 30 days counted as a heatwave whether or not
  it was hot. On a 30-year synthetic series 5,455 days were flagged
  where 540 should have been, and 4,915 of those were below the
  reference 95th percentile.
- Extraterrestrial radiation selected the polar-day and polar-night
  cases by hemisphere rather than by the sunset hour angle, so it
  returned negative radiation at 80 degrees N in December and zero at 80
  degrees S in December, when that is the polar-day maximum. At 80
  degrees N on 21 December
  [`ck_pet_pm()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet_pm.md)
  returned 4,619,067 mm/day. The hour-angle argument is now clamped to
  `[-1, 1]`, which resolves both poles correctly and stops
  [`acos()`](https://rdrr.io/r/base/Trig.html) emitting “NaNs produced”
  warnings. This affected
  [`ck_pet()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet.md),
  [`ck_pet_pm()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet_pm.md),
  and any
  [`ck_spei()`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md)
  built on their output, at latitudes beyond about 66.5 degrees.
- [`ck_max_5day_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_max_5day_precip.md)
  returned the sum of a short period as though it were a five-day
  maximum. A period of fewer than five days now returns `NA`.

### Input validation

Physically impossible input was previously accepted and computed on.
This mattered most for missing-data sentinels such as -999, which
networks including GHCN use and which were being counted as frost days
and subtracted from rainfall totals.

- Negative precipitation is now an error, with a message pointing at
  sentinel values as the usual cause.
- A `tmin` above `tmax` is now an error; it means the two columns have
  been swapped or the data are corrupt. Previously
  [`ck_diurnal_range()`](https://charlescoverdale.github.io/climatekit/reference/ck_diurnal_range.md)
  returned a negative range.
- Temperatures outside -100 to 70 degrees C now warn. The records are
  -89.2 and 56.7, so anything beyond that range is almost certainly a
  sentinel rather than an observation.

## climatekit 0.2.1

### Bug fixes

- [`ck_available()`](https://charlescoverdale.github.io/climatekit/reference/ck_available.md)
  and `ck_metadata()` now know about every index the package computes.
  The index table had been maintained as three separate hand-written
  lists, and the twelve indices added in 0.2.0
  ([`ck_hwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwn.md),
  [`ck_hwf()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwf.md),
  [`ck_hwd()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwd.md),
  [`ck_hwm()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwm.md),
  [`ck_hwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwa.md),
  `ck_cwn()`, `ck_cwf()`, `ck_cwd()`, `ck_cwm()`, `ck_cwa()`,
  [`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
  and
  [`ck_pet_pm()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet_pm.md))
  reached only the
  [`ck_compute()`](https://charlescoverdale.github.io/climatekit/reference/ck_compute.md)
  list.
  [`ck_available()`](https://charlescoverdale.github.io/climatekit/reference/ck_available.md)
  returned 42 rows instead of 54, and `ck_metadata("ehf")` failed with
  “Unknown index”. All four views
  ([`ck_available()`](https://charlescoverdale.github.io/climatekit/reference/ck_available.md),
  `ck_metadata()`,
  [`ck_catalogue()`](https://charlescoverdale.github.io/climatekit/reference/ck_catalogue.md)
  and the
  [`ck_compute()`](https://charlescoverdale.github.io/climatekit/reference/ck_compute.md)
  dispatch) are now derived from one internal table, so they cannot
  drift apart again.
  [`ck_catalogue()`](https://charlescoverdale.github.io/climatekit/reference/ck_catalogue.md)
  and
  [`ck_etccdi_27()`](https://charlescoverdale.github.io/climatekit/reference/ck_etccdi_27.md)
  are unchanged.
- `ck_warm_spell()` estimated its series quantile with R’s default
  Hyndman-Fan type 7. Every other percentile in the package uses type 8,
  the ‘ETCCDI’ convention. It now uses type 8 as well. The two
  estimators differ by order 1/n, so on a decade of daily data the
  threshold moves by around 0.003 degrees C and counts are typically
  unchanged; the gap is larger on short series.

### Deprecations

- `clear_cache()` is deprecated and will be removed in 0.4.0. It warns
  and returns `FALSE` invisibly. `climatekit` performs no I/O and has
  never written a cache, so the function never had anything to clear.
  Clear cached weather data with the package that downloaded it.
- `tools` is no longer a dependency; it was needed only by
  `clear_cache()`.

### Documentation

- [`ck_dry_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_dry_days.md)
  and
  [`ck_wet_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_wet_days.md)
  now state their ‘ETCCDI’ codes and warn about the two acronym
  collisions in the literature: CWD is both consecutive wet days and
  cold-wave duration, and CDD is both consecutive dry days and cooling
  degree days.
  [`ck_compute()`](https://charlescoverdale.github.io/climatekit/reference/ck_compute.md)
  keeps the meaning each `ck_*` function already carried, and
  additionally accepts the unambiguous aliases `"consecutive_wet_days"`,
  `"consecutive_dry_days"`, `"cold_wave_duration"`, `"cdd"` and the
  matching cold-wave names.

## climatekit 0.2.0

CRAN release: 2026-05-09

### Bug fixes

- [`ck_total_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_total_precip.md)
  now applies the canonical ‘ETCCDI’ ‘PRCPTOT’ wet-day filter
  (precipitation \>= 1 mm) by default. Pass `wet_day_threshold = 0` to
  recover the previous raw-sum behaviour.
- [`ck_first_frost()`](https://charlescoverdale.github.io/climatekit/reference/ck_first_frost.md)
  and
  [`ck_last_frost()`](https://charlescoverdale.github.io/climatekit/reference/ck_last_frost.md)
  gain a `lat` argument and use hemisphere-appropriate cutoffs. Southern
  Hemisphere users no longer get silent NA results.
- [`ck_branas()`](https://charlescoverdale.github.io/climatekit/reference/ck_branas.md)
  gains a `lat` argument; Southern Hemisphere growing season is now
  October-February of the following year.
- [`ck_precip_intensity()`](https://charlescoverdale.github.io/climatekit/reference/ck_precip_intensity.md)
  (SDII) returns NA for periods with no valid observations rather than
  NaN.

### In-base bootstrap (Zhang 2005)

- [`ck_tx10p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tx10p.md),
  [`ck_tn10p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tn10p.md),
  [`ck_tx90p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tx90p.md),
  [`ck_tn90p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tn90p.md)
  gain a `bootstrap = FALSE` argument. When `TRUE`, the leave-one-out
  resampling of Zhang et al. (2005) is applied to remove self-inclusion
  bias for analysis years inside the reference period, as ‘climdex.pcic’
  and ‘climpact’ do.

### ET-SCI heatwave family extensions

- [`ck_hwm()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwm.md),
  [`ck_hwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwa.md),
  `ck_cwm()`, `ck_cwa()` gain a `mode = c( "excess", "absolute")`
  argument. `"excess"` (default) keeps the existing measure, degrees
  beyond the threshold. `"absolute"` returns mean / peak raw temperature
  on event days.
- New function
  [`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
  implements the Excess Heat Factor of Nairn and Fawcett (2013), the
  Australian Bureau of Meteorology operational heatwave metric. Three
  annual statistics are exposed via
  `stat = c("max", "n_positive", "sum_positive")`.

### SPI / SPEI distribution choice

- [`ck_spi()`](https://charlescoverdale.github.io/climatekit/reference/ck_spi.md)
  gains `distribution = c("gamma", "pearsonIII")`.
- [`ck_spei()`](https://charlescoverdale.github.io/climatekit/reference/ck_spei.md)
  gains `distribution = c("log-logistic", "gev")`. GEV is fitted via
  Hosking (1985) L-moments.

### FAO-56 Penman-Monteith reference ET

- New function
  [`ck_pet_pm()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet_pm.md)
  implements the FAO-56 Penman-Monteith reference evapotranspiration
  (Allen et al. 1998), the international standard. Optional inputs
  include relative humidity, wind speed, incoming solar radiation, and
  elevation; FAO-56 fallbacks are used where these are unavailable.
  [`ck_pet()`](https://charlescoverdale.github.io/climatekit/reference/ck_pet.md)
  remains as the simpler temperature-only Hargreaves estimator.

### ETCCDI canonical 27 coverage

- Added 13 new functions completing the full canonical ‘ETCCDI’ 27 set:
  [`ck_txx()`](https://charlescoverdale.github.io/climatekit/reference/ck_txx.md),
  [`ck_tnx()`](https://charlescoverdale.github.io/climatekit/reference/ck_tnx.md),
  [`ck_txn()`](https://charlescoverdale.github.io/climatekit/reference/ck_txn.md),
  [`ck_tnn()`](https://charlescoverdale.github.io/climatekit/reference/ck_tnn.md)
  (extreme values);
  [`ck_tx10p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tx10p.md),
  [`ck_tn10p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tn10p.md),
  [`ck_tx90p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tx90p.md),
  [`ck_tn90p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tn90p.md),
  [`ck_r95p()`](https://charlescoverdale.github.io/climatekit/reference/ck_r95p.md),
  [`ck_r99p()`](https://charlescoverdale.github.io/climatekit/reference/ck_r99p.md)
  (calendar-day percentile base, default reference period 1961-1990);
  [`ck_wsdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_wsdi.md),
  [`ck_csdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_csdi.md)
  (proper calendar-day spell duration).
  [`ck_growing_season()`](https://charlescoverdale.github.io/climatekit/reference/ck_growing_season.md)
  was already ETCCDI-compliant.
- `ck_warm_spell()` is retained as a quick series-quantile
  approximation; its documentation now points to
  [`ck_wsdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_wsdi.md)
  for the canonical ETCCDI definition.

### Heatwave and cold-wave families

- Added 10 new functions: the ‘ET-SCI’ heatwave family and its mirror
  image for cold waves, on a calendar-day percentile base. Heatwave
  family:
  [`ck_hwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwn.md),
  [`ck_hwf()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwf.md),
  [`ck_hwd()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwd.md),
  [`ck_hwm()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwm.md),
  [`ck_hwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwa.md)
  (number, frequency, duration, magnitude, amplitude). Cold-wave duals:
  `ck_cwn()`, `ck_cwf()`, `ck_cwd()`, `ck_cwm()`, `ck_cwa()`.
- The ‘CWD’ acronym is used both by ‘ETCCDI’ (Consecutive Wet Days) and
  for Cold Wave Duration. `ck_cwd()` here is the cold-wave version;
  [`ck_wet_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_wet_days.md)
  is the ETCCDI precipitation index. Both function-level documentation
  pages cross-reference the other.

### Discovery surfaces

- [`ck_etccdi_27()`](https://charlescoverdale.github.io/climatekit/reference/ck_etccdi_27.md)
  returns the canonical 27 ‘ETCCDI’ indices as a data frame with `code`,
  `name`, `variable`, `unit`, `definition`, `ck_function`, and `status`
  columns. Use it to audit coverage or to locate the function for a
  given short code.
- [`ck_catalogue()`](https://charlescoverdale.github.io/climatekit/reference/ck_catalogue.md)
  returns the full implementation catalogue (51 rows).
  `ck_browse(sector, standard, search)` filters by sector
  (‘agriculture’, ‘health’, ‘water’, ‘energy’), standard (‘ETCCDI’,
  ‘ET-SCI’, ‘agroclimatic’, etc.), or free-text search.

### Gridded support

- `ck_apply_grid(x, fun, dates, ...)` applies any `ck_*` function over
  the cells of a ‘terra’ ‘SpatRaster’ and returns a SpatRaster with one
  layer per output period.
- `ck_from_netcdf(path, var)` is a thin convenience wrapper around
  [`terra::rast()`](https://rspatial.github.io/terra/reference/rast.html)
  for ‘netCDF’ inputs with file-existence and argument validation.
- ‘terra’ and ‘ncdf4’ are in ‘Suggests’; loading climatekit alone does
  not pull them in.

### Documentation

- `inst/CITATION` provides ‘bibentry’ records for the package and for
  Alexander et al. (2006) and Zhang et al. (2011).
- ‘CITATION.cff’ at the repository root supports GitHub’s citation
  widget.
- New vignette `climdex-migration` documents the function-name crosswalk
  from ‘climdex.pcic’ to climatekit, plus interface-shift notes
  (numeric-vector inputs, tidy data-frame outputs, default reference
  period).

## climatekit 0.1.0

CRAN release: 2026-03-23

- Initial release.
- 10 temperature indices: frost days, ice days, summer days, tropical
  nights, growing season length, heating/cooling/growing degree days,
  diurnal temperature range, warm spell duration.
- 8 precipitation indices: consecutive dry/wet days, total
  precipitation, heavy/very heavy precipitation days, max 1-day and
  5-day precipitation, precipitation intensity (SDII).
- 3 drought indices: Standardized Precipitation Index (SPI),
  Standardized Precipitation-Evapotranspiration Index (SPEI), potential
  evapotranspiration (Hargreaves method).
- 5 agroclimatic indices: Huglin, Winkler, Branas, first/last frost
  dates.
- 4 comfort indices: wind chill, heat index, humidex, fire danger index.
- Generic dispatcher
  [`ck_compute()`](https://charlescoverdale.github.io/climatekit/reference/ck_compute.md)
  for programmatic index selection.
- [`ck_available()`](https://charlescoverdale.github.io/climatekit/reference/ck_available.md)
  and `ck_metadata()` for index discovery.
- `ck_convert_temp()` for temperature unit conversion.
