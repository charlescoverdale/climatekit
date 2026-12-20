# Changelog

## climatekit (development version)

### Changes to results

- [`ck_total_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_total_precip.md)
  (PRCPTOT),
  [`ck_r95p()`](https://charlescoverdale.github.io/climatekit/reference/ck_r95p.md)
  and
  [`ck_r99p()`](https://charlescoverdale.github.io/climatekit/reference/ck_r99p.md)
  no longer count a missing day as a day without rain. A missing day
  added 0 mm, so a year with gaps got a total biased low and a year with
  no data at all got 0 mm. A year with more than 15 missing days, or a
  month with more than 3, is now `NA`, the ETCCDI completeness rule that
  [`ck_growing_season()`](https://charlescoverdale.github.io/climatekit/reference/ck_growing_season.md)
  already follows. Days absent from `dates` count as missing too, so a
  partial first or last year of a record is `NA`. Results on a complete
  record are unchanged.

- [`ck_growing_season()`](https://charlescoverdale.github.io/climatekit/reference/ck_growing_season.md)
  now follows the ETCCDI Southern Hemisphere GSL year. With a negative
  `lat` it used calendar years and searched for the season’s end from 1
  January, so a season running from spring into autumn was cut off at
  the first cold spell of the new year (a synthetic Southern Hemisphere
  climate gave 116 days where the season ran about 260). The GSL year
  now runs from 1 July to 30 June in the south, with the start searched
  from 1 July and the end from 1 January of the following year, and
  `period` gives the first day of the GSL year (1 July). Northern
  Hemisphere results are unchanged on complete records.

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
  and
  [`ck_metadata()`](https://charlescoverdale.github.io/climatekit/reference/ck_metadata.md)
  now know about every index the package computes. The index table had
  been maintained as three separate hand-written lists, and the twelve
  indices added in 0.2.0
  ([`ck_hwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwn.md),
  [`ck_hwf()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwf.md),
  [`ck_hwd()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwd.md),
  [`ck_hwm()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwm.md),
  [`ck_hwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwa.md),
  [`ck_cwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwn.md),
  [`ck_cwf()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwf.md),
  [`ck_cwd()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwd.md),
  [`ck_cwm()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwm.md),
  [`ck_cwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwa.md),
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
  [`ck_metadata()`](https://charlescoverdale.github.io/climatekit/reference/ck_metadata.md),
  [`ck_catalogue()`](https://charlescoverdale.github.io/climatekit/reference/ck_catalogue.md)
  and the
  [`ck_compute()`](https://charlescoverdale.github.io/climatekit/reference/ck_compute.md)
  dispatch) are now derived from one internal table, so they cannot
  drift apart again.
  [`ck_catalogue()`](https://charlescoverdale.github.io/climatekit/reference/ck_catalogue.md)
  and
  [`ck_etccdi_27()`](https://charlescoverdale.github.io/climatekit/reference/ck_etccdi_27.md)
  are unchanged.
- [`ck_warm_spell()`](https://charlescoverdale.github.io/climatekit/reference/ck_warm_spell.md)
  estimated its series quantile with R’s default Hyndman-Fan type 7.
  Every other percentile in the package uses type 8, the ‘ETCCDI’
  convention. It now uses type 8 as well. The two estimators differ by
  order 1/n, so on a decade of daily data the threshold moves by around
  0.003 degrees C and counts are typically unchanged; the gap is larger
  on short series.

### Deprecations

- [`clear_cache()`](https://charlescoverdale.github.io/climatekit/reference/clear_cache.md)
  is deprecated and will be removed in 0.4.0. It warns and returns
  `FALSE` invisibly. `climatekit` performs no I/O and has never written
  a cache, so the function never had anything to clear. Clear cached
  weather data with the package that downloaded it.
- `tools` is no longer a dependency; it was needed only by
  [`clear_cache()`](https://charlescoverdale.github.io/climatekit/reference/clear_cache.md).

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
  bias for analysis years inside the reference period. This is the
  canonical ‘climdex.pcic’ / ‘climpact’ behaviour and is required for
  climate-change attribution work spanning the base period.

### ET-SCI heatwave family extensions

- [`ck_hwm()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwm.md),
  [`ck_hwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwa.md),
  [`ck_cwm()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwm.md),
  [`ck_cwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwa.md)
  gain a `mode = c( "excess", "absolute")` argument. `"excess"`
  (default) preserves the existing ‘ET-SCI’ / ‘climpact’ convention.
  `"absolute"` returns mean / peak raw temperature on event days,
  matching Perkins-Alexander (2013).
- New function
  [`ck_ehf()`](https://charlescoverdale.github.io/climatekit/reference/ck_ehf.md)
  implements the Excess Heat Factor of Nairn and Fawcett (2013), the
  Australian Bureau of Meteorology operational heatwave metric. Three
  annual statistics are exposed via
  `stat = c("max", "n_positive", "sum_positive")`.

### SPI / SPEI distribution choice

- [`ck_spi()`](https://charlescoverdale.github.io/climatekit/reference/ck_spi.md)
  gains `distribution = c("gamma", "pearsonIII")`. Pearson III is
  preferred in arid regions where the wet-day distribution is highly
  skewed (Stagge et al. 2015).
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
- [`ck_warm_spell()`](https://charlescoverdale.github.io/climatekit/reference/ck_warm_spell.md)
  is retained as a quick series-quantile approximation; its
  documentation now points to
  [`ck_wsdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_wsdi.md)
  for the canonical ETCCDI definition.

### ET-SCI heatwave and cold-wave families

- Added 10 new functions implementing the ‘ET-SCI’ heatwave and
  cold-wave families on a calendar-day percentile base. Heatwave family:
  [`ck_hwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwn.md),
  [`ck_hwf()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwf.md),
  [`ck_hwd()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwd.md),
  [`ck_hwm()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwm.md),
  [`ck_hwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwa.md)
  (number, frequency, duration, magnitude, amplitude). Cold-wave duals:
  [`ck_cwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwn.md),
  [`ck_cwf()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwf.md),
  [`ck_cwd()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwd.md),
  [`ck_cwm()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwm.md),
  [`ck_cwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwa.md).
- The ‘CWD’ acronym is used by both ‘ETCCDI’ (Consecutive Wet Days) and
  ‘ET-SCI’ (Cold Wave Duration).
  [`ck_cwd()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwd.md)
  here is the ET-SCI cold-wave version;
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

### Documented limitations

- The percentile-based indices use the standard ±2-day calendar window
  but do not implement the Zhang et al. (2005) in-base bootstrap. Years
  inside the reference period therefore have a small self-inclusion
  bias. This is documented in each function’s documentation page.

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
  and
  [`ck_metadata()`](https://charlescoverdale.github.io/climatekit/reference/ck_metadata.md)
  for index discovery.
- [`ck_convert_temp()`](https://charlescoverdale.github.io/climatekit/reference/ck_convert_temp.md)
  for temperature unit conversion.
