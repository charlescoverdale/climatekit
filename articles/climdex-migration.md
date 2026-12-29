# Migrating from climdex.pcic

`climdex.pcic` (Pacific Climate Impacts Consortium) was for many years
the standard R implementation of the 27 ETCCDI indices. It was archived
from CRAN in 2023 and is maintained on
[GitHub](https://github.com/pacificclimate/climdex.pcic). `climatekit`
covers the same 27 plus the ET-SCI heatwave family, on a tidy data-frame
interface with no compiled code. This vignette walks through what
changes when you migrate.

## Function-name crosswalk

Every ETCCDI index in `climdex.pcic` maps to a `climatekit` function.
Some functions take the name of the code
([`ck_txx()`](https://charlescoverdale.github.io/climatekit/reference/ck_txx.md))
and others a plain name
([`ck_frost_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_frost_days.md)).

| ETCCDI code | climdex.pcic | climatekit |
|:---|:---|:---|
| FD | `climdex.fd()` | [`ck_frost_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_frost_days.md) |
| ID | `climdex.id()` | [`ck_ice_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_ice_days.md) |
| SU | `climdex.su()` | [`ck_summer_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_summer_days.md) |
| TR | `climdex.tr()` | [`ck_tropical_nights()`](https://charlescoverdale.github.io/climatekit/reference/ck_tropical_nights.md) |
| TXx | `climdex.txx()` | [`ck_txx()`](https://charlescoverdale.github.io/climatekit/reference/ck_txx.md) |
| TNx | `climdex.tnx()` | [`ck_tnx()`](https://charlescoverdale.github.io/climatekit/reference/ck_tnx.md) |
| TXn | `climdex.txn()` | [`ck_txn()`](https://charlescoverdale.github.io/climatekit/reference/ck_txn.md) |
| TNn | `climdex.tnn()` | [`ck_tnn()`](https://charlescoverdale.github.io/climatekit/reference/ck_tnn.md) |
| TX10p | `climdex.tx10p()` | [`ck_tx10p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tx10p.md) |
| TN10p | `climdex.tn10p()` | [`ck_tn10p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tn10p.md) |
| TX90p | `climdex.tx90p()` | [`ck_tx90p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tx90p.md) |
| TN90p | `climdex.tn90p()` | [`ck_tn90p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tn90p.md) |
| WSDI | `climdex.wsdi()` | [`ck_wsdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_wsdi.md) |
| CSDI | `climdex.csdi()` | [`ck_csdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_csdi.md) |
| DTR | `climdex.dtr()` | [`ck_diurnal_range()`](https://charlescoverdale.github.io/climatekit/reference/ck_diurnal_range.md) |
| GSL | `climdex.gsl()` | [`ck_growing_season()`](https://charlescoverdale.github.io/climatekit/reference/ck_growing_season.md) |
| RX1day | `climdex.rx1day()` | [`ck_max_1day_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_max_1day_precip.md) |
| RX5day | `climdex.rx5day()` | [`ck_max_5day_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_max_5day_precip.md) |
| SDII | `climdex.sdii()` | [`ck_precip_intensity()`](https://charlescoverdale.github.io/climatekit/reference/ck_precip_intensity.md) |
| R10mm | `climdex.r10mm()` | [`ck_heavy_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_heavy_precip.md) (default `threshold = 10`) |
| R20mm | `climdex.r20mm()` | [`ck_very_heavy_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_very_heavy_precip.md) (default `threshold = 20`) |
| Rnnmm | `climdex.rnnmm(threshold = nn)` | `ck_heavy_precip(threshold = nn)` |
| CDD | `climdex.cdd()` | [`ck_dry_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_dry_days.md) |
| CWD | `climdex.cwd()` | [`ck_wet_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_wet_days.md) |
| R95p | `climdex.r95ptot()` | [`ck_r95p()`](https://charlescoverdale.github.io/climatekit/reference/ck_r95p.md) |
| R99p | `climdex.r99ptot()` | [`ck_r99p()`](https://charlescoverdale.github.io/climatekit/reference/ck_r99p.md) |
| PRCPTOT | `climdex.prcptot()` | [`ck_total_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_total_precip.md) |

Two rows above are acronym traps.
[`ck_cwd()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwd.md)
is **not** the CWD in that table: it is cold-wave duration, and ETCCDI
consecutive wet days is
[`ck_wet_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_wet_days.md).
Likewise
[`ck_cooling_degree_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_cooling_degree_days.md)
is not ETCCDI CDD; consecutive dry days is
[`ck_dry_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_dry_days.md).
[`ck_compute()`](https://charlescoverdale.github.io/climatekit/reference/ck_compute.md)
resolves `"cwd"` to cold-wave duration and `"cdd"` to consecutive dry
days, following the meaning each `ck_*` function already carried, and
also accepts `"consecutive_wet_days"`, `"consecutive_dry_days"` and
`"cold_wave_duration"` when you would rather be explicit.

Beyond ETCCDI 27, `climatekit` also exposes the ET-SCI heatwave family
([`ck_hwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwn.md),
[`ck_hwf()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwf.md),
[`ck_hwd()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwd.md),
[`ck_hwm()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwm.md),
[`ck_hwa()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwa.md))
and its mirror image for cold waves
([`ck_cwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_cwn.md)
etc.), agroclimatic indices (Huglin, Winkler, Branas), drought indices
(SPI, SPEI), and comfort indices (heat index, humidex, wind chill).

[`ck_etccdi_27()`](https://charlescoverdale.github.io/climatekit/reference/ck_etccdi_27.md)
returns a table that maps every ETCCDI code to its `climatekit`
function.

## Interface shifts

**Inputs.** `climdex.pcic` builds a `climdexInput` object from your
daily temperature and precipitation series and then runs index functions
against that object. `climatekit` takes the daily numeric vectors and a
`Date` vector directly. There is no preliminary input object.

``` r

# climdex.pcic
ci <- climdexInput.raw(
  tmax, tmin, precip, tmax.dates, tmin.dates, prec.dates,
  base.range = c(1961, 1990)
)
fd <- climdex.fd(ci)

# climatekit
fd <- ck_frost_days(tmin, dates)
```

**Outputs.** `climdex.pcic` returns a numeric vector named by year (or
month). `climatekit` returns a tidy data frame with `period`, `value`,
`index`, and `unit` columns:

``` r

ck_frost_days(tmin, dates)
#>       period value      index unit
#> 1 1950-01-01    75 frost_days days
#> 2 1951-01-01    69 frost_days days
#> ...
```

The tidy shape composes directly with
[`rbind()`](https://rdrr.io/r/base/cbind.html), `ggplot2`, and
downstream tabulation. No reshaping needed.

**Annual or monthly.** `climatekit` gives annual values unless you pass
`period = "monthly"`. `climdex.pcic` does the opposite for the indices
that have both (TXx, TNx, TXn, TNn, TX10p, TN10p, TX90p, TN90p, DTR,
RX1day and RX5day): it gives monthly values unless you pass
`freq = "annual"`.

**Reference period.** The percentile-based indices
([`ck_tx10p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tx10p.md),
[`ck_tn10p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tn10p.md),
[`ck_tx90p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tx90p.md),
[`ck_tn90p()`](https://charlescoverdale.github.io/climatekit/reference/ck_tn90p.md),
[`ck_r95p()`](https://charlescoverdale.github.io/climatekit/reference/ck_r95p.md),
[`ck_r99p()`](https://charlescoverdale.github.io/climatekit/reference/ck_r99p.md),
[`ck_wsdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_wsdi.md),
[`ck_csdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_csdi.md),
[`ck_hwn()`](https://charlescoverdale.github.io/climatekit/reference/ck_hwn.md)
and family) use `ref_start = 1961L`, `ref_end = 1990L` by default. Pass
other values to override:

``` r

ck_tx90p(tmax, dates, ref_start = 1981L, ref_end = 2010L)
```

**In-base bootstrap.** `climdex.pcic` always applies the Zhang et
al. (2005) in-base bootstrap, which removes the self-inclusion bias for
years inside the reference period. In `climatekit` it is an option, off
by default because it is slow. Turn it on to reproduce `climdex.pcic`,
and for any trend that runs across the end of the reference period:

``` r

ck_tx90p(tmax, dates, bootstrap = TRUE)
```

**Calendar-day window.** Both packages use a 5-day window centred on
each day of year for the ETCCDI percentile indices, pooled across the
reference period. The heatwave family uses a 15-day window, as
`climpact` does. Both work on a 365-day calendar: 29 February uses the
threshold of 28 February and is left out of the reference sample.

**Five-day precipitation.**
[`ck_max_5day_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_max_5day_precip.md)
gives each five-day total to the month or year that holds its last day,
the ETCCDI definition. `climdex.rx5day()` uses the middle day unless you
pass `center.mean.on.last.day = TRUE`, so the two can differ when a
storm crosses a month or year end.

**Spells across the year end.**
[`ck_dry_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_dry_days.md)
and
[`ck_wet_days()`](https://charlescoverdale.github.io/climatekit/reference/ck_wet_days.md)
count a spell at its full length in the year it ends, the `climdex.pcic`
default. `span_years = FALSE` matches `spells.can.span.years = FALSE`.
[`ck_wsdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_wsdi.md)
and
[`ck_csdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_csdi.md)
do the same, the rule of the RClimDex manual. `climdex.pcic` does not
offer it for those two: by default it cuts spells at 31 December, which
`span_years = FALSE` matches, and with `spells.can.span.years = TRUE` it
counts the days of a spell in the year they fall in.

**Spell-counting conventions.** Both packages use 6 days minimum for
WSDI / CSDI. The heatwave family uses 3 days minimum (`min_spell = 3L`)
and looks only at the summer, as `climpact` does, so it needs `lat`.

## Sanity-check workflow

When migrating a real station record, sanity-check the new outputs
against your previous `climdex.pcic` runs at the annual scale:

``` r

# Old climdex.pcic outputs
old_fd <- climdex.fd(ci)
old_txx <- climdex.txx(ci, freq = "annual")

# New climatekit outputs
new_fd  <- ck_frost_days(tmin, dates)
new_txx <- ck_txx(tmax, dates)

# Compare
all.equal(as.numeric(old_fd), new_fd$value)
all.equal(as.numeric(old_txx), new_txx$value)
```

On the daily record of Central Park in New York, 1950 to 2024, the 27
indices agree to rounding error once the options below are set to match,
except for ties (point 3). The four percentile-day indices were compared
month by month. Where results differ, check these first:

1.  **Options.** `bootstrap = TRUE` for TX10p, TN10p, TX90p and TN90p;
    `center.mean.on.last.day = TRUE` in `climdex.rx5day()`;
    `span_years = FALSE` in
    [`ck_wsdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_wsdi.md)
    and
    [`ck_csdi()`](https://charlescoverdale.github.io/climatekit/reference/ck_csdi.md).
2.  **Missing days.** Both packages make a month `NA` when more than 3
    days are missing, and a year `NA` when more than 15 are or when any
    of its months fails (from `climatekit` 0.3.0; earlier versions
    computed over whatever days were present).
    [`ck_completeness()`](https://charlescoverdale.github.io/climatekit/reference/ck_completeness.md)
    shows which periods pass, and
    `options(climatekit.missing = "ignore")` turns the rule off. Three
    differences remain in periods that pass. `climdex.rx5day()` counts a
    missing day as 0 mm, while
    [`ck_max_5day_precip()`](https://charlescoverdale.github.io/climatekit/reference/ck_max_5day_precip.md)
    leaves out five-day totals that contain one. Inside the reference
    period, the bootstrap in `climdex.pcic` counts a missing day as a
    day that did not cross the threshold, which lowers TX10p, TN10p,
    TX90p and TN90p for that month, while `climatekit` leaves the day
    out of both sides of the percentage. In the Southern Hemisphere,
    `climdex.gsl()` applies only the 15-day limit, while
    [`ck_growing_season()`](https://charlescoverdale.github.io/climatekit/reference/ck_growing_season.md)
    applies the monthly one too.
3.  **Ties.** A day that equals its percentile threshold exactly is not
    beyond it, but it can count as beyond it in `climdex.pcic`, whose
    thresholds are sometimes off in the last binary digit. This can move
    a monthly percentage by a day or two. At Central Park it changed 22
    of 900 months of TX10p, 1 of TN10p, and none of TX90p or TN90p.

## See also

- [`?ck_etccdi_27`](https://charlescoverdale.github.io/climatekit/reference/ck_etccdi_27.md):
  the 27 ETCCDI codes and the function for each.
- [`?ck_catalogue`](https://charlescoverdale.github.io/climatekit/reference/ck_catalogue.md)
  and
  [`?ck_browse`](https://charlescoverdale.github.io/climatekit/reference/ck_browse.md):
  every index in the package, whole or filtered.
- Zhang, X., Hegerl, G., Zwiers, F. W. and Kenyon, J. (2005). Avoiding
  inhomogeneity in percentile-based indices of temperature extremes.
  *Journal of Climate*, 18(11), 1641-1651.
  [doi:10.1175/JCLI3366.1](https://doi.org/10.1175/JCLI3366.1).
- Alexander, L. V. et al. (2006). Global observed changes in daily
  climate extremes of temperature and precipitation. *Journal of
  Geophysical Research: Atmospheres*, 111(D5).
  [doi:10.1029/2005JD006290](https://doi.org/10.1029/2005JD006290).
- Zhang, X. et al. (2011). Indices for monitoring changes in extremes
  based on daily temperature and precipitation data. *WIREs Climate
  Change*, 2(6), 851-870.
  [doi:10.1002/wcc.147](https://doi.org/10.1002/wcc.147).
