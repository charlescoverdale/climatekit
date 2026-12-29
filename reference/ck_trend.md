# Trend test and slope for a climate index series

Mann-Kendall test for a monotonic trend, with Sen's (1968) slope and its
Gilbert (1987) confidence interval. Takes the tidy output of any `ck_*`
function (or several stacked with
[`rbind()`](https://rdrr.io/r/base/cbind.html)) and returns one row per
index, or per group given in `by`.

## Usage

``` r
ck_trend(
  x,
  time = NULL,
  per = c("decade", "year"),
  correction = c("none", "pw", "tfpw", "hamed_rao"),
  conf_level = 0.95,
  by = NULL
)
```

## Arguments

- x:

  A data frame returned by a `ck_*` function, with columns `period` and
  `value` (and usually `index` and `unit`), or a numeric vector of
  values with `time`.

- time:

  Numeric or `Date` time points, used only when `x` is a numeric vector.

- per:

  Character. Unit of the slope: `"decade"` (default) or `"year"`.

- correction:

  Character. `"none"` (default), `"pw"`, `"tfpw"` or `"hamed_rao"`.

- conf_level:

  Confidence level for the slope interval. Default 0.95.

- by:

  Optional character vector of extra grouping columns in `x`, such as
  `"station"`. Results are always split by `index`. A period that
  appears twice within a group is an error.

## Value

A data frame with the grouping columns and `n`, `tau`, `s`, `z`,
`p_value`, `slope`, `slope_lower`, `slope_upper`, `unit` and
`correction`. `unit` is the index unit followed by "per decade" or "per
year". `tau` is Kendall's tau-b, which allows for tied values.

## Details

Give it one value a year. Monthly values carry the cycle of the seasons,
which hides a trend: in simulated 40-year records with a trend that the
yearly means always showed, the monthly values showed it 3 times in 100.
An index with overlapping months, such as a 12-month SPI, fails the
other way: on 50 years of random rain without a trend, more than half
the tests were "significant". So more than one value a year gives a
warning. Use `period = "annual"`, or take one calendar month at a time,
such as every December of a 12-month SPI.

With an SPI or SPEI of more than 12 months, one December still shares
months with the next. On 60 years of random rain, the Decembers had a
"significant" trend in 15 records of 100 at 24 months and in 33 at 48.
With `correction = "pw"` it was 1 and 2, so use that; the other two
corrections gave 11 or more.

Serial correlation inflates Mann-Kendall significance: on AR(1) noise
with lag-1 autocorrelation 0.5 and 60 years, the uncorrected test finds
a "significant" trend about a quarter of the time at the 5 per cent
level. Three standard corrections are available, and they trade false
positives against power:

- `"pw"`:

  Pre-whitening (von Storch 1995). If the lag-1 autocorrelation is
  significant at 5 per cent, that AR(1) component is removed before
  testing. Holds the false-positive rate at nominal but loses power
  (Bayazit and Onoz 2007), because a trend itself raises the lag-1
  autocorrelation.

- `"tfpw"`:

  Trend-free pre-whitening (Yue et al. 2002). As `"pw"`, but the
  autocorrelation is estimated on the series detrended with Sen's slope
  and the trend is added back before testing. Keeps power but, in the
  package's own simulations, rejects even more often than no correction
  on trendless autocorrelated data. Serinaldi and Kilsby (2016) also
  find the original method ineffective.

- `"hamed_rao"`:

  The Hamed and Rao (1998) variance correction, using the significant
  autocorrelations of the ranks of the detrended series. In between the
  two.

Sen's slope is always computed on the original series. The correction
changes `z` and `p_value`; `"hamed_rao"` also changes the slope
interval, which can become wider or narrower.

Missing values are dropped, and the corrections treat the years either
side of a gap as neighbours. That matters little: with a quarter of 60
years missing at random, pairing true neighbours only moved the
false-positive rate of `"pw"` by 1.4 percentage points or less.

## References

Bayazit, M., & Onoz, B. (2007). To prewhiten or not to prewhiten in
trend analysis? *Hydrological Sciences Journal*, 52(4), 611-624.
[doi:10.1623/hysj.52.4.611](https://doi.org/10.1623/hysj.52.4.611)

Gilbert, R. O. (1987). *Statistical Methods for Environmental Pollution
Monitoring*. Van Nostrand Reinhold.

Hamed, K. H., & Rao, A. R. (1998). A modified Mann-Kendall trend test
for autocorrelated data. *Journal of Hydrology*, 204(1-4), 182-196.
[doi:10.1016/S0022-1694(97)00125-X](https://doi.org/10.1016/S0022-1694%2897%2900125-X)

Sen, P. K. (1968). Estimates of the regression coefficient based on
Kendall's tau. *Journal of the American Statistical Association*,
63(324), 1379-1389.
[doi:10.1080/01621459.1968.10480934](https://doi.org/10.1080/01621459.1968.10480934)

Serinaldi, F., & Kilsby, C. G. (2016). The importance of prewhitening in
change point analysis under persistence. *Stochastic Environmental
Research and Risk Assessment*, 30(2), 763-777.
[doi:10.1007/s00477-015-1041-5](https://doi.org/10.1007/s00477-015-1041-5)

von Storch, H. (1995). Misuses of statistical analysis in climate
research. In H. von Storch & A. Navarra (Eds.), *Analysis of Climate
Variability* (pp. 11-26). Springer.
[doi:10.1007/978-3-662-03167-4_2](https://doi.org/10.1007/978-3-662-03167-4_2)

Yue, S., Pilon, P., Phinney, B., & Cavadias, G. (2002). The influence of
autocorrelation on the ability to detect trend in hydrological series.
*Hydrological Processes*, 16(9), 1807-1829.
[doi:10.1002/hyp.1095](https://doi.org/10.1002/hyp.1095)

## Examples

``` r
set.seed(1)
dates <- seq(as.Date("1961-01-01"), as.Date("2020-12-31"), by = "day")
yr <- as.integer(format(dates, "%Y")) - 1961
tmin <- 5 + 8 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
  0.03 * yr + rnorm(length(dates), sd = 3)
ck_trend(ck_frost_days(tmin, dates))
#>        index  n        tau     s         z      p_value     slope slope_lower
#> 1 frost_days 60 -0.7388309 -1291 -8.237082 1.764613e-16 -5.473944   -6.296296
#>   slope_upper            unit correction
#> 1   -4.705882 days per decade       none

# Several indices at once
ck_trend(rbind(ck_frost_days(tmin, dates), ck_tnn(tmin, dates)))
#>        index  n        tau     s         z      p_value      slope slope_lower
#> 1 frost_days 60 -0.7388309 -1291 -8.237082 1.764613e-16 -5.4739443  -6.2962963
#> 2        tnn 60  0.3412429   604  3.845891 1.201153e-04  0.4755295   0.2423505
#>   slope_upper            unit correction
#> 1  -4.7058824 days per decade       none
#> 2   0.7000216   °C per decade       none
```
