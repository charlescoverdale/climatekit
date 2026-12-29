#' Frost Days
#'
#' Count the number of days where minimum temperature is below 0 degrees C.
#'
#' @param tmin Numeric vector of daily minimum temperatures (degrees C).
#' @param dates Date vector of the same length as `tmin`.
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @references ETCCDI. Climate change indices: definitions of the 27 core
#'   indices. <https://etccdi.pacificclimate.org/list_27_indices.shtml>
#'
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
#' tmin <- 4 + 7 * season + rnorm(length(dates), sd = 3)
#' ck_frost_days(tmin, dates)
#' head(ck_frost_days(tmin, dates, period = "monthly"))
ck_frost_days <- function(tmin, dates, period = "annual") {
  validate_temperature(tmin, "tmin")
  validate_dates(dates, length(tmin))
  period <- validate_period(period)

  result <- count_by_period(tmin < 0, dates, period)
  build_result(result$periods, result$values, "frost_days", "days", period)
}

#' Ice Days
#'
#' Count the number of days where maximum temperature is below 0 degrees C.
#'
#' @param tmax Numeric vector of daily maximum temperatures (degrees C).
#' @param dates Date vector of the same length as `tmax`.
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @inherit ck_frost_days references
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
#' tmax <- 6 + 8 * season + rnorm(length(dates), sd = 3)
#' ck_ice_days(tmax, dates)
ck_ice_days <- function(tmax, dates, period = "annual") {
  validate_temperature(tmax, "tmax")
  validate_dates(dates, length(tmax))
  period <- validate_period(period)

  result <- count_by_period(tmax < 0, dates, period)
  build_result(result$periods, result$values, "ice_days", "days", period)
}

#' Summer Days
#'
#' Count the number of days where maximum temperature exceeds 25 degrees C.
#'
#' @param tmax Numeric vector of daily maximum temperatures (degrees C).
#' @param dates Date vector of the same length as `tmax`.
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @inherit ck_frost_days references
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
#' tmax <- 18 + 9 * season + rnorm(length(dates), sd = 3)
#' ck_summer_days(tmax, dates)
ck_summer_days <- function(tmax, dates, period = "annual") {
  validate_temperature(tmax, "tmax")
  validate_dates(dates, length(tmax))
  period <- validate_period(period)

  result <- count_by_period(tmax > 25, dates, period)
  build_result(result$periods, result$values, "summer_days", "days", period)
}

#' Tropical Nights
#'
#' Count the number of days where minimum temperature exceeds 20 degrees C.
#'
#' @param tmin Numeric vector of daily minimum temperatures (degrees C).
#' @param dates Date vector of the same length as `tmin`.
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @inherit ck_frost_days references
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
#' tmin <- 15 + 7 * season + rnorm(length(dates), sd = 3)
#' ck_tropical_nights(tmin, dates)
ck_tropical_nights <- function(tmin, dates, period = "annual") {
  validate_temperature(tmin, "tmin")
  validate_dates(dates, length(tmin))
  period <- validate_period(period)

  result <- count_by_period(tmin > 20, dates, period)
  build_result(result$periods, result$values, "tropical_nights", "days", period)
}

#' Annual or Monthly Maximum of Daily Maximum Temperature (TXx)
#'
#' ETCCDI canonical index TXx. The maximum value of daily maximum
#' temperature (Tmax) within each reporting period.
#'
#' @param tmax Numeric vector of daily maximum temperatures (degrees C).
#' @param dates Date vector of the same length as `tmax`.
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @inherit ck_frost_days references
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
#' tmax <- 15 + 10 * season + rnorm(length(dates), sd = 3)
#' ck_txx(tmax, dates)
ck_txx <- function(tmax, dates, period = "annual") {
  validate_temperature(tmax, "tmax")
  validate_dates(dates, length(tmax))
  period <- validate_period(period)

  result <- aggregate_by_period(tmax, dates, period, max)
  build_result(result$periods, result$values, "txx", "\u00b0C", period)
}

#' Annual or Monthly Maximum of Daily Minimum Temperature (TNx)
#'
#' ETCCDI canonical index TNx. The maximum value of daily minimum
#' temperature (Tmin) within each reporting period (warmest night).
#'
#' @param tmin Numeric vector of daily minimum temperatures (degrees C).
#' @param dates Date vector of the same length as `tmin`.
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @inherit ck_frost_days references
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
#' tmin <- 5 + 8 * season + rnorm(length(dates), sd = 3)
#' ck_tnx(tmin, dates)
ck_tnx <- function(tmin, dates, period = "annual") {
  validate_temperature(tmin, "tmin")
  validate_dates(dates, length(tmin))
  period <- validate_period(period)

  result <- aggregate_by_period(tmin, dates, period, max)
  build_result(result$periods, result$values, "tnx", "\u00b0C", period)
}

#' Annual or Monthly Minimum of Daily Maximum Temperature (TXn)
#'
#' ETCCDI canonical index TXn. The minimum value of daily maximum
#' temperature (Tmax) within each reporting period (coldest day).
#'
#' @param tmax Numeric vector of daily maximum temperatures (degrees C).
#' @param dates Date vector of the same length as `tmax`.
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @inherit ck_frost_days references
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
#' tmax <- 15 + 10 * season + rnorm(length(dates), sd = 3)
#' ck_txn(tmax, dates)
ck_txn <- function(tmax, dates, period = "annual") {
  validate_temperature(tmax, "tmax")
  validate_dates(dates, length(tmax))
  period <- validate_period(period)

  result <- aggregate_by_period(tmax, dates, period, min)
  build_result(result$periods, result$values, "txn", "\u00b0C", period)
}

#' Annual or Monthly Minimum of Daily Minimum Temperature (TNn)
#'
#' ETCCDI canonical index TNn. The minimum value of daily minimum
#' temperature (Tmin) within each reporting period (coldest night).
#'
#' @param tmin Numeric vector of daily minimum temperatures (degrees C).
#' @param dates Date vector of the same length as `tmin`.
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @inherit ck_frost_days references
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
#' tmin <- 5 + 8 * season + rnorm(length(dates), sd = 3)
#' ck_tnn(tmin, dates)
ck_tnn <- function(tmin, dates, period = "annual") {
  validate_temperature(tmin, "tmin")
  validate_dates(dates, length(tmin))
  period <- validate_period(period)

  result <- aggregate_by_period(tmin, dates, period, min)
  build_result(result$periods, result$values, "tnn", "\u00b0C", period)
}

#' Percentage of Cool Days (TX10p)
#'
#' ETCCDI canonical index TX10p. Percentage of days where daily Tmax
#' falls below the 10th percentile of the calendar-day distribution
#' from a reference period (default 1961 to 1990). The threshold is
#' computed using a 5-day window centred on each calendar day, pooled
#' across the reference period.
#'
#' Thresholds follow the calendar date on a 365-day calendar, as in
#' climdex.pcic: 29 February uses the threshold of 28 February and is left
#' out of the reference sample, so other dates keep the same threshold in
#' leap years.
#'
#' Set `bootstrap = TRUE` to apply the Zhang et al. (2005) in-base
#' leave-one-out bootstrap, which removes the self-inclusion bias for
#' years inside the reference period. The bootstrap is computationally
#' expensive (roughly N^2 percentile fits for an N-year reference)
#' but ETCCDI requires it, and climdex.pcic and climpact do it. Use it for
#' any trend that runs across the end of the reference period.
#'
#' @param tmax Numeric vector of daily maximum temperatures (degrees C).
#' @param dates Date vector of the same length as `tmax`. Must contain
#'   data covering the reference period.
#' @param ref_start,ref_end Integer. Reference period boundary years
#'   (inclusive). Defaults to 1961 and 1990.
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#' @param bootstrap Logical. If `TRUE`, apply the Zhang (2005) in-base
#'   bootstrap correction. Default `FALSE`, for speed.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @references Zhang, X., Hegerl, G. C., Zwiers, F. W., & Kenyon, J.
#'   (2005). Avoiding inhomogeneity in percentile-based indices of
#'   temperature extremes. *Journal of Climate*, 18(11), 1641-1651.
#'   \doi{10.1175/JCLI3366.1}.
#'
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmax <- 15 + 10 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
#'         rnorm(length(dates))
#' tail(ck_tx10p(tmax, dates))
ck_tx10p <- function(tmax, dates, ref_start = 1961L, ref_end = 1990L,
                     period = "annual", bootstrap = FALSE) {
  validate_temperature(tmax, "tmax")
  validate_dates(dates, length(tmax))
  period <- validate_period(period)
  validate_flag(bootstrap, "bootstrap")

  soft_ex <- .pct_exceedance_per_day(tmax, dates, percentile = 0.10,
                                     op = "<", ref_start, ref_end,
                                     bootstrap = bootstrap)
  agg <- .aggregate_pct_exceedance(soft_ex, dates, period)
  build_result(agg$periods, agg$values, "tx10p", "%", period)
}

#' Percentage of Cool Nights (TN10p)
#'
#' ETCCDI canonical index TN10p. Percentage of days where daily Tmin
#' falls below the 10th percentile of the calendar-day distribution
#' from a reference period (default 1961 to 1990). Computation follows
#' the same convention as [ck_tx10p()] and supports the same
#' `bootstrap` argument.
#'
#' @inheritParams ck_tx10p
#' @param tmin Numeric vector of daily minimum temperatures (degrees C).
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @inherit ck_tx10p references
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmin <- 5 + 8 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
#'         rnorm(length(dates))
#' tail(ck_tn10p(tmin, dates))
ck_tn10p <- function(tmin, dates, ref_start = 1961L, ref_end = 1990L,
                     period = "annual", bootstrap = FALSE) {
  validate_temperature(tmin, "tmin")
  validate_dates(dates, length(tmin))
  period <- validate_period(period)
  validate_flag(bootstrap, "bootstrap")

  soft_ex <- .pct_exceedance_per_day(tmin, dates, percentile = 0.10,
                                     op = "<", ref_start, ref_end,
                                     bootstrap = bootstrap)
  agg <- .aggregate_pct_exceedance(soft_ex, dates, period)
  build_result(agg$periods, agg$values, "tn10p", "%", period)
}

#' Percentage of Warm Days (TX90p)
#'
#' ETCCDI canonical index TX90p. Percentage of days where daily Tmax
#' exceeds the 90th percentile of the calendar-day distribution from a
#' reference period (default 1961 to 1990). Computation follows the
#' same convention as [ck_tx10p()] and supports the same `bootstrap`
#' argument.
#'
#' @inheritParams ck_tx10p
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @inherit ck_tx10p references
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmax <- 15 + 10 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
#'         rnorm(length(dates))
#' tail(ck_tx90p(tmax, dates))
ck_tx90p <- function(tmax, dates, ref_start = 1961L, ref_end = 1990L,
                     period = "annual", bootstrap = FALSE) {
  validate_temperature(tmax, "tmax")
  validate_dates(dates, length(tmax))
  period <- validate_period(period)
  validate_flag(bootstrap, "bootstrap")

  soft_ex <- .pct_exceedance_per_day(tmax, dates, percentile = 0.90,
                                     op = ">", ref_start, ref_end,
                                     bootstrap = bootstrap)
  agg <- .aggregate_pct_exceedance(soft_ex, dates, period)
  build_result(agg$periods, agg$values, "tx90p", "%", period)
}

#' Percentage of Warm Nights (TN90p)
#'
#' ETCCDI canonical index TN90p. Percentage of days where daily Tmin
#' exceeds the 90th percentile of the calendar-day distribution from a
#' reference period (default 1961 to 1990). Computation follows the
#' same convention as [ck_tx10p()] and supports the same `bootstrap`
#' argument.
#'
#' @inheritParams ck_tn10p
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @inherit ck_tx10p references
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmin <- 5 + 8 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
#'         rnorm(length(dates))
#' tail(ck_tn90p(tmin, dates))
ck_tn90p <- function(tmin, dates, ref_start = 1961L, ref_end = 1990L,
                     period = "annual", bootstrap = FALSE) {
  validate_temperature(tmin, "tmin")
  validate_dates(dates, length(tmin))
  period <- validate_period(period)
  validate_flag(bootstrap, "bootstrap")

  soft_ex <- .pct_exceedance_per_day(tmin, dates, percentile = 0.90,
                                     op = ">", ref_start, ref_end,
                                     bootstrap = bootstrap)
  agg <- .aggregate_pct_exceedance(soft_ex, dates, period)
  build_result(agg$periods, agg$values, "tn90p", "%", period)
}

#' Growing Season Length
#'
#' Compute the growing season length (GSL) following the ETCCDI definition:
#' the number of days between the first span of at least 6 consecutive days
#' with daily mean temperature above 5 degrees C and the first span after
#' mid-year of at least 6 consecutive days with daily mean temperature below
#' 5 degrees C.
#'
#' In the Northern Hemisphere (`lat >= 0`) the GSL year is the calendar year:
#' the start is searched from 1 January and the end from 1 July. In the
#' Southern Hemisphere (`lat < 0`) the GSL year runs from 1 July to 30 June:
#' the start is searched from 1 July and the end from 1 January of the
#' following year. The `period` column gives the first day of each GSL year
#' (1 January in the north, 1 July in the south), so a Southern Hemisphere
#' period of 2001-07-01 is the season from 1 July 2001 to 30 June 2002. If
#' no cold spell ends the season, it runs to the end of the GSL year.
#'
#' @section Missing data:
#' A missing day (an `NA` in `tavg`, or a day absent from `dates`) counts as
#' neither warm nor cold, so it breaks any spell it falls in, as in
#' climdex.pcic. A GSL year with more than 15 missing days, or with a month
#' missing more than 3, returns `NA`, the ETCCDI annual completeness rule.
#' Days of the GSL year outside the record count as missing, so partial
#' years at either end of a record return `NA`.
#'
#' @param tavg Numeric vector of daily mean temperatures (degrees C).
#' @param dates Date vector of the same length as `tavg`.
#' @param lat Numeric. Latitude in decimal degrees, used to determine the
#'   hemisphere and so the GSL year. Default 50 (Northern Hemisphere).
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @references
#' Zhang, X. et al. (2011). Indices for monitoring changes in extremes based
#' on daily temperature and precipitation data. *WIREs Climate Change*,
#' 2(6), 851-870. \doi{10.1002/wcc.147}
#'
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' dates <- as.Date("2024-01-01") + 0:364
#' tavg <- sin(seq(0, 2 * pi, length.out = 365)) * 15 + 5
#' ck_growing_season(tavg, dates)
#'
#' # Southern Hemisphere: the GSL year runs from 1 July to 30 June
#' dates_sh <- seq(as.Date("2001-07-01"), as.Date("2002-06-30"), by = "day")
#' doy <- as.integer(format(dates_sh, "%j"))
#' tavg_sh <- 12 + 10 * cos(2 * pi * (doy - 15) / 365)
#' ck_growing_season(tavg_sh, dates_sh, lat = -35)
ck_growing_season <- function(tavg, dates, lat = 50) {
  validate_temperature(tavg, "tavg")
  validate_dates(dates, length(tavg))
  validate_lat(lat)
  d <- .daily_calendar(dates, tavg = tavg)
  dates <- d$dates
  tavg <- d$tavg

  northern <- lat >= 0
  min_spell <- 6L

  # GSL year of each date: calendar year in the NH, July to June in the SH
  # (identified by the calendar year in which it starts).
  cal_year <- as.integer(format(dates, "%Y"))
  gsl_year <- if (northern) {
    cal_year
  } else {
    cal_year - (as.integer(format(dates, "%m")) < 7L)
  }
  unique_years <- sort(unique(gsl_year))

  values <- vapply(unique_years, function(yr) {
    if (northern) {
      first <- as.Date(sprintf("%d-01-01", yr))
      last  <- as.Date(sprintf("%d-12-31", yr))
      mid   <- as.Date(sprintf("%d-07-01", yr))
    } else {
      first <- as.Date(sprintf("%d-07-01", yr))
      last  <- as.Date(sprintf("%d-06-30", yr + 1L))
      mid   <- as.Date(sprintf("%d-01-01", yr + 1L))
    }

    # The whole GSL year, so that days outside the record are missing too
    grid <- seq(first, last, by = "day")
    temps <- tavg[match(grid, dates)]
    if (all(is.na(temps))) return(NA_real_)
    if (!.ignore_missing()) {
      by_month <- tapply(is.na(temps), format(grid, "%Y-%m"), sum)
      if (sum(by_month) > .max_missing_days("annual") ||
          any(by_month > .max_missing_days("monthly"))) {
        return(NA_real_)
      }
    }

    warm <- !is.na(temps) & temps > 5
    cold <- !is.na(temps) & temps < 5

    start <- .first_spell_start(warm, min_spell, from = 1L)
    if (is.na(start)) return(0)

    mid_idx <- as.integer(mid - first) + 1L
    cold_start <- .first_spell_start(cold, min_spell,
                                     from = max(mid_idx, start))
    season_end <- if (is.na(cold_start)) length(grid) else cold_start - 1L

    as.double(max(season_end - start + 1L, 0L))
  }, numeric(1))

  start_month <- if (northern) "01" else "07"
  data.frame(
    period = as.Date(sprintf("%d-%s-01", unique_years, start_month)),
    value = values,
    index = "growing_season",
    unit = "days",
    stringsAsFactors = FALSE
  )
}

#' Index of the first day of the first run of at least `min_spell`
#' consecutive TRUE values at or after position `from`, or NA if none.
#' A run that straddles `from` counts only its part from `from` onwards.
#' @noRd
.first_spell_start <- function(condition, min_spell, from = 1L) {
  n <- length(condition)
  if (from > n) return(NA_integer_)
  x <- condition[from:n]
  r <- rle(x)
  ends <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1L
  hit <- which(r$values & r$lengths >= min_spell)
  if (length(hit) == 0L) return(NA_integer_)
  as.integer(starts[hit[1L]] + from - 1L)
}

#' Heating Degree Days
#'
#' Sum of `(base - Tavg)` for all days where daily average temperature is
#' below the base temperature (default 18 degrees C).
#'
#' @param tavg Numeric vector of daily average temperatures (degrees C).
#' @param dates Date vector of the same length as `tavg`.
#' @param base Numeric. Base temperature in degrees C (default 18).
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @references Environment and Climate Change Canada. Glossary: heating
#'   degree-days and cooling degree-days, both from a base of 18 degrees C.
#'   <https://climate.weather.gc.ca/glossary_e.html>
#'
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
#' tavg <- 12 + 9 * season + rnorm(length(dates), sd = 3)
#' ck_heating_degree_days(tavg, dates)
ck_heating_degree_days <- function(tavg, dates, base = 18, period = "annual") {
  validate_number(base, "base")
  validate_temperature(tavg, "tavg")
  validate_dates(dates, length(tavg))
  period <- validate_period(period)

  hdd <- pmax(base - tavg, 0)
  result <- aggregate_by_period(hdd, dates, period, sum)
  build_result(result$periods, result$values, "heating_degree_days", "degree-days", period)
}

#' Cooling Degree Days
#'
#' Sum of `(Tavg - base)` for all days where daily average temperature is
#' above the base temperature (default 18 degrees C).
#'
#' @param tavg Numeric vector of daily average temperatures (degrees C).
#' @param dates Date vector of the same length as `tavg`.
#' @param base Numeric. Base temperature in degrees C (default 18).
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @inherit ck_heating_degree_days references
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
#' tavg <- 12 + 9 * season + rnorm(length(dates), sd = 3)
#' ck_cooling_degree_days(tavg, dates)
ck_cooling_degree_days <- function(tavg, dates, base = 18, period = "annual") {
  validate_number(base, "base")
  validate_temperature(tavg, "tavg")
  validate_dates(dates, length(tavg))
  period <- validate_period(period)

  cdd <- pmax(tavg - base, 0)
  result <- aggregate_by_period(cdd, dates, period, sum)
  build_result(result$periods, result$values, "cooling_degree_days", "degree-days", period)
}

#' Growing Degree Days
#'
#' Sum of `(Tavg - base)` for all days where daily average temperature is
#' above the base temperature (default 10 degrees C).
#'
#' @param tavg Numeric vector of daily average temperatures (degrees C).
#' @param dates Date vector of the same length as `tavg`.
#' @param base Numeric. Base temperature in degrees C (default 10).
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @references McMaster, G. S., & Wilhelm, W. W. (1997). Growing
#'   degree-days: one equation, two interpretations. *Agricultural and
#'   Forest Meteorology*, 87(4), 291-300.
#'   \doi{10.1016/S0168-1923(97)00027-0}
#'
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
#' tavg <- 12 + 9 * season + rnorm(length(dates), sd = 3)
#' ck_growing_degree_days(tavg, dates)
ck_growing_degree_days <- function(tavg, dates, base = 10, period = "annual") {
  validate_number(base, "base")
  validate_temperature(tavg, "tavg")
  validate_dates(dates, length(tavg))
  period <- validate_period(period)

  gdd <- pmax(tavg - base, 0)
  result <- aggregate_by_period(gdd, dates, period, sum)
  build_result(result$periods, result$values, "growing_degree_days", "degree-days", period)
}

#' Diurnal Temperature Range
#'
#' Mean daily temperature range (Tmax - Tmin) per period.
#'
#' @param tmin Numeric vector of daily minimum temperatures (degrees C).
#' @param tmax Numeric vector of daily maximum temperatures (degrees C).
#' @param dates Date vector of the same length as `tmin` and `tmax`.
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @inherit ck_frost_days references
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
#' tmax <- 15 + 10 * season + rnorm(length(dates), sd = 3)
#' tmin <- tmax - 8 - abs(rnorm(length(dates)))
#' ck_diurnal_range(tmin, tmax, dates)
ck_diurnal_range <- function(tmin, tmax, dates, period = "annual") {
  validate_temperature(tmin, "tmin")
  validate_temperature(tmax, "tmax")
  validate_dates(dates, length(tmin))
  period <- validate_period(period)
  if (length(tmin) != length(tmax)) {
    cli::cli_abort("{.arg tmin} and {.arg tmax} must have the same length.")
  }
  validate_tmin_tmax(tmin, tmax)

  dtr <- tmax - tmin
  result <- aggregate_by_period(dtr, dates, period, mean)
  build_result(result$periods, result$values, "diurnal_range", "\u00b0C", period)
}

#' Warm Spell Duration Index (WSDI)
#'
#' ETCCDI canonical index WSDI. Annual count of days in spans of at least
#' six consecutive days where daily Tmax exceeds the 90th percentile of the
#' calendar-day distribution from a reference period (default 1961 to 1990).
#' The threshold is computed using a 5-day window centred on each calendar
#' day, pooled across the reference period. Annual aggregation only.
#'
#' @inheritParams ck_tx10p
#' @param min_spell Integer. Minimum spell length in days (default 6,
#'   the ETCCDI standard).
#' @param span_years Logical. If `TRUE` (default), a spell that crosses 31
#'   December counts in full in the year in which it ends. If `FALSE`, spells
#'   are cut at 31 December.
#'
#' @section Spells across the year end:
#' A spell belongs to the year in which it ends. That is the rule of the
#' RClimDex manual (Zhang and Yang 2004, Appendix C): a cold spell from 31
#' December 2000 to 6 January 2001 is counted towards 2001, so it adds seven
#' days to 2001 and none to 2000. A spell still running on the last day of
#' the record counts as ending there. A year wholly inside a longer spell is
#' `NA`, because no spell ends in it.
#'
#' climdex.pcic does not have this rule. By default it cuts spells at 31
#' December, which `span_years = FALSE` reproduces: each side then needs six
#' days of its own. With `spells.can.span.years = TRUE` it keeps the spell
#' and gives each year the days that fall in it.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @references
#' Zhang, X. et al. (2011). Indices for monitoring changes in extremes based
#' on daily temperature and precipitation data. *WIREs Climate Change*,
#' 2(6), 851-870. \doi{10.1002/wcc.147}
#'
#' Zhang, X., & Yang, F. (2004). *RClimDex (1.0) User Manual*. Climate
#' Research Branch, Environment Canada, Downsview, Ontario.
#' <https://etccdi.pacificclimate.org/RClimDex/RClimDexUserManual.doc>
#'
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmax <- 15 + 10 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
#'         rnorm(length(dates))
#' tail(ck_wsdi(tmax, dates))
ck_wsdi <- function(tmax, dates, ref_start = 1961L, ref_end = 1990L,
                    min_spell = 6L, span_years = TRUE) {
  validate_temperature(tmax, "tmax")
  validate_dates(dates, length(tmax))
  validate_flag(span_years, "span_years")
  d <- .daily_calendar(dates, tmax = tmax)
  dates <- d$dates
  tmax <- d$tmax

  thresholds <- .calendar_day_percentile(tmax, dates, 0.90,
                                         ref_start, ref_end, window = 5L)
  above <- tmax > thresholds[.calendar_day(dates)]
  min_spell <- validate_min_spell(min_spell)

  .spell_days_result(above, dates, min_spell, span_years, "wsdi")
}

#' Cold Spell Duration Index (CSDI)
#'
#' ETCCDI canonical index CSDI. Annual count of days in spans of at least
#' six consecutive days where daily Tmin falls below the 10th percentile of
#' the calendar-day distribution from a reference period (default 1961 to
#' 1990). Cold-side counterpart to [ck_wsdi()].
#'
#' @inheritParams ck_tn10p
#' @inheritParams ck_wsdi
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @inherit ck_wsdi references
#' @inheritSection ck_wsdi Spells across the year end
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmin <- 5 + 8 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
#'         rnorm(length(dates))
#' tail(ck_csdi(tmin, dates))
ck_csdi <- function(tmin, dates, ref_start = 1961L, ref_end = 1990L,
                    min_spell = 6L, span_years = TRUE) {
  validate_temperature(tmin, "tmin")
  validate_dates(dates, length(tmin))
  validate_flag(span_years, "span_years")
  d <- .daily_calendar(dates, tmin = tmin)
  dates <- d$dates
  tmin <- d$tmin

  thresholds <- .calendar_day_percentile(tmin, dates, 0.10,
                                         ref_start, ref_end, window = 5L)
  below <- tmin < thresholds[.calendar_day(dates)]
  min_spell <- validate_min_spell(min_spell)

  .spell_days_result(below, dates, min_spell, span_years, "csdi")
}

#' Days in spells for each year, as a WSDI or CSDI result
#'
#' `beyond` is TRUE where the day passes its threshold and NA where it cannot
#' be judged, because the value or the threshold is missing; those days count
#' as missing. With `span_years`, the days of a spell go to the year of its
#' last day.
#' @noRd
.spell_days_result <- function(beyond, dates, min_spell, span_years, index) {
  years <- get_periods(dates, "annual")
  labels <- unique(years)
  if (span_years) {
    runs <- rle(.find_spells(beyond, min_spell))
    credit <- numeric(length(beyond))
    credit[cumsum(runs$lengths)] <- ifelse(runs$values, runs$lengths, 0)
    in_spell <- inverse.rle(runs)
    values <- vapply(labels, function(y) {
      k <- years == y
      if (all(in_spell[k]) && all(credit[k] == 0)) return(NA_real_)
      sum(credit[k])
    }, numeric(1))
  } else {
    values <- vapply(labels, function(y) {
      as.numeric(sum(.find_spells(beyond[years == y], min_spell)))
    }, numeric(1))
  }
  values <- .mask_incomplete_periods(values, !is.na(beyond), dates, "annual")
  build_result(labels, values, index, "days", "annual")
}

#' Warm Spell Days (Series-Quantile Approximation)
#'
#' Count the number of days in warm spells, where a warm spell is defined
#' as at least six consecutive days with Tmax above the `threshold`
#' quantile of the full input series. This is a quick approximation
#' driven by a single series-wide quantile, and does not require a
#' reference period. A spell can cross a month or year end, and each day
#' counts in the period it falls in.
#'
#' For the canonical ETCCDI WSDI definition (1961-1990 calendar-day base,
#' six-day spell rule), use [ck_wsdi()].
#'
#' The quantile is estimated with the Hyndman and Fan type 8 estimator,
#' matching every other percentile in `climatekit`. Before v0.2.1 this
#' function alone used R's default type 7. The two estimators differ by
#' order 1/n, so counts rarely change on multi-year daily series.
#'
#' @param tmax Numeric vector of daily maximum temperatures (degrees C).
#' @param dates Date vector of the same length as `tmax`.
#' @param threshold Numeric. Quantile threshold (default 0.9, i.e. 90th
#'   percentile).
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' dates <- as.Date("2024-01-01") + 0:364
#' set.seed(42)
#' tmax <- rnorm(365, mean = 20, sd = 5)
#' ck_warm_spell(tmax, dates)
ck_warm_spell <- function(tmax, dates, threshold = 0.9, period = "annual") {
  validate_number(threshold, "threshold")
  if (threshold <= 0 || threshold >= 1) {
    cli::cli_abort("{.arg threshold} must be between 0 and 1, such as 0.9.")
  }
  validate_temperature(tmax, "tmax")
  validate_dates(dates, length(tmax))
  period <- validate_period(period)
  d <- .daily_calendar(dates, tmax = tmax)
  dates <- d$dates
  tmax <- d$tmax

  thresh_val <- stats::quantile(tmax, threshold, na.rm = TRUE,
                                names = FALSE, type = 8L)
  above <- !is.na(tmax) & tmax > thresh_val

  in_spell <- .find_spells(above, 6L)

  result <- count_by_period(in_spell, dates, period, ok = !is.na(tmax))
  build_result(result$periods, result$values, "warm_spell", "days", period)
}
