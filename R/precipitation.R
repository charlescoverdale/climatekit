#' Maximum Consecutive Dry Days
#'
#' Maximum number of consecutive days with precipitation below a threshold.
#' This is the ETCCDI **CDD** index.
#'
#' Note: `CDD` also denotes climpact's cooling degree days, which is
#' unrelated and is implemented in [ck_cooling_degree_days()]. In
#' [ck_compute()] the name `"cdd"` resolves here, to consecutive dry days;
#' `"consecutive_dry_days"` is accepted as an unambiguous alias.
#'
#' @param precip Numeric vector of daily precipitation (mm).
#' @param dates Date vector of the same length as `precip`.
#' @param threshold Numeric. Dry day threshold in mm (default 1).
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#' @param span_years Logical. If `TRUE` (default), an annual value counts
#'   the whole of a spell that began in an earlier year. If `FALSE`, spells
#'   are cut at 31 December.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @section Spells across the year end:
#' A dry spell belongs to the year in which it ends and keeps its full
#' length, as in climdex.pcic (`spells.can.span.years = TRUE`), so a value
#' can exceed 366 days. A spell still running on the last day of the record
#' counts as ending there. A year that is dry throughout, inside a longer
#' spell, is `NA` because no spell ends in it. Use `span_years = FALSE` to
#' count only days within the year, as `climatekit` did before 0.3.0.
#' Monthly values always count days within the month.
#'
#' @inherit ck_frost_days references
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
#' precip <- ifelse(runif(length(dates)) < 0.4,
#'                  rgamma(length(dates), shape = 0.8, rate = 0.15), 0)
#' ck_dry_days(precip, dates)
ck_dry_days <- function(precip, dates, threshold = 1, period = "annual",
                        span_years = TRUE) {
  validate_number(threshold, "threshold")
  validate_precip(precip, "precip")
  validate_dates(dates, length(precip))
  period <- validate_period(period)
  if (!is.logical(span_years) || length(span_years) != 1L ||
      is.na(span_years)) {
    cli::cli_abort("{.arg span_years} must be {.val TRUE} or {.val FALSE}.")
  }
  d <- .daily_calendar(dates, precip = precip)
  dates <- d$dates
  precip <- d$precip

  values <- .longest_spell(precip < threshold, dates, period, span_years)
  values <- .mask_incomplete_periods(values, !is.na(precip), dates, period)

  build_result(unique(get_periods(dates, period)), values, "dry_days", "days",
               period)
}

#' Maximum Consecutive Wet Days
#'
#' Maximum number of consecutive days with precipitation at or above a
#' threshold. This is the ETCCDI **CWD** index.
#'
#' Note: the same letters CWD also denote the **cold-wave duration**
#' index, which is unrelated and is implemented in [ck_cwd()]. In
#' [ck_compute()] the name `"cwd"` resolves to cold-wave duration, not to
#' this function; use `"wet_days"` or the unambiguous alias
#' `"consecutive_wet_days"` for consecutive wet days.
#'
#' @param precip Numeric vector of daily precipitation (mm).
#' @param dates Date vector of the same length as `precip`.
#' @param threshold Numeric. Wet day threshold in mm (default 1).
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#' @param span_years Logical. If `TRUE` (default), an annual value counts
#'   the whole of a spell that began in an earlier year. If `FALSE`, spells
#'   are cut at 31 December.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @section Spells across the year end:
#' A wet spell belongs to the year in which it ends and keeps its full
#' length, as in climdex.pcic (`spells.can.span.years = TRUE`), so a value
#' can exceed 366 days. A spell still running on the last day of the record
#' counts as ending there. A year that is wet throughout, inside a longer
#' spell, is `NA` because no spell ends in it. Use `span_years = FALSE` to
#' count only days within the year, as `climatekit` did before 0.3.0.
#' Monthly values always count days within the month.
#'
#' @inherit ck_frost_days references
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
#' precip <- ifelse(runif(length(dates)) < 0.4,
#'                  rgamma(length(dates), shape = 0.8, rate = 0.15), 0)
#' ck_wet_days(precip, dates)
ck_wet_days <- function(precip, dates, threshold = 1, period = "annual",
                        span_years = TRUE) {
  validate_number(threshold, "threshold")
  validate_precip(precip, "precip")
  validate_dates(dates, length(precip))
  period <- validate_period(period)
  if (!is.logical(span_years) || length(span_years) != 1L ||
      is.na(span_years)) {
    cli::cli_abort("{.arg span_years} must be {.val TRUE} or {.val FALSE}.")
  }
  d <- .daily_calendar(dates, precip = precip)
  dates <- d$dates
  precip <- d$precip

  values <- .longest_spell(precip >= threshold, dates, period, span_years)
  values <- .mask_incomplete_periods(values, !is.na(precip), dates, period)

  build_result(unique(get_periods(dates, period)), values, "wet_days", "days",
               period)
}

#' Total Wet-Day Precipitation (PRCPTOT)
#'
#' Annual or monthly total precipitation in wet days, where a wet day is
#' a day with precipitation at or above `wet_day_threshold` mm (default
#' 1 mm, the ETCCDI standard). This is the canonical ETCCDI 'PRCPTOT'
#' definition (Alexander et al. 2006; Zhang et al. 2011).
#'
#' Sub-threshold trace amounts are excluded. Pass
#' `wet_day_threshold = 0` to recover the previous behaviour of
#' summing all daily values.
#'
#' A missing day is not a dry day. A month with more than 3 missing days is
#' `NA`, and so is a year with more than 15 or with any month that fails:
#' the ETCCDI completeness rule (Zhang et al. 2011), as in climdex.pcic. A
#' day is missing when its value is `NA` or its date is absent from
#' `dates`, so a partial first or last year of a record is `NA` too.
#'
#' @param precip Numeric vector of daily precipitation (mm).
#' @param dates Date vector of the same length as `precip`.
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#' @param wet_day_threshold Numeric (mm). Days with precipitation
#'   strictly below this threshold are excluded from the sum. Default 1.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @inherit ck_frost_days references
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' precip <- rgamma(length(dates), shape = 0.5, rate = 0.2)
#' ck_total_precip(precip, dates)
#'
#' # A year with more than 15 missing days has no total
#' precip[1:20] <- NA
#' ck_total_precip(precip, dates)
ck_total_precip <- function(precip, dates, period = "annual",
                            wet_day_threshold = 1) {
  validate_precip(precip, "precip")
  validate_dates(dates, length(precip))
  period <- validate_period(period)
  if (!is.numeric(wet_day_threshold) || length(wet_day_threshold) != 1L ||
      !is.finite(wet_day_threshold) || wet_day_threshold < 0) {
    cli::cli_abort("{.arg wet_day_threshold} must be a single non-negative numeric value.")
  }

  # Apply ETCCDI wet-day filter: sum only days with precip >= threshold.
  # A missing day stays NA rather than counting as a dry day, and periods
  # with too many missing days are NA.
  contribution <- ifelse(precip >= wet_day_threshold, precip, 0)

  result <- aggregate_by_period(contribution, dates, period, sum)
  build_result(result$periods, result$values, "total_precip", "mm", period)
}

#' Heavy Precipitation Days
#'
#' Count of days with precipitation at or above a threshold (default 10 mm).
#'
#' @param precip Numeric vector of daily precipitation (mm).
#' @param dates Date vector of the same length as `precip`.
#' @param threshold Numeric. Threshold in mm (default 10).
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
#' precip <- ifelse(runif(length(dates)) < 0.4,
#'                  rgamma(length(dates), shape = 0.8, rate = 0.15), 0)
#' ck_heavy_precip(precip, dates)
ck_heavy_precip <- function(precip, dates, threshold = 10, period = "annual") {
  validate_number(threshold, "threshold")
  validate_precip(precip, "precip")
  validate_dates(dates, length(precip))
  period <- validate_period(period)

  result <- count_by_period(precip >= threshold, dates, period)
  build_result(result$periods, result$values, "heavy_precip", "days", period)
}

#' Very Heavy Precipitation Days
#'
#' Count of days with precipitation at or above a threshold (default 20 mm).
#'
#' @param precip Numeric vector of daily precipitation (mm).
#' @param dates Date vector of the same length as `precip`.
#' @param threshold Numeric. Threshold in mm (default 20).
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
#' precip <- ifelse(runif(length(dates)) < 0.4,
#'                  rgamma(length(dates), shape = 0.8, rate = 0.15), 0)
#' ck_very_heavy_precip(precip, dates)
ck_very_heavy_precip <- function(precip, dates, threshold = 20, period = "annual") {
  validate_number(threshold, "threshold")
  validate_precip(precip, "precip")
  validate_dates(dates, length(precip))
  period <- validate_period(period)

  result <- count_by_period(precip >= threshold, dates, period)
  build_result(result$periods, result$values, "very_heavy_precip", "days", period)
}

#' Maximum 1-Day Precipitation
#'
#' Maximum precipitation recorded in a single day per period.
#'
#' @param precip Numeric vector of daily precipitation (mm).
#' @param dates Date vector of the same length as `precip`.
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
#' precip <- ifelse(runif(length(dates)) < 0.4,
#'                  rgamma(length(dates), shape = 0.8, rate = 0.15), 0)
#' ck_max_1day_precip(precip, dates)
ck_max_1day_precip <- function(precip, dates, period = "annual") {
  validate_precip(precip, "precip")
  validate_dates(dates, length(precip))
  period <- validate_period(period)

  result <- aggregate_by_period(precip, dates, period, max)
  build_result(result$periods, result$values, "max_1day_precip", "mm", period)
}

#' Maximum 5-Day Precipitation
#'
#' Maximum precipitation total over any 5 consecutive days per period. This
#' is the ETCCDI **Rx5day** index.
#'
#' A five-day total belongs to the period that holds its last day, the
#' ETCCDI definition (Zhang et al. 2011), so a storm that crosses a month or
#' year end counts in full in the later period. Totals that include a
#' missing day are left out. By default `climdex.rx5day()` in climdex.pcic
#' assigns each total to its middle day instead; it agrees with this
#' function when called with `center.mean.on.last.day = TRUE`.
#'
#' @param precip Numeric vector of daily precipitation (mm).
#' @param dates Date vector of the same length as `precip`.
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
#' precip <- ifelse(runif(length(dates)) < 0.4,
#'                  rgamma(length(dates), shape = 0.8, rate = 0.15), 0)
#' ck_max_5day_precip(precip, dates)
ck_max_5day_precip <- function(precip, dates, period = "annual") {
  validate_precip(precip, "precip")
  validate_dates(dates, length(precip))
  period <- validate_period(period)
  d <- .daily_calendar(dates, precip = precip)
  dates <- d$dates
  precip <- d$precip

  periods <- get_periods(dates, period)
  unique_periods <- unique(periods)

  # Total of the five days ending on each day, over the whole record. It is
  # NA for the first four days and wherever a day is missing.
  n <- length(precip)
  rolling5 <- rep(NA_real_, n)
  if (n >= 5L) {
    rolling5[5:n] <- precip[1:(n - 4L)] + precip[2:(n - 3L)] +
      precip[3:(n - 2L)] + precip[4:(n - 1L)] + precip[5:n]
  }

  values <- vapply(unique_periods, function(p) {
    x <- rolling5[periods == p]
    if (all(is.na(x))) return(NA_real_)
    max(x, na.rm = TRUE)
  }, numeric(1))
  values <- .mask_incomplete_periods(values, !is.na(precip), dates, period)

  build_result(unique_periods, values, "max_5day_precip", "mm", period)
}

#' Precipitation Intensity (SDII)
#'
#' Mean precipitation on wet days (days with precipitation >= 1 mm).
#' Also known as the Simple Daily Intensity Index.
#'
#' @param precip Numeric vector of daily precipitation (mm).
#' @param dates Date vector of the same length as `precip`.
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
#' precip <- ifelse(runif(length(dates)) < 0.4,
#'                  rgamma(length(dates), shape = 0.8, rate = 0.15), 0)
#' ck_precip_intensity(precip, dates)
ck_precip_intensity <- function(precip, dates, period = "annual") {
  validate_precip(precip, "precip")
  validate_dates(dates, length(precip))
  period <- validate_period(period)
  d <- .daily_calendar(dates, precip = precip)
  dates <- d$dates
  precip <- d$precip

  periods <- get_periods(dates, period)
  unique_periods <- unique(periods)

  values <- vapply(unique_periods, function(p) {
    pp <- precip[periods == p]
    pp <- pp[!is.na(pp)]
    if (length(pp) == 0L) return(NA_real_)
    wet <- pp[pp >= 1]
    if (length(wet) == 0L) return(0)
    mean(wet)
  }, numeric(1))
  values <- .mask_incomplete_periods(values, !is.na(precip), dates, period)

  build_result(unique_periods, values, "precip_intensity", "mm/day", period)
}

#' Very Wet Days Total (R95p)
#'
#' ETCCDI canonical index R95p. Annual total precipitation on days where
#' daily precipitation exceeds the 95th percentile of wet-day precipitation
#' in a reference period (default 1961 to 1990). A wet day is one with
#' precipitation at or above 1 mm. The threshold is a single value derived
#' from all wet days in the reference period (not calendar-day specific).
#'
#' Years and months with too many missing days are `NA`, by the same rule as
#' [ck_total_precip()].
#'
#' @param precip Numeric vector of daily precipitation (mm).
#' @param dates Date vector of the same length as `precip`. Must contain
#'   data covering the reference period.
#' @param ref_start,ref_end Integer. Reference period boundary years
#'   (inclusive). Defaults to 1961 and 1990.
#' @param period Character. Aggregation period: `"annual"` (default) or
#'   `"monthly"`.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @inherit ck_frost_days references
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' precip <- pmax(rgamma(length(dates), shape = 0.4, scale = 8) - 1, 0)
#' tail(ck_r95p(precip, dates))
ck_r95p <- function(precip, dates, ref_start = 1961L, ref_end = 1990L,
                    period = "annual") {
  .precip_pct_total(precip, dates, 0.95, ref_start, ref_end, period, "r95p")
}

#' Extremely Wet Days Total (R99p)
#'
#' ETCCDI canonical index R99p. Annual total precipitation on days where
#' daily precipitation exceeds the 99th percentile of wet-day precipitation
#' in a reference period (default 1961 to 1990). Same convention as
#' [ck_r95p()], including its missing-data rule.
#'
#' @inheritParams ck_r95p
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @inherit ck_frost_days references
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' precip <- pmax(rgamma(length(dates), shape = 0.4, scale = 8) - 1, 0)
#' tail(ck_r99p(precip, dates))
ck_r99p <- function(precip, dates, ref_start = 1961L, ref_end = 1990L,
                    period = "annual") {
  .precip_pct_total(precip, dates, 0.99, ref_start, ref_end, period, "r99p")
}

#' Implementation backbone for R95p / R99p
#' @noRd
.precip_pct_total <- function(precip, dates, percentile,
                              ref_start, ref_end, period, index_name) {
  validate_precip(precip, "precip")
  validate_dates(dates, length(precip))
  period <- validate_period(period)

  in_ref <- .in_reference(dates, precip, ref_start, ref_end)

  ref_wet <- precip[in_ref]
  ref_wet <- ref_wet[!is.na(ref_wet) & ref_wet >= 1]
  if (length(ref_wet) == 0L) {
    cli::cli_abort(
      "No wet days (precip >= 1 mm) in reference period {ref_start}-{ref_end}."
    )
  }
  threshold <- stats::quantile(ref_wet, percentile, names = FALSE,
                               na.rm = TRUE, type = 8L)

  # NA on missing days, so they are not counted as days without rain.
  exceeds <- precip >= 1 & precip > threshold

  contribution <- ifelse(exceeds, precip, 0)
  result <- aggregate_by_period(contribution, dates, period, sum)
  build_result(result$periods, result$values, index_name, "mm", period)
}

#' Max consecutive TRUE values in a logical vector
#' @noRd
max_consecutive <- function(x) {
  if (length(x) == 0 || all(is.na(x))) return(0)
  x[is.na(x)] <- FALSE
  if (!any(x)) return(0)
  r <- rle(x)
  max(r$lengths[r$values])
}

#' Longest spell in each period
#'
#' `dates` must be a complete calendar (`.daily_calendar()`). Annual spells
#' that cross 31 December go to the year in which they end, as in
#' climdex.pcic: a year in which none ends gives 0, or NA when no day of it
#' is known to be outside a spell. Otherwise spells are cut at the end of
#' each period.
#' @noRd
.longest_spell <- function(condition, dates, period, span_years = TRUE) {
  periods <- get_periods(dates, period)
  unique_periods <- unique(periods)
  if (period != "annual" || !span_years) {
    return(vapply(unique_periods, function(p) {
      max_consecutive(condition[periods == p])
    }, numeric(1)))
  }
  runs <- rle(condition %in% TRUE)
  ended <- numeric(length(condition))
  ended[cumsum(runs$lengths)] <- ifelse(runs$values, runs$lengths, 0)
  vapply(unique_periods, function(p) {
    longest <- max(ended[periods == p])
    if (longest == 0 && !any(condition[periods == p] %in% FALSE)) {
      return(NA_real_)
    }
    longest
  }, numeric(1))
}
