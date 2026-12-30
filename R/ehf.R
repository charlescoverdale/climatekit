# Excess Heat Factor (EHF) of Nairn & Fawcett (2013), with the minimum of the
# same date, as in climpact. Theirs is the minimum that follows the maximum.
#
# EHF combines a "significance" component (excess of recent 3-day mean
# daily temperature over the long-run 95th percentile from a reference
# period) with an "acclimatisation" component (excess of recent 3-day
# mean over the previous 30-day mean). EHF > 0 indicates heatwave
# conditions; larger values indicate more severe / less-acclimatised
# events.
#
#   DMT(i)        = (TX(i) + TN(i)) / 2
#   T(i, 3)       = mean(DMT(i-2 .. i))
#   T(i, 30)      = mean(DMT(i-32 .. i-3))
#   T95           = 95th percentile of DMT over the reference period
#   EHIsig(i)     = T(i, 3) - T95
#   EHIaccl(i)    = T(i, 3) - T(i, 30)
#   EHF(i)        = EHIsig(i) * max(EHIaccl(i), 1)
#
# Reference: Nairn JR, Fawcett RJB (2013). Defining heatwaves: heatwave
# defined as a heat-impact event servicing all community and business
# sectors in Australia. CAWCR Technical Report No. 060.

#' Compute daily Excess Heat Factor (Nairn & Fawcett 2013)
#'
#' Internal helper that returns the daily EHF time series alongside
#' its `T(i, 3)` and `T95` building blocks. Used by [ck_ehf()] and
#' available for users who need event-level rather than annual output.
#' @noRd
.ck_ehf_daily <- function(tmax, tmin, dates,
                          ref_start = 1961L, ref_end = 1990L) {
  validate_temperature(tmax, "tmax")
  validate_temperature(tmin, "tmin")
  validate_dates(dates, length(tmax))
  if (length(tmax) != length(tmin)) {
    cli::cli_abort("{.arg tmax} and {.arg tmin} must have the same length.")
  }
  validate_tmin_tmax(tmin, tmax)
  d <- .daily_calendar(dates, tmax = tmax, tmin = tmin)
  dates <- d$dates
  tmax <- d$tmax
  tmin <- d$tmin

  dmt <- (tmax + tmin) / 2
  n <- length(dmt)

  if (n < 33L) {
    cli::cli_abort(c(
      "The record is too short for EHF: {n} day{?s}, and at least 33 are needed.",
      "i" = "EHF compares a 3-day mean with the 30 days before it."
    ))
  }

  # T(i, 3): trailing 3-day mean of DMT (i-2..i). All three days are needed:
  # a mean over the days present would turn one warm day into a heatwave.
  t3 <- rep(NA_real_, n)
  t3[3:n] <- (dmt[1:(n - 2L)] + dmt[2:(n - 1L)] + dmt[3:n]) / 3

  # T(i, 30): mean of DMT over the 30 days BEFORE the recent 3-day window
  # (i-32..i-3). Requires at least 33 days of history.
  t30 <- rep(NA_real_, n)
  for (i in 33:n) {
    win <- dmt[(i - 32L):(i - 3L)]
    if (all(is.na(win))) next
    t30[i] <- mean(win, na.rm = TRUE)
  }

  # T95: 95th percentile of DMT over the reference period.
  in_ref <- .in_reference(dates, dmt, ref_start, ref_end)
  t95 <- stats::quantile(dmt[in_ref], 0.95, na.rm = TRUE,
                         names = FALSE, type = 8L)

  ehi_sig  <- t3 - t95
  ehi_accl <- t3 - t30
  # Nairn & Fawcett (2013): the max(1, .) applies to the acclimatisation
  # term, not the significance term. EHF is positive only when the recent
  # 3-day mean exceeds T95, which is what makes it a heat metric;
  # acclimatisation can only amplify an already-significant event.
  ehf <- ehi_sig * pmax(ehi_accl, 1)

  list(dates = dates, dmt = dmt, t3 = t3, t30 = t30, t95 = t95,
       ehi_sig = ehi_sig, ehi_accl = ehi_accl, ehf = ehf)
}

#' Excess Heat Factor (EHF, Nairn & Fawcett 2013)
#'
#' Annual summary of the daily Excess Heat Factor heatwave intensity
#' metric. EHF combines a 3-day mean daily temperature anomaly above
#' the 95th percentile of the reference period with an acclimatisation
#' term (3-day mean minus previous 30-day mean). A positive EHF
#' indicates heatwave conditions; larger values indicate more severe
#' or less-acclimatised events. This is the operational heatwave
#' metric used by the Australian Bureau of Meteorology.
#'
#' Each day's EHF uses the mean of that day and the two before it. Nairn
#' and Fawcett (2013) label the same three days by the first of them, so
#' their dates are two days earlier. Their reference period is 1971 to
#' 2000; the default here is 1961 to 1990.
#'
#' The mean temperature of a day is that of its maximum and its minimum, as in
#' climpact. Nairn and Fawcett average the maximum with the minimum of the night after
#' it, which Australian records date to the next day. For that, pass
#' `tmin = pmin(c(tmin[-1], NA), tmax)` with one row for every day. The `pmin()` is for
#' the rare night that is warmer than the day before it. At Adelaide Airport the yearly
#' sum is then 6 percent lower on average.
#'
#' Three annual summaries are exposed via the `stat` argument:
#' \itemize{
#'   \item \code{"max"} (default): peak EHF in the year. Strongest
#'         single-day intensity.
#'   \item \code{"n_positive"}: count of days with `EHF > 0`. This is
#'         fewer than the number of days in heatwaves: each value covers
#'         three days, so climpact also counts the two days before the
#'         first.
#'   \item \code{"sum_positive"}: sum of EHF on days with `EHF > 0`.
#'         A severity-weighted total.
#' }
#'
#' @param tmax Numeric vector of daily maximum temperatures (degrees C).
#' @param tmin Numeric vector of daily minimum temperatures (degrees C).
#' @param dates Date vector of the same length as `tmax`. Must contain
#'   data covering the reference period.
#' @param ref_start,ref_end Integer. Reference period boundary years
#'   (inclusive). Defaults to 1961 and 1990.
#' @param stat One of `"max"`, `"n_positive"`, or `"sum_positive"`.
#' @param season Character. `"calendar"` (default) summarises calendar
#'   years. `"july_june"` summarises years starting 1 July, the Australian
#'   heatwave season, so a southern summer is not split at 31 December;
#'   `period` is then the 1 July on which the year starts.
#'
#' @details
#' EHF needs all three days of the 3-day mean, so one missing day leaves
#' three days without EHF; the 30-day mean uses the days available. A year
#' with more than 15 days of missing EHF is `NA`. EHF also needs the 32
#' preceding days, so the first year of a record is usually `NA` and a
#' record of fewer than 33 days is an error.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @references
#' Nairn, J. R., & Fawcett, R. J. B. (2013). Defining heatwaves:
#' heatwave defined as a heat-impact event servicing all community and
#' business sectors in Australia. *CAWCR Technical Report No. 060*.
#'
#' Perkins, S. E., & Alexander, L. V. (2013). On the measurement of heat
#' waves. *Journal of Climate*, 26(13), 4500-4517.
#' \doi{10.1175/JCLI-D-12-00383.1}.
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' s <- 2 * pi * as.integer(format(dates, "%j")) / 365
#' tmax <- 20 + 10 * sin(s) + rnorm(length(dates))
#' tmin <- 10 +  8 * sin(s) + rnorm(length(dates))
#' tail(ck_ehf(tmax, tmin, dates))
ck_ehf <- function(tmax, tmin, dates,
                   ref_start = 1961L, ref_end = 1990L,
                   stat = c("max", "n_positive", "sum_positive"),
                   season = c("calendar", "july_june")) {
  stat <- match.arg(stat)
  season <- match.arg(season)

  daily <- .ck_ehf_daily(tmax, tmin, dates, ref_start, ref_end)
  ehf <- daily$ehf
  dates <- daily$dates

  years <- .season_years(dates, season)
  unique_years <- sort(unique(years))

  values <- vapply(unique_years, function(yr) {
    sel <- years == yr
    e <- ehf[sel]
    e <- e[!is.na(e)]
    if (length(e) == 0L) return(NA_real_)
    switch(stat,
      "max"          = max(e),
      "n_positive"   = as.numeric(sum(e > 0)),
      "sum_positive" = sum(e[e > 0])
    )
  }, numeric(1))
  incomplete <- .incomplete_seasons(unique_years, !is.na(ehf), dates, years,
                                    season)
  values[incomplete] <- NA_real_

  unit <- switch(stat,
    "max"          = "\u00b0C^2",
    "n_positive"   = "days",
    "sum_positive" = "\u00b0C^2"
  )

  data.frame(
    period = .season_bounds(unique_years, season)$start,
    value = values,
    index = paste0("ehf_", stat),
    unit = unit,
    stringsAsFactors = FALSE
  )
}
