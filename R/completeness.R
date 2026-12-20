#' Data completeness by period
#'
#' Counts the missing days in each year or month of a daily series and
#' says whether the period passes the completeness rule that every
#' period-aggregated `climatekit` index applies.
#'
#' @section Missing data:
#' A missing day is not a dry, frost-free or average day. Every index that
#' aggregates daily data over a period follows the ETCCDI completeness rule
#' (Zhang et al. 2011; `max.missing.days` in climdex.pcic): a month with
#' more than 3 missing days, or a year with more than 15, is `NA`. Seasonal
#' indices need every month of their season to pass the monthly rule. A
#' day is missing when its value is `NA` or its date is absent from
#' `dates`, so the partial first and last years of a record are `NA` too.
#' Use [ck_completeness()] to see which periods pass, and
#' `options(climatekit.missing = "ignore")` to compute over whatever days
#' are present, as `climatekit` did before 0.3.0. [ck_spi()] and
#' [ck_spei()] always need complete months, because a partial monthly total
#' cannot be fitted.
#'
#' @param x Numeric vector of daily values.
#' @param dates Date vector of the same length as `x`.
#' @param period Character. `"annual"` (default) or `"monthly"`.
#'
#' @return A data frame with columns `period`, `n_days` (days in the
#'   calendar period), `n_missing` and `complete`.
#'
#' @references
#' Zhang, X., Alexander, L., Hegerl, G. C., Jones, P., Klein Tank, A.,
#' Peterson, T. C., Trewin, B., & Zwiers, F. W. (2011). Indices for
#' monitoring changes in extremes based on daily temperature and
#' precipitation data. *WIREs Climate Change*, 2(6), 851-870.
#' \doi{10.1002/wcc.147}
#'
#' @export
#' @examples
#' dates <- seq(as.Date("2020-01-01"), as.Date("2021-12-31"), by = "day")
#' tmin <- rep(1, length(dates))
#' tmin[1:40] <- NA # 40 days missing in 2020
#' ck_completeness(tmin, dates)
#' ck_completeness(tmin, dates, period = "monthly")[1:3, ]
ck_completeness <- function(x, dates, period = "annual") {
  validate_numeric(x, "x")
  validate_dates(dates, length(x))
  period <- validate_period(period)

  labels <- unique(get_periods(dates, period))
  n_missing <- .missing_days_by_period(!is.na(x), dates, period)
  n_days <- n_missing +
    as.numeric(table(factor(get_periods(dates, period)[!is.na(x) & !duplicated(dates)],
                            levels = labels)))

  data.frame(
    period = period_to_date(labels, period),
    n_days = n_days,
    n_missing = n_missing,
    complete = n_missing <= .max_missing_days(period),
    stringsAsFactors = FALSE
  )
}
