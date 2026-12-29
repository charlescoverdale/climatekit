# Trend analysis for climate index series.
#
# ck_trend() is a post-processor, not an index, so it gets no row in
# .ck_index_table().

#' Trend test and slope for a climate index series
#'
#' Mann-Kendall test for a monotonic trend, with Sen's (1968) slope and its
#' Gilbert (1987) confidence interval. Takes the tidy output of any `ck_*`
#' function (or several stacked with `rbind()`) and returns one row per
#' index, or per group given in `by`.
#'
#' Give it one value a year. Monthly values carry the cycle of the seasons,
#' which hides a trend: in simulated 40-year records with a trend that the
#' yearly means always showed, the monthly values showed it 3 times in 100.
#' An index with overlapping months, such as a 12-month SPI, fails the other
#' way: on 50 years of random rain without a trend, more than half the tests
#' were "significant". So more than one value a year gives a warning. Use
#' `period = "annual"`, or take one calendar month at a time, such as every
#' December of a 12-month SPI.
#'
#' With an SPI or SPEI of more than 12 months, one December still shares months
#' with the next. On 60 years of random rain, the Decembers had a "significant"
#' trend in 15 records of 100 at 24 months and in 33 at 48. With
#' `correction = "pw"` it was 1 and 2, so use that; the other two corrections
#' gave 11 or more.
#'
#' Serial correlation inflates Mann-Kendall significance: on AR(1) noise
#' with lag-1 autocorrelation 0.5 and 60 years, the uncorrected test finds
#' a "significant" trend about a quarter of the time at the 5 per cent
#' level. Three standard corrections are available, and they trade false
#' positives against power:
#' \describe{
#'   \item{`"pw"`}{Pre-whitening (von Storch 1995). If the lag-1
#'     autocorrelation is significant at 5 per cent, that AR(1) component is
#'     removed before testing. Holds the false-positive rate at nominal but
#'     loses power (Bayazit and Onoz 2007), because a trend itself raises
#'     the lag-1 autocorrelation.}
#'   \item{`"tfpw"`}{Trend-free pre-whitening (Yue et al. 2002). As `"pw"`,
#'     but the autocorrelation is estimated on the series detrended with
#'     Sen's slope and the trend is added back before testing. Keeps power
#'     but, in the package's own simulations, rejects even more often than
#'     no correction on trendless autocorrelated data. Serinaldi and Kilsby
#'     (2016) also find the original method ineffective.}
#'   \item{`"hamed_rao"`}{The Hamed and Rao (1998) variance correction,
#'     using the significant autocorrelations of the ranks of the detrended
#'     series. In between the two.}
#' }
#' Sen's slope is always computed on the original series. The correction
#' changes `z` and `p_value`; `"hamed_rao"` also changes the slope interval,
#' which can become wider or narrower.
#'
#' Missing values are dropped, and the corrections treat the years either
#' side of a gap as neighbours. That matters little: with a quarter of 60
#' years missing at random, pairing true neighbours only moved the
#' false-positive rate of `"pw"` by 1.4 percentage points or less.
#'
#' @param x A data frame returned by a `ck_*` function, with columns
#'   `period` and `value` (and usually `index` and `unit`), or a numeric
#'   vector of values with `time`.
#' @param time Numeric or `Date` time points, used only when `x` is a
#'   numeric vector.
#' @param per Character. Unit of the slope: `"decade"` (default) or `"year"`.
#' @param correction Character. `"none"` (default), `"pw"`, `"tfpw"` or
#'   `"hamed_rao"`.
#' @param conf_level Confidence level for the slope interval. Default 0.95.
#' @param by Optional character vector of extra grouping columns in `x`,
#'   such as `"station"`. Results are always split by `index`. A period that
#'   appears twice within a group is an error.
#'
#' @return A data frame with the grouping columns and `n`, `tau`, `s`, `z`,
#'   `p_value`, `slope`, `slope_lower`, `slope_upper`, `unit` and
#'   `correction`. `unit` is the index unit followed by "per decade" or
#'   "per year". `tau` is Kendall's tau-b, which allows for tied values.
#'
#' @references
#' Bayazit, M., & Onoz, B. (2007). To prewhiten or not to prewhiten in
#' trend analysis? *Hydrological Sciences Journal*, 52(4), 611-624.
#' \doi{10.1623/hysj.52.4.611}
#'
#' Gilbert, R. O. (1987). *Statistical Methods for Environmental Pollution
#' Monitoring*. Van Nostrand Reinhold.
#'
#' Hamed, K. H., & Rao, A. R. (1998). A modified Mann-Kendall trend test for
#' autocorrelated data. *Journal of Hydrology*, 204(1-4), 182-196.
#' \doi{10.1016/S0022-1694(97)00125-X}
#'
#' Sen, P. K. (1968). Estimates of the regression coefficient based on
#' Kendall's tau. *Journal of the American Statistical Association*,
#' 63(324), 1379-1389. \doi{10.1080/01621459.1968.10480934}
#'
#' Serinaldi, F., & Kilsby, C. G. (2016). The importance of prewhitening in
#' change point analysis under persistence. *Stochastic Environmental
#' Research and Risk Assessment*, 30(2), 763-777.
#' \doi{10.1007/s00477-015-1041-5}
#'
#' von Storch, H. (1995). Misuses of statistical analysis in climate
#' research. In H. von Storch & A. Navarra (Eds.), *Analysis of Climate
#' Variability* (pp. 11-26). Springer. \doi{10.1007/978-3-662-03167-4_2}
#'
#' Yue, S., Pilon, P., Phinney, B., & Cavadias, G. (2002). The influence of
#' autocorrelation on the ability to detect trend in hydrological series.
#' *Hydrological Processes*, 16(9), 1807-1829. \doi{10.1002/hyp.1095}
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("2020-12-31"), by = "day")
#' yr <- as.integer(format(dates, "%Y")) - 1961
#' tmin <- 5 + 8 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
#'   0.03 * yr + rnorm(length(dates), sd = 3)
#' ck_trend(ck_frost_days(tmin, dates))
#'
#' # Several indices at once
#' ck_trend(rbind(ck_frost_days(tmin, dates), ck_tnn(tmin, dates)))
ck_trend <- function(x, time = NULL, per = c("decade", "year"),
                     correction = c("none", "pw", "tfpw", "hamed_rao"),
                     conf_level = 0.95, by = NULL) {
  per <- match.arg(per)
  correction <- match.arg(correction)
  if (!is.numeric(conf_level) || length(conf_level) != 1L ||
      conf_level <= 0 || conf_level >= 1) {
    cli::cli_abort("{.arg conf_level} must be a single number in (0, 1).")
  }

  if (is.numeric(x) && !is.data.frame(x)) {
    if (is.null(time) || length(time) != length(x)) {
      cli::cli_abort("{.arg time} must be supplied, the same length as {.arg x}.")
    }
    x <- data.frame(period = time, value = x, stringsAsFactors = FALSE)
  }
  if (!is.data.frame(x) || !all(c("period", "value") %in% names(x))) {
    cli::cli_abort("{.arg x} must be a {.fn ck_*} result with {.field period} and {.field value} columns.")
  }
  if (!"index" %in% names(x)) x$index <- "series"
  if (!"unit" %in% names(x)) x$unit <- NA_character_

  groups <- unique(c(by, "index"))
  absent <- setdiff(groups, names(x))
  if (length(absent) > 0L) {
    cli::cli_abort("Grouping column{?s} not found in {.arg x}: {.field {absent}}.")
  }

  scale <- if (per == "decade") 10 else 1
  key <- interaction(x[groups], drop = TRUE, lex.order = TRUE)
  pieces <- split(x, key)

  # Two values for one date cannot be put in time order, so S would depend
  # on the order of the rows
  repeated <- vapply(pieces, function(d) anyDuplicated(d$period) > 0L,
                     logical(1))
  if (any(repeated)) {
    cli::cli_abort(c(
      "{.arg x} has more than one value for the same period in {.val {names(pieces)[repeated][1]}}.",
      "i" = "For several stations, give the column that tells them apart in {.arg by}, for example {.code by = \"station\"}."
    ))
  }

  # The test takes the values as independent and alike, which the months of
  # a year are not
  within_year <- vapply(pieces, function(d) {
    anyDuplicated(floor(.ck_decimal_year(d$period[!is.na(d$value)]))) > 0L
  }, logical(1))
  if (any(within_year)) {
    cli::cli_warn(c(
      "{.arg x} has more than one value a year in {.val {names(pieces)[within_year][1]}}, so {.field p_value} cannot be trusted.",
      "i" = "Use {.code period = \"annual\"}, or test one calendar month at a time. For an index of more than 12 months, see {.code ?ck_trend}."
    ))
  }

  out <- lapply(pieces, function(d) {
    t <- .ck_decimal_year(d$period)
    r <- .ck_mann_kendall(d$value, t, correction, conf_level)
    unit <- d$unit[1]
    cbind(
      d[1L, groups, drop = FALSE],
      data.frame(
        n           = r$n,
        tau         = r$tau,
        s           = r$s,
        z           = r$z,
        p_value     = r$p_value,
        slope       = r$slope * scale,
        slope_lower = r$slope_lower * scale,
        slope_upper = r$slope_upper * scale,
        unit        = if (is.na(unit)) paste("per", per) else paste(unit, "per", per),
        correction  = correction,
        stringsAsFactors = FALSE
      )
    )
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

#' Convert a period column to decimal years
#' @noRd
.ck_decimal_year <- function(period) {
  if (inherits(period, "Date")) {
    yr <- as.integer(format(period, "%Y"))
    doy <- as.integer(format(period, "%j"))
    leap <- (yr %% 4L == 0L & yr %% 100L != 0L) | yr %% 400L == 0L
    return(yr + (doy - 1) / ifelse(leap, 366, 365))
  }
  if (is.numeric(period)) {
    return(as.numeric(period))
  }
  cli::cli_abort("{.field period} must be a {.cls Date} or numeric.")
}

#' Mann-Kendall S statistic, its no-autocorrelation variance and tau-b
#' @noRd
.ck_mk_s <- function(y) {
  n <- length(y)
  d <- outer(y, y, "-")
  s <- sum(sign(d[lower.tri(d)]))
  ties <- table(y)
  tp <- as.numeric(ties[ties > 1L])
  var_s <- (n * (n - 1) * (2 * n + 5) - sum(tp * (tp - 1) * (2 * tp + 5))) / 18
  pairs <- n * (n - 1) / 2
  tied <- sum(tp * (tp - 1) / 2)
  # Tau-b has no value when every observation is tied
  tau <- if (tied < pairs) s / sqrt(pairs * (pairs - tied)) else NA_real_
  list(s = s, var_s = var_s, tau = tau)
}

#' Sorted pairwise slopes (Theil-Sen)
#' @noRd
.ck_pairwise_slopes <- function(y, t) {
  dy <- outer(y, y, "-")
  dt <- outer(t, t, "-")
  keep <- lower.tri(dy) & dt != 0
  sort(dy[keep] / dt[keep])
}

#' Lag-1 autocorrelation
#' @noRd
.ck_acf1 <- function(x) {
  x <- x - mean(x)
  sum(x[-1] * x[-length(x)]) / sum(x^2)
}

#' Mann-Kendall test with Sen's slope
#' @noRd
.ck_mann_kendall <- function(y, t, correction = "none", conf_level = 0.95) {
  na_row <- list(n = 0L, tau = NA_real_, s = NA_real_, z = NA_real_,
                 p_value = NA_real_, slope = NA_real_,
                 slope_lower = NA_real_, slope_upper = NA_real_)
  ok <- !is.na(y) & !is.na(t)
  y <- y[ok]
  t <- t[ok]
  o <- order(t)
  y <- y[o]
  t <- t[o]
  n <- length(y)
  na_row$n <- n
  if (n < 4L) {
    cli::cli_warn("Fewer than 4 non-missing values; trend not computed.")
    return(na_row)
  }
  if (n < 10L) {
    cli::cli_warn("Only {n} non-missing values; the normal approximation is unreliable below 10.")
  }

  slopes <- .ck_pairwise_slopes(y, t)
  slope <- stats::median(slopes)

  # The series the test runs on
  y_test <- y
  if (correction == "pw") {
    r1 <- .ck_acf1(y)
    if (abs(r1) > stats::qnorm(0.975) / sqrt(n)) {
      y_test <- y[-1L] - r1 * y[-n]
    }
  }
  if (correction == "tfpw") {
    detr <- y - slope * t
    r1 <- .ck_acf1(detr)
    if (abs(r1) > stats::qnorm(0.975) / sqrt(n)) {
      white <- detr[-1L] - r1 * detr[-n]
      y_test <- white + slope * t[-1L]
    }
  }

  mk <- .ck_mk_s(y_test)
  s <- mk$s
  var_s <- mk$var_s

  if (correction == "hamed_rao") {
    detr <- y - slope * t
    rho <- stats::acf(rank(detr), lag.max = n - 1L, plot = FALSE)$acf[-1L]
    k <- seq_len(n - 1L)
    sig <- abs(rho) > stats::qnorm(0.975) / sqrt(n)
    ratio <- 1 + 2 / (n * (n - 1) * (n - 2)) *
      sum(((n - k) * (n - k - 1) * (n - k - 2) * rho)[sig])
    if (ratio > 0) {
      var_s <- var_s * ratio
    } else {
      cli::cli_warn("Hamed-Rao correction factor is not positive; using the uncorrected variance.")
    }
  }

  z <- if (s > 0) (s - 1) / sqrt(var_s) else if (s < 0) (s + 1) / sqrt(var_s) else 0
  p_value <- 2 * stats::pnorm(-abs(z))

  # Gilbert (1987) interval on the ranked pairwise slopes. A pre-whitened
  # test variance belongs to the whitened series, so the interval uses the
  # original series' variance unless the Hamed-Rao inflation applies.
  var_ci <- if (correction %in% c("pw", "tfpw")) .ck_mk_s(y)$var_s else var_s
  n_slopes <- length(slopes)
  c_alpha <- stats::qnorm(1 - (1 - conf_level) / 2) * sqrt(var_ci)
  lo <- max(1L, round((n_slopes - c_alpha) / 2))
  hi <- min(n_slopes, round((n_slopes + c_alpha) / 2) + 1L)

  list(n = n, tau = mk$tau, s = s, z = z, p_value = p_value, slope = slope,
       slope_lower = slopes[lo], slope_upper = slopes[hi])
}
