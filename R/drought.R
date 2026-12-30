#' Standardised Precipitation Index (SPI)
#'
#' Compute the SPI by fitting a parametric distribution to rolling monthly
#' precipitation accumulations and transforming to standard normal
#' deviates. Two distributions are supported: the two-parameter gamma
#' (default), as in the original SPI of McKee et al. (1993), and the
#' three-parameter Pearson III. Of the
#' distributions that Stagge et al. (2015) compared, they recommend the gamma
#' for SPI, at every accumulation period and in every region of Europe.
#'
#' @section Monthly totals and accumulation:
#' Daily values are summed to calendar-month totals. A month's total is
#' `NA` unless every day of the month has a non-missing value: a day that
#' is `NA`, or absent from `dates`, is treated as missing, never as zero
#' rainfall. Months with no rows in `dates` are included as missing, so a
#' gap in the record does not join the months either side of it. The
#' `scale`-month window is a trailing sum over consecutive calendar months
#' and is `NA` if any month in it is missing. Missing accumulations are left
#' out of the fit and out of the result. Partial first and last months are
#' therefore dropped; infill short gaps before calling if you need them.
#'
#' @section Fitting:
#' One distribution is fitted for each calendar month over the whole
#' record. For `"gamma"`, the shape is Thom's (1958) closed-form
#' approximation to the maximum-likelihood estimate, fitted to the
#' positive accumulations, and zeros enter as a point mass equal to their
#' share of the sample (Edwards and McKee 1997). This
#' is the estimator of the original SPI programs; the `SPEI` package's
#' `spi()` fits the gamma by L-moments instead, so values from the two
#' packages differ slightly. `"pearsonIII"`, which Guttman (1999) recommends,
#' is fitted by L-moments as in the lmom package (Hosking 2026), also to the
#' positive accumulations, with zeros entering in the same way.
#' Probabilities are bounded to `[0.001, 0.999]` before the normal
#' transform, so the index lies within +/-3.09.
#'
#' The gamma is the safer choice. The Pearson III has a lower or an upper
#' limit, and the fit often puts it inside the data. A month beyond the limit
#' gets the lowest or highest value the index can take, -3.09 where no year
#' is dry, however ordinary the month is. In simulated 40-year records of
#' gamma rainfall this happens to between 0.3 per cent of months (shape 10)
#' and 2.5 per cent (shape 1), where 0.1 per cent belong at -3.09. A warning
#' says how many months are affected.
#'
#' A calendar month needs at least three complete accumulations to be
#' fitted, and a record in which no month has three is an error. That is
#' the least the arithmetic needs, not enough for a sound index: the World
#' Meteorological Organization (2012) asks for at least 20 to 30 years of
#' monthly values, and ideally 50 to 60 or more.
#'
#' @section Dry climates:
#' The index of a month without rain depends only on the share of years in
#' which that month is dry: the driest value possible is the normal
#' quantile of that share. Where more than half the years are dry it is
#' above zero, so a dry month cannot register as a drought. A longer
#' `scale` helps. A calendar month with rain in fewer than two years (three
#' for `"pearsonIII"`) cannot be fitted and has no rows in the result.
#'
#' @param precip Numeric vector of daily precipitation (mm).
#' @param dates Date vector of the same length as `precip`.
#' @param scale Integer. Accumulation period in months (default 3).
#' @param distribution Character. Either `"gamma"` (default) or
#'   `"pearsonIII"`.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @references
#' McKee, T. B., Doesken, N. J., & Kleist, J. (1993). The relationship of
#' drought frequency and duration to time scales. *Eighth Conference on
#' Applied Climatology*, Anaheim, California, 17-22 January 1993.
#'
#' Edwards, D. C., & McKee, T. B. (1997). Characteristics of 20th century
#' drought in the United States at multiple time scales. Climatology Report
#' 97-2, Colorado State University.
#'
#' Thom, H. C. S. (1958). A note on the gamma distribution. *Monthly
#' Weather Review*, 86(4), 117-122.
#'
#' Stagge, J. H., Tallaksen, L. M., Gudmundsson, L., Van Loon, A. F., &
#' Stahl, K. (2015). Candidate distributions for climatological drought
#' indices (SPI and SPEI). *International Journal of Climatology*, 35(13),
#' 4027-4040. \doi{10.1002/joc.4267}.
#'
#' Guttman, N. B. (1999). Accepting the Standardized Precipitation Index: a
#' calculation algorithm. *Journal of the American Water Resources
#' Association*, 35(2), 311-322. \doi{10.1111/j.1752-1688.1999.tb03592.x}.
#'
#' Hosking, J. R. M. (2026). lmom: L-Moments. R package version 3.3.
#' <https://CRAN.R-project.org/package=lmom>.
#'
#' World Meteorological Organization (2012). *Standardized Precipitation
#' Index User Guide* (M. Svoboda, M. Hayes and D. Wood). WMO-No. 1090,
#' Geneva.
#'
#' @export
#' @examples
#' dates <- seq(as.Date("2020-01-01"), as.Date("2023-12-31"), by = "day")
#' set.seed(42)
#' precip <- rgamma(length(dates), shape = 0.5, rate = 0.1)
#' ck_spi(precip, dates, scale = 3)
ck_spi <- function(precip, dates, scale = 3,
                   distribution = c("gamma", "pearsonIII")) {
  validate_precip(precip, "precip")
  validate_dates(dates, length(precip))
  scale <- validate_scale(scale)
  distribution <- match.arg(distribution)

  monthly <- .drought_accumulation(precip, dates, scale)
  n <- nrow(monthly)
  accum <- monthly$accum

  cal_month <- as.integer(format(monthly$month, "%m"))
  spi_values <- rep(NA_real_, n)
  fit_fun <- switch(distribution,
    "gamma"      = .gamma_to_normal,
    "pearsonIII" = .pearson3_to_normal
  )
  min_years <- 3L
  .check_drought_years(cal_month[!is.na(accum)], min_years)
  beyond <- 0L
  for (m in 1:12) {
    idx <- which(cal_month == m & !is.na(accum))
    if (length(idx) >= min_years) {
      z <- fit_fun(accum[idx])
      spi_values[idx] <- z
      beyond <- beyond + sum(attr(z, "beyond"))
    }
  }
  .warn_beyond_support(beyond, sum(!is.na(spi_values)), distribution)

  result <- data.frame(
    period = monthly$month,
    value = spi_values,
    index = "spi",
    unit = "dimensionless",
    stringsAsFactors = FALSE
  )
  result[!is.na(result$value), ]
}

#' Standardised Precipitation-Evapotranspiration Index (SPEI)
#'
#' Compute the SPEI by fitting a log-logistic distribution to the monthly
#' climatic water balance (precipitation minus potential evapotranspiration)
#' accumulated over a rolling window.
#'
#' Daily `precip - pet` is summed to calendar-month totals and accumulated
#' over `scale` consecutive calendar months under the same missing-data
#' rules as [ck_spi()]: a month with any missing or absent day is `NA`, and
#' so is any window containing it.
#'
#' The default log-logistic is the three-parameter distribution of
#' Vicente-Serrano et al. (2010), fitted by unbiased probability weighted
#' moments (L-moments) and written in its generalised logistic form, so it
#' covers any L-skewness in `(-1, 1)`, as the `SPEI` package does. The fit
#' is applied to the accumulated water balance directly; its location
#' parameter absorbs any offset, so no shift of the data is needed.
#'
#' As in [ck_spi()], probabilities are bounded to `[0.001, 0.999]`, so the
#' index lies within +/-3.09. Both distributions can have a limit, and the
#' fit can put it inside the data: a warning counts the months beyond it,
#' which get +/-3.09 because of the fit and not because they are that rare.
#' A calendar month needs at least three complete accumulations to be fitted
#' (four for `"gev"`), and a record in which no month has that many is an
#' error. That is far too few for a sound index: see [ck_spi()] for the
#' record length advised.
#'
#' @param precip Numeric vector of daily precipitation (mm).
#' @param pet Numeric vector of daily potential evapotranspiration (mm).
#' @param dates Date vector of the same length as `precip` and `pet`.
#' @param scale Integer. Accumulation period in months (default 3).
#' @param distribution Character. Either `"log-logistic"` (default,
#'   Vicente-Serrano et al. 2010) or `"gev"` (Generalised Extreme
#'   Value, fitted by L-moments; recommended for SPEI in Europe by
#'   Stagge et al. 2015). A calendar month whose fit
#'   fails (for example, a constant water balance) warns and returns no
#'   values.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @references Vicente-Serrano, S. M., Begueria, S., & Lopez-Moreno, J. I.
#'   (2010). A multiscalar drought index sensitive to global warming: the
#'   Standardized Precipitation Evapotranspiration Index. *Journal of Climate*,
#'   23(7), 1696-1718. \doi{10.1175/2009JCLI2909.1}.
#'
#'   Stagge, J. H., Tallaksen, L. M., Gudmundsson, L., Van Loon, A. F., &
#'   Stahl, K. (2015). Candidate distributions for climatological drought
#'   indices (SPI and SPEI). *International Journal of Climatology*, 35(13),
#'   4027-4040. \doi{10.1002/joc.4267}.
#'
#' @export
#' @examples
#' dates <- seq(as.Date("2020-01-01"), as.Date("2023-12-31"), by = "day")
#' set.seed(42)
#' precip <- rgamma(length(dates), shape = 0.5, rate = 0.1)
#' pet <- rep(3, length(dates))
#' ck_spei(precip, pet, dates, scale = 3)
ck_spei <- function(precip, pet, dates, scale = 3,
                    distribution = c("log-logistic", "gev")) {
  validate_precip(precip, "precip")
  validate_numeric(pet, "pet")
  validate_dates(dates, length(precip))
  if (length(precip) != length(pet)) {
    cli::cli_abort("{.arg precip} and {.arg pet} must have the same length.")
  }
  scale <- validate_scale(scale)
  distribution <- match.arg(distribution)

  wb <- precip - pet
  monthly <- .drought_accumulation(wb, dates, scale)
  n <- nrow(monthly)
  accum <- monthly$accum

  cal_month <- as.integer(format(monthly$month, "%m"))
  spei_values <- rep(NA_real_, n)
  fit_fun <- switch(distribution,
    "log-logistic" = .loglogistic_to_normal,
    "gev"          = .gev_to_normal
  )
  min_years <- if (distribution == "gev") 4L else 3L
  .check_drought_years(cal_month[!is.na(accum)], min_years)
  beyond <- 0L
  for (m in 1:12) {
    idx <- which(cal_month == m & !is.na(accum))
    if (length(idx) >= min_years) {
      z <- fit_fun(accum[idx])
      spei_values[idx] <- z
      beyond <- beyond + sum(attr(z, "beyond"))
    }
  }
  .warn_beyond_support(beyond, sum(!is.na(spei_values)), distribution)

  result <- data.frame(
    period = monthly$month,
    value = spei_values,
    index = "spei",
    unit = "dimensionless",
    stringsAsFactors = FALSE
  )
  result[!is.na(result$value), ]
}

#' Potential Evapotranspiration (Hargreaves Method)
#'
#' Estimate daily PET using the Hargreaves-Samani equation, which requires
#' only daily temperature extremes and latitude.
#'
#' @param tmin Numeric vector of daily minimum temperatures (degrees C).
#' @param tmax Numeric vector of daily maximum temperatures (degrees C).
#' @param lat Numeric. Latitude in decimal degrees.
#' @param dates Date vector of the same length as `tmin`.
#'
#' @return A data frame with columns `date`, `value`, `index`, and `unit`.
#'
#' @references Hargreaves, G. H., & Samani, Z. A. (1985). Reference crop
#'   evapotranspiration from temperature. *Applied Engineering in Agriculture*,
#'   1(2), 96-99.
#'
#' @export
#' @examples
#' dates <- as.Date("2024-07-01") + 0:9
#' tmin <- c(15, 16, 14, 17, 15, 13, 16, 14, 15, 16)
#' tmax <- c(30, 32, 28, 33, 31, 27, 34, 29, 30, 32)
#' ck_pet(tmin, tmax, lat = 45, dates = dates)
ck_pet <- function(tmin, tmax, lat, dates) {
  validate_temperature(tmin, "tmin")
  validate_temperature(tmax, "tmax")
  validate_dates(dates, length(tmin))
  if (length(tmin) != length(tmax)) {
    cli::cli_abort("{.arg tmin} and {.arg tmax} must have the same length.")
  }
  validate_tmin_tmax(tmin, tmax)
  validate_lat(lat)

  tavg <- (tmin + tmax) / 2
  td <- tmax - tmin
  td[td < 0] <- 0

  # Day of year
  doy <- as.integer(format(dates, "%j"))

  # Extraterrestrial radiation (Ra) in mm/day equivalent
  ra <- .extraterrestrial_radiation(lat, doy)

  # Hargreaves equation
  pet <- 0.0023 * ra * sqrt(td) * (tavg + 17.8)
  pet[pet < 0] <- 0

  data.frame(
    date = dates,
    value = pet,
    index = "pet",
    unit = "mm",
    stringsAsFactors = FALSE
  )
}

#' Reference Evapotranspiration (FAO-56 Penman-Monteith)
#'
#' Compute reference evapotranspiration ETo using the FAO-56
#' Penman-Monteith equation (Allen et al. 1998), the international
#' standard for ETo estimation. Required inputs are daily Tmin and
#' Tmax; optional inputs (humidity, wind speed, incoming solar
#' radiation, elevation) increase accuracy. Where humidity, wind, or
#' solar radiation are missing, FAO-56 fallback estimators are used.
#'
#' Inputs and units:
#' \itemize{
#'   \item `tmin`, `tmax`: daily minimum and maximum temperature (degrees C).
#'   \item `lat`: latitude in decimal degrees, used for the
#'         extraterrestrial-radiation calculation.
#'   \item `elev`: elevation above sea level in metres (default 0).
#'   \item `wind`: 2-metre wind speed (m/s). Default 2 m/s (the
#'         FAO-56 fallback value when wind data are unavailable). Values
#'         below 0.5 m/s are raised to 0.5, the limit FAO-56 sets for calm
#'         air.
#'   \item `rh_min`, `rh_max`: minimum and maximum daily relative
#'         humidity (\%). If both are NULL (default), actual vapour
#'         pressure is estimated as `e0(tmin)` (FAO-56 Eq. 48).
#'   \item `rs`: daily incoming solar radiation (MJ m^-2 day^-1).
#'         If NULL, estimated by Hargreaves-Samani: `Rs = krs * Ra
#'         * sqrt(Tmax - Tmin)` with `krs = 0.16` for inland sites
#'         (FAO-56 Eq. 50), and never more than on a clear day (Eq. 37).
#'         A supplied value above the radiation at the top of the
#'         atmosphere is an error, most often W m^-2 that needs multiplying
#'         by 0.0864.
#'   \item `albedo`: surface albedo (default 0.23, the FAO grass
#'         reference).
#' }
#'
#' @param tmin Numeric vector of daily minimum temperatures (degrees C).
#' @param tmax Numeric vector of daily maximum temperatures (degrees C),
#'   same length as `tmin`.
#' @param lat Numeric. Latitude in decimal degrees.
#' @param dates Date vector of the same length as `tmin`.
#' @param elev Numeric. Elevation above sea level in metres
#'   (default 0).
#' @param wind Numeric vector or single value. 2-m wind speed (m/s).
#'   Default `2` (FAO-56 fallback for unmeasured wind).
#' @param rh_min,rh_max Optional numeric vectors of daily minimum and
#'   maximum relative humidity in percent. Both must be supplied
#'   together; otherwise vapour pressure falls back to `e0(tmin)`.
#' @param rs Optional numeric vector of daily incoming solar
#'   radiation (MJ m^-2 day^-1). If `NULL`, Hargreaves-Samani
#'   estimate is used.
#' @param albedo Numeric. Surface albedo (default 0.23).
#' @param krs Numeric. Hargreaves-Samani coefficient for the Rs
#'   fallback (default 0.16 for inland sites; 0.19 for coastal).
#'
#' @return A data frame with columns `date`, `value`, `index`
#'   (`"pet_pm"`), and `unit`, one row per input row. `value` is `NA` on a
#'   day with a missing input.
#'
#' @references Allen, R. G., Pereira, L. S., Raes, D., & Smith, M.
#'   (1998). Crop evapotranspiration: guidelines for computing crop
#'   water requirements. *FAO Irrigation and Drainage Paper 56*.
#'
#' @export
#' @examples
#' dates <- as.Date("2024-07-01") + 0:9
#' tmin <- c(15, 16, 14, 17, 15, 13, 16, 14, 15, 16)
#' tmax <- c(30, 32, 28, 33, 31, 27, 34, 29, 30, 32)
#' ck_pet_pm(tmin, tmax, lat = 45, dates = dates)
ck_pet_pm <- function(tmin, tmax, lat, dates,
                      elev = 0, wind = 2,
                      rh_min = NULL, rh_max = NULL, rs = NULL,
                      albedo = 0.23, krs = 0.16) {
  validate_temperature(tmin, "tmin")
  validate_temperature(tmax, "tmax")
  validate_dates(dates, length(tmin))
  if (length(tmin) != length(tmax)) {
    cli::cli_abort("{.arg tmin} and {.arg tmax} must have the same length.")
  }
  validate_tmin_tmax(tmin, tmax)
  validate_lat(lat)
  if (!is.numeric(elev) || length(elev) != 1L || is.na(elev) ||
      elev < -500 || elev > 9000) {
    cli::cli_abort("{.arg elev} must be a single height in metres, from -500 to 9000.")
  }
  if (!is.numeric(albedo) || length(albedo) != 1L ||
      albedo < 0 || albedo > 1) {
    cli::cli_abort("{.arg albedo} must be a single number in [0, 1].")
  }
  if (!is.numeric(krs) || length(krs) != 1L || krs <= 0) {
    cli::cli_abort("{.arg krs} must be a single positive numeric value.")
  }

  n <- length(tmin)

  # Wind: scalar or vector of length n
  if (length(wind) == 1L) wind <- rep(as.numeric(wind), n)
  validate_nonnegative(wind, "wind")
  if (length(wind) != n) {
    cli::cli_abort("{.arg wind} must be length 1 or length {n}.")
  }

  # Buoyancy moves vapour even in calm air, so FAO-56 (chapter 3, "Wind
  # speed") limits u2 to 0.5 m/s or more in Eq. 6
  wind <- pmax(wind, 0.5)

  tmean <- (tmin + tmax) / 2

  # Saturation vapour pressure: e0(T) = 0.6108 * exp(17.27 * T / (T + 237.3)) (kPa)
  e0 <- function(T) 0.6108 * exp(17.27 * T / (T + 237.3))
  e0_tmax <- e0(tmax)
  e0_tmin <- e0(tmin)
  es <- (e0_tmax + e0_tmin) / 2  # FAO-56 Eq. 12

  # Slope of vapour pressure curve at Tmean (kPa / degC, FAO-56 Eq. 13)
  delta <- 4098 * e0(tmean) / (tmean + 237.3)^2

  # Atmospheric pressure (kPa, FAO-56 Eq. 7)
  P <- 101.3 * ((293 - 0.0065 * elev) / 293)^5.26
  # Psychrometric constant (kPa / degC, FAO-56 Eq. 8)
  gamma <- 0.000665 * P

  # Actual vapour pressure
  if (is.null(rh_min) != is.null(rh_max)) {
    cli::cli_abort(
      "Supply both {.arg rh_min} and {.arg rh_max}, or neither to take the dewpoint as {.arg tmin}."
    )
  }
  if (!is.null(rh_min)) {
    validate_humidity(rh_min, "rh_min")
    validate_humidity(rh_max, "rh_max")
    if (length(rh_min) != n || length(rh_max) != n) {
      cli::cli_abort("{.arg rh_min} and {.arg rh_max} must be length {n}.")
    }
    if (any(rh_min > rh_max, na.rm = TRUE)) {
      cli::cli_abort(
        "{.arg rh_min} exceeds {.arg rh_max} on {sum(rh_min > rh_max, na.rm = TRUE)} day{?s}."
      )
    }
    ea <- (e0_tmin * rh_max + e0_tmax * rh_min) / 200  # FAO-56 Eq. 17
  } else {
    # FAO-56 Eq. 48 fallback: assume Tdew = Tmin
    ea <- e0_tmin
  }

  # Extraterrestrial radiation (MJ/m^2/day)
  doy <- as.integer(format(dates, "%j"))
  ra_mm <- .extraterrestrial_radiation(lat, doy)  # mm/day
  ra_mj <- ra_mm * 2.45                          # convert to MJ/m^2/day

  # Clear-sky solar radiation Rso (FAO-56 Eq. 37)
  rso <- (0.75 + 2e-5 * elev) * ra_mj

  # Solar radiation: supplied, or the Hargreaves-Samani estimate, which
  # FAO-56 limits to the clear-sky value (chapter 3, after Eq. 50)
  if (is.null(rs)) {
    td <- pmax(tmax - tmin, 0)
    rs_calc <- pmin(krs * ra_mj * sqrt(td), rso)
  } else {
    validate_nonnegative(rs, "rs")
    if (length(rs) != n) {
      cli::cli_abort("{.arg rs} must be length {n}.")
    }
    # No more can reach the ground than reaches the top of the atmosphere;
    # 1 MJ leaves room for twilight and the rounding of Ra
    too_much <- which(rs > ra_mj + 1)
    if (length(too_much) > 0L) {
      i <- too_much[1L]
      cli::cli_abort(c(
        "{.arg rs} is more than the sun gives at latitude {lat} on {length(too_much)} day{?s}.",
        "x" = "On {dates[i]} it is {signif(rs[i], 3)}; the top of the atmosphere gets {signif(ra_mj[i], 3)} MJ per square metre.",
        "i" = "Give {.arg rs} in MJ per square metre per day. Multiply W per square metre by 0.0864."
      ))
    }
    rs_calc <- rs
  }

  # The ratio stands for cloud in Eq. 39. FAO-56 limits it to 1 there, and gives its
  # range as about 0.33 (dense cloud) to 1 (chapter 3, "Relative shortwave
  # radiation"). Below 0.26 the term would be negative: the sky would warm the ground,
  # most of all in the polar night, when both parts of the ratio are zero
  ratio <- pmin(pmax(rs_calc / pmax(rso, 1e-6), 0.33), 1)

  # Net shortwave radiation (MJ/m^2/day, FAO-56 Eq. 38)
  rns <- (1 - albedo) * rs_calc

  # Net longwave radiation (MJ/m^2/day, FAO-56 Eq. 39)
  sigma_sb <- 4.903e-9
  rnl <- sigma_sb *
    ((tmax + 273.16)^4 + (tmin + 273.16)^4) / 2 *
    (0.34 - 0.14 * sqrt(pmax(ea, 0))) *
    (1.35 * ratio - 0.35)

  rn <- rns - rnl

  # FAO-56 Penman-Monteith (Eq. 6); G = 0 for daily timestep
  numerator <- 0.408 * delta * rn +
               gamma * (900 / (tmean + 273)) * wind * (es - ea)
  denominator <- delta + gamma * (1 + 0.34 * wind)
  pet <- numerator / denominator
  # A day with a missing input has no value; only a negative total becomes 0
  pet[!is.finite(pet)] <- NA_real_
  pet[!is.na(pet) & pet < 0] <- 0

  data.frame(
    date  = dates,
    value = pet,
    index = "pet_pm",
    unit  = "mm",
    stringsAsFactors = FALSE
  )
}

#' Compute extraterrestrial radiation (Ra) in mm/day equivalent
#' @noRd
.extraterrestrial_radiation <- function(lat, doy) {
  # Solar constant in MJ/m2/min
  gsc <- 0.0820

  # Latitude in radians
  phi <- lat * pi / 180

  # Solar declination
  delta <- 0.409 * sin(2 * pi / 365 * doy - 1.39)

  # Sunset hour angle. Clamp the argument to [-1, 1] so polar latitudes
  # resolve correctly: an argument of +1 or more means the sun never rises
  # (polar night, ws = 0) and -1 or less means it never sets (polar day,
  # ws = pi). Selecting on the argument rather than the hemisphere is what
  # makes both poles come out right in both solstices, and it also avoids
  # acos() emitting NaN warnings.
  ws <- acos(pmin(pmax(-tan(phi) * tan(delta), -1), 1))

  # Inverse relative distance Earth-Sun

  dr <- 1 + 0.033 * cos(2 * pi / 365 * doy)

  # Ra in MJ/m2/day
  ra_mj <- (24 * 60 / pi) * gsc * dr *
    (ws * sin(phi) * sin(delta) + cos(phi) * cos(delta) * sin(ws))

  # Convert MJ/m2/day to mm/day (divide by latent heat of vaporization 2.45)
  ra_mj / 2.45
}

#' Aggregate daily values to calendar-month totals
#'
#' Returns one row for every calendar month from the first to the last
#' month in `dates`, including months with no rows at all. A month's total
#' is `NA` unless every day of that month has a non-missing value: a
#' missing day is not rainfall of zero, and a total over part of a month
#' is biased low.
#' @noRd
.monthly_totals <- function(x, dates) {
  d <- .daily_calendar(dates, x = x)
  x <- d$x
  dates <- d$dates
  first <- as.Date(format(min(dates), "%Y-%m-01"))
  last <- as.Date(format(max(dates), "%Y-%m-01"))
  months <- seq(first, last, by = "month")
  next_months <- seq(first, by = "month", length.out = length(months) + 1L)[-1L]
  days_in_month <- as.integer(format(next_months - 1L, "%d"))

  slot <- match(format(dates, "%Y-%m"), format(months, "%Y-%m"))
  ok <- !is.na(x)
  obs_days <- tabulate(slot[ok], nbins = length(months))
  sums <- vapply(split(x[ok], factor(slot[ok], levels = seq_along(months))),
                 sum, numeric(1))
  total <- ifelse(obs_days == days_in_month, unname(sums), NA_real_)

  data.frame(
    month = months,
    total = total,
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}

#' Trailing sum over `scale` calendar months
#'
#' Any missing month in the window makes the window missing, as in
#' McKee et al. (1993) and the SPEI R package.
#' @noRd
.rolling_months <- function(total, scale) {
  n <- length(total)
  accum <- rep(NA_real_, n)
  if (n >= scale) {
    for (i in scale:n) {
      accum[i] <- sum(total[(i - scale + 1L):i])
    }
  }
  accum
}

#' Monthly totals and trailing accumulations shared by ck_spi() and ck_spei()
#' @noRd
.drought_accumulation <- function(x, dates, scale) {
  monthly <- .monthly_totals(x, dates)
  n <- nrow(monthly)
  if (n < scale) {
    cli::cli_abort("Not enough months ({n}) for scale {scale}.")
  }
  if (all(is.na(monthly$total))) {
    cli::cli_abort(c(
      "No calendar month has a complete daily record.",
      "i" = "A month is used only when every one of its days has a non-missing value; supply daily data."
    ))
  }
  monthly$accum <- .rolling_months(monthly$total, scale)
  monthly
}

#' Stop when no calendar month has enough accumulations to fit
#' @noRd
.check_drought_years <- function(cal_month, min_years) {
  most <- max(tabulate(cal_month, nbins = 12L))
  if (most < min_years) {
    cli::cli_abort(c(
      "The record is too short: each calendar month needs at least {min_years} complete accumulations.",
      "x" = "The best-covered month has {most}.",
      "i" = "One distribution is fitted per calendar month, so supply at least {min_years} years of daily data (30 or more is usual)."
    ))
  }
}

#' Turn fitted probabilities into index values
#'
#' Probabilities are bounded to `[0.001, 0.999]`, as documented, so a value
#' in the far tail of the fit gives +/-3.09 rather than anything larger.
#' @noRd
.cdf_to_index <- function(cdf) {
  stats::qnorm(pmin(pmax(cdf, 0.001), 0.999))
}

#' Say how many months lie beyond the limit of the fitted distribution
#'
#' Their probability under the fit is 0 or 1 by construction, however
#' ordinary they are.
#' @noRd
.warn_beyond_support <- function(beyond, n, distribution) {
  if (beyond > 0L) {
    cli::cli_warn(c(
      "The fitted {.val {distribution}} distribution does not reach {beyond} of the {n} months, so the index there is the lowest or highest it can be.",
      "i" = "That comes from the fit, not from how rare the month is. Compare with another {.arg distribution}."
    ))
  }
}

#' Fit a two-parameter gamma and transform to standard normal
#'
#' The shape is Thom's (1958) closed-form approximation to the
#' maximum-likelihood estimate, fitted to the positive values, with zeros
#' entering as a point mass q (McKee et al. 1993; Edwards and McKee 1997).
#' This is not the estimator of the SPEI R package, whose spi() fits the
#' gamma by unbiased probability weighted moments (L-moments).
#' @noRd
.gamma_to_normal <- function(x) {
  result <- rep(NA_real_, length(x))
  valid <- !is.na(x)
  xv <- x[valid]

  if (length(xv) < 3) return(result)

  # Proportion of zeros
  q <- sum(xv == 0) / length(xv)
  xv_pos <- xv[xv > 0]

  if (length(xv_pos) < 2) return(result)

  # Thom's (1958) closed-form approximation to the ML shape estimate
  xbar <- mean(xv_pos)
  A <- log(xbar) - mean(log(xv_pos))
  if (A <= 0) return(result)

  alpha <- (1 + sqrt(1 + 4 * A / 3)) / (4 * A)
  beta <- xbar / alpha

  # Transform to standard normal
  cdf <- rep(NA_real_, length(xv))
  for (i in seq_along(xv)) {
    if (xv[i] == 0) {
      cdf[i] <- q
    } else {
      cdf[i] <- q + (1 - q) * stats::pgamma(xv[i], shape = alpha, scale = beta)
    }
  }

  result[valid] <- .cdf_to_index(cdf)
  result
}

#' Unbiased sample L-moments: the first two and the L-skewness
#'
#' From the probability weighted moments of Hosking (1990).
#' @noRd
.sample_lmoments <- function(x) {
  x <- sort(x)
  n <- length(x)
  ranks <- seq_len(n)
  b0 <- mean(x)
  b1 <- sum(((ranks - 1) / (n - 1)) * x) / n
  b2 <- sum(((ranks - 1) * (ranks - 2) / ((n - 1) * (n - 2))) * x) / n
  l2 <- 2 * b1 - b0
  list(l1 = b0, l2 = l2, t3 = (6 * b2 - 6 * b1 + b0) / l2)
}

#' Fit Pearson III distribution (L-moments) and transform to standard normal
#'
#' Fitted to the positive values, with zeros entering as a point mass q, as
#' in `.gamma_to_normal()`. The shape is a rational approximation to its
#' relation with the L-skewness, accurate to 3e-5: the formula and constants
#' are those of routine PELPE3 in the lmom package (Hosking 2026).
#' @noRd
.pearson3_to_normal <- function(x) {
  result <- rep(NA_real_, length(x))
  valid <- !is.na(x)
  xv <- x[valid]
  pos <- xv[xv > 0]
  q <- 1 - length(pos) / length(xv)

  # Three parameters cannot be fitted to fewer than three values
  if (length(pos) < 3L) return(result)
  l <- .sample_lmoments(pos)
  if (!is.finite(l$t3) || l$l2 <= 0 || abs(l$t3) >= 1) return(result)

  t3 <- abs(l$t3)
  beyond <- rep(FALSE, length(xv))
  if (t3 <= 1e-6) {
    # No skew: the normal distribution
    cdf <- stats::pnorm((xv - l$l1) / (l$l2 * sqrt(pi)))
  } else {
    if (t3 < 1 / 3) {
      t <- 3 * pi * t3^2
      alpha <- (1 + 0.2906 * t) / (t * (1 + t * (0.1882 + t * 0.0442)))
    } else {
      t <- 1 - t3
      alpha <- t * (0.36067 + t * (-0.59567 + t * 0.25361)) /
        (1 + t * (-2.78861 + t * (2.56096 - t * 0.77045)))
    }
    beta <- sqrt(pi) * l$l2 * exp(lgamma(alpha) - lgamma(alpha + 0.5))
    # Distance from the limit, which is below the data when the skew is
    # positive and above them when it is negative
    y <- alpha + sign(l$t3) * (xv - l$l1) / beta
    beyond <- xv > 0 & y <= 0
    cdf <- stats::pgamma(y, shape = alpha, lower.tail = l$t3 > 0)
  }

  cdf <- ifelse(xv > 0, q + (1 - q) * cdf, q)

  result[valid] <- .cdf_to_index(cdf)
  attr(result, "beyond") <- sum(beyond)
  result
}

#' Fit Generalised Extreme Value distribution (L-moments) and transform to standard normal
#'
#' Hosking (1985, 1990) L-moment estimator. Used as an alternative SPEI
#' fit when the climatic water balance has long-tailed extremes that the
#' log-logistic does not capture.
#' @noRd
.gev_to_normal <- function(x) {
  result <- rep(NA_real_, length(x))
  valid <- !is.na(x)
  xv <- x[valid]
  n <- length(xv)

  if (n < 4L) return(result)

  l <- .sample_lmoments(xv)
  l1 <- l$l1
  l2 <- l$l2

  if (!is.finite(l2) || l2 <= 0) {
    cli::cli_warn("SPEI GEV fit failed: L-moment l2 <= 0. Returning NAs.")
    return(result)
  }
  t3 <- l$t3
  if (!is.finite(t3) || abs(t3) >= 1) {
    cli::cli_warn("SPEI GEV fit failed: L-skewness out of range. Returning NAs.")
    return(result)
  }

  # Hosking 1985 approximation; k follows Hosking sign convention
  # (opposite of the textbook xi).
  c_const <- 2 / (3 + t3) - log(2) / log(3)
  k <- 7.8590 * c_const + 2.9554 * c_const^2
  beyond <- 0L

  if (abs(k) < 1e-6) {
    # Gumbel limit: F(x) = exp(-exp(-(x - u) / alpha))
    alpha <- l2 / log(2)
    if (!is.finite(alpha) || alpha <= 0) return(result)
    u <- l1 - alpha * 0.5772156649  # Euler-Mascheroni
    cdf <- exp(-exp(-(xv - u) / alpha))
  } else {
    g1 <- gamma(1 + k)
    if (!is.finite(g1)) return(result)
    alpha <- l2 * k / ((1 - 2^(-k)) * g1)
    if (!is.finite(alpha) || alpha <= 0) return(result)
    u <- l1 - alpha * (1 - g1) / k
    z <- 1 - k * (xv - u) / alpha
    # Outside the support: above the upper bound (k > 0) the CDF is 1,
    # below the lower bound (k < 0) it is 0
    cdf <- ifelse(z > 0, exp(-pmax(z, 0)^(1 / k)), if (k > 0) 1 else 0)
    beyond <- sum(z <= 0)
  }

  result[valid] <- .cdf_to_index(cdf)
  attr(result, "beyond") <- beyond
  result
}

#' Fit log-logistic distribution and transform to standard normal
#'
#' Uses unbiased probability weighted moments (Hosking 1990) to estimate
#' the three-parameter log-logistic of Vicente-Serrano et al. (2010),
#' written as the generalised logistic distribution. The fit is applied to
#' the accumulated water balance as it is, with no offset: the location
#' parameter absorbs any shift, as in Vicente-Serrano et al. (2010) and the
#' SPEI R package.
#' @noRd
.loglogistic_to_normal <- function(x) {
  result <- rep(NA_real_, length(x))
  valid <- !is.na(x)
  xv <- x[valid]
  n <- length(xv)

  if (n < 3) return(result)

  # No offset is applied. The L-moment fit is location-equivariant, so a
  # shift of the data moves xi by the same amount and leaves every CDF
  # value unchanged. Version 0.2.3 and earlier shifted the data by
  # -min + 1, which had no effect on the index but suggested a data-dependent transform.
  l <- .sample_lmoments(xv)
  l1 <- l$l1
  l2 <- l$l2

  # Log-logistic parameters from L-moments
  if (l2 <= 0) {
    cli::cli_warn("SPEI fitting failed: L-moment l2 <= 0. Returning NAs.")
    return(result)
  }
  t3 <- l$t3  # L-skewness

  # The three-parameter log-logistic of Vicente-Serrano et al. (2010) is
  # the generalised logistic distribution (Hosking 1997) with shape
  # k = -tau3. Their parameterisation, beta = 1 / tau3, needs tau3 > 0, so
  # months whose water balance had zero or negative L-skewness came back as
  # NA. The generalised logistic form covers -1 < tau3 < 1, as the SPEI
  # package's fit does, and gives the same values when tau3 > 0.
  if (!is.finite(t3) || abs(t3) >= 1) {
    cli::cli_warn("SPEI fitting failed: L-skewness out of range. Returning NAs.")
    return(result)
  }
  k <- -t3
  beyond <- 0L
  if (abs(k) < 1e-6) {
    alpha_glo <- l2
    xi_glo <- l1
    y <- (xv - xi_glo) / alpha_glo
  } else {
    alpha_glo <- l2 * sin(k * pi) / (k * pi)
    xi_glo <- l1 - alpha_glo * (1 / k - pi / sin(k * pi))
    arg <- 1 - k * (xv - xi_glo) / alpha_glo
    # Outside the support: below the lower bound (k < 0) the CDF is 0,
    # above the upper bound (k > 0) it is 1
    y <- ifelse(arg > 0, -log(pmax(arg, .Machine$double.xmin)) / k,
                if (k > 0) Inf else -Inf)
    beyond <- sum(arg <= 0)
  }
  cdf <- 1 / (1 + exp(-y))

  result[valid] <- .cdf_to_index(cdf)
  attr(result, "beyond") <- beyond
  result
}
