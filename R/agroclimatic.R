#' Huglin Heliothermal Index
#'
#' The Huglin index is used in viticulture to characterise the thermal
#' potential of a region for grape growing. It is computed over the growing
#' season (April 1 to September 30 in the Northern Hemisphere; October 1 to
#' March 31 in the Southern Hemisphere, reported under the year in which it
#' starts).
#'
#' The sum is multiplied by Huglin's day-length coefficient, which depends on
#' latitude in steps: 1.00 up to 40 degrees, 1.02 up to 42, 1.03 up to 44,
#' 1.04 up to 46, 1.05 up to 48 and 1.06 up to 50. The published table stops
#' at 50 degrees; beyond it no adjustment is made (1.00), as documented in
#' the Python package xclim, so values either side of 50 degrees are not
#' comparable.
#'
#' @param tmin Numeric vector of daily minimum temperatures (degrees C).
#' @param tmax Numeric vector of daily maximum temperatures (degrees C).
#' @param dates Date vector of the same length as `tmin`.
#' @param lat Numeric. Latitude in decimal degrees (used to determine
#'   hemisphere and day-length coefficient).
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @references Huglin, P. (1978). Nouveau mode d'evaluation des possibilites
#'   heliothermiques d'un milieu viticole. *Comptes Rendus de l'Academie
#'   d'Agriculture de France*, 64, 1117-1126.
#'
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' dates <- seq(as.Date("2024-04-01"), as.Date("2024-09-30"), by = "day")
#' set.seed(42)
#' tmin <- rnorm(length(dates), mean = 12, sd = 3)
#' tmax <- tmin + runif(length(dates), 8, 15)
#' ck_huglin(tmin, tmax, dates, lat = 45)
ck_huglin <- function(tmin, tmax, dates, lat) {
  validate_temperature(tmin, "tmin")
  validate_temperature(tmax, "tmax")
  validate_dates(dates, length(tmin))
  if (length(tmin) != length(tmax)) {
    cli::cli_abort("{.arg tmin} and {.arg tmax} must have the same length.")
  }
  validate_tmin_tmax(tmin, tmax)
  if (!is.numeric(lat) || length(lat) != 1) {
    cli::cli_abort("{.arg lat} must be a single numeric value.")
  }

  d <- .daily_calendar(dates, tmin = tmin, tmax = tmax)
  dates <- d$dates
  tmin <- d$tmin
  tmax <- d$tmax

  # Day-length coefficient (k) based on latitude (Huglin 1978)
  # The table has no value above 50 degrees, so none is applied there
  k <- c(1.00, 1.02, 1.03, 1.04, 1.05, 1.06, 1.00)[
    findInterval(abs(lat), c(40, 42, 44, 46, 48, 50), left.open = TRUE) + 1L
  ]

  years <- as.integer(format(dates, "%Y"))
  unique_years <- unique(years)
  months <- as.integer(format(dates, "%m"))
  ok <- !is.na(tmin) & !is.na(tmax)
  complete <- .complete_months(ok, dates)

  values <- vapply(unique_years, function(yr) {
    # Growing season months
    if (lat >= 0) {
      gs_mask <- years == yr & months >= 4 & months <= 9
      gs_months <- sprintf("%d-%02d", yr, 4:9)
    } else {
      # Southern hemisphere: Oct-Mar spans two calendar years
      gs_mask <- (years == yr & months >= 10) | (years == (yr + 1L) & months <= 3)
      gs_months <- c(sprintf("%d-%02d", yr, 10:12),
                     sprintf("%d-%02d", yr + 1L, 1:3))
    }

    if (!any(gs_mask & ok)) return(NA_real_)
    if (!.season_complete(gs_months, complete)) return(NA_real_)

    tavg_gs <- (tmin[gs_mask] + tmax[gs_mask]) / 2
    tmax_gs <- tmax[gs_mask]

    daily_hi <- pmax((tavg_gs - 10) + (tmax_gs - 10), 0) / 2 * k
    sum(daily_hi, na.rm = TRUE)
  }, numeric(1))

  build_result(as.character(unique_years), values, "huglin", "degree-days", "annual")
}

#' Winkler Index
#'
#' The Winkler index (also called growing degree days for viticulture)
#' accumulates daily mean temperature above 10 degrees C during the growing
#' season: April to October in the Northern Hemisphere, October to April in
#' the Southern Hemisphere. The southern season spans two calendar years and
#' is reported under the year in which it starts.
#'
#' @param tavg Numeric vector of daily average temperatures (degrees C).
#' @param dates Date vector of the same length as `tavg`.
#' @param lat Numeric. Latitude in decimal degrees, used to select the
#'   growing season. Default 50 (Northern Hemisphere).
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @references Amerine, M. A., & Winkler, A. J. (1944). Composition and
#'   quality of musts and wines of California grapes.
#'
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' dates <- seq(as.Date("2024-04-01"), as.Date("2024-10-31"), by = "day")
#' set.seed(42)
#' tavg <- rnorm(length(dates), mean = 18, sd = 4)
#' ck_winkler(tavg, dates)
ck_winkler <- function(tavg, dates, lat = 50) {
  validate_temperature(tavg, "tavg")
  validate_dates(dates, length(tavg))
  if (!is.numeric(lat) || length(lat) != 1L || is.na(lat)) {
    cli::cli_abort("{.arg lat} must be a single numeric value.")
  }
  d <- .daily_calendar(dates, tavg = tavg)
  dates <- d$dates
  tavg <- d$tavg

  years <- as.integer(format(dates, "%Y"))
  months <- as.integer(format(dates, "%m"))
  unique_years <- unique(years)

  complete <- .complete_months(!is.na(tavg), dates)

  values <- vapply(unique_years, function(yr) {
    if (lat >= 0) {
      gs_mask <- years == yr & months >= 4 & months <= 10
      gs_months <- sprintf("%d-%02d", yr, 4:10)
    } else {
      gs_mask <- (years == yr & months >= 10) |
        (years == (yr + 1L) & months <= 4)
      gs_months <- c(sprintf("%d-%02d", yr, 10:12),
                     sprintf("%d-%02d", yr + 1L, 1:4))
    }
    if (!any(gs_mask & !is.na(tavg))) return(NA_real_)
    if (!.season_complete(gs_months, complete)) return(NA_real_)
    sum(pmax(tavg[gs_mask] - 10, 0), na.rm = TRUE)
  }, numeric(1))

  build_result(as.character(unique_years), values, "winkler", "degree-days", "annual")
}

#' Branas Hydrothermal Index
#'
#' The Branas index combines temperature and precipitation during the
#' growing season to estimate disease pressure (especially downy mildew)
#' in vineyards. It is the sum of (monthly mean temperature) times
#' (monthly precipitation total) over the five months of the growing
#' season: April-August in the Northern Hemisphere; October-February
#' in the Southern Hemisphere. The Southern Hemisphere season spans
#' two calendar years and is reported under the year in which it
#' starts.
#'
#' @param precip Numeric vector of daily precipitation (mm).
#' @param tavg Numeric vector of daily mean temperatures (degrees C).
#' @param dates Date vector of the same length as `precip`.
#' @param lat Numeric. Latitude in decimal degrees, used to select the
#'   hemisphere convention. Default 50 (Northern Hemisphere).
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @references Branas, J., Bernon, G., & Levadoux, L. (1946).
#'   Elements de viticulture generale.
#'
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' dates <- seq(as.Date("2024-04-01"), as.Date("2024-08-31"), by = "day")
#' set.seed(42)
#' tavg <- rnorm(length(dates), mean = 12, sd = 3)
#' precip <- rgamma(length(dates), shape = 0.5, rate = 0.2)
#' ck_branas(precip, tavg, dates)
ck_branas <- function(precip, tavg, dates, lat = 50) {
  validate_precip(precip, "precip")
  validate_temperature(tavg, "tavg")
  validate_dates(dates, length(precip))
  if (length(precip) != length(tavg)) {
    cli::cli_abort("{.arg precip} and {.arg tavg} must have the same length.")
  }
  if (!is.numeric(lat) || length(lat) != 1L) {
    cli::cli_abort("{.arg lat} must be a single numeric value.")
  }
  d <- .daily_calendar(dates, precip = precip, tavg = tavg)
  dates <- d$dates
  precip <- d$precip
  tavg <- d$tavg

  years <- as.integer(format(dates, "%Y"))
  month_labels <- format(dates, "%Y-%m")
  unique_years <- unique(years)

  # Per-year list of "year-month" labels covering the five-month
  # growing season for each hemisphere.
  season_months <- function(yr) {
    if (lat >= 0) {
      # NH: April through August of the same calendar year.
      paste0(yr, "-", sprintf("%02d", 4:8))
    } else {
      # SH: October-December of yr, January-February of yr + 1.
      c(paste0(yr,    "-", sprintf("%02d", 10:12)),
        paste0(yr + 1L, "-", sprintf("%02d",  1:2)))
    }
  }

  ok <- !is.na(precip) & !is.na(tavg)
  complete <- .complete_months(ok, dates)

  values <- vapply(unique_years, function(yr) {
    if (!any(month_labels %in% season_months(yr) & ok)) return(NA_real_)
    if (!.season_complete(season_months(yr), complete)) return(NA_real_)
    total <- 0
    for (m in season_months(yr)) {
      idx <- which(month_labels == m)
      if (!any(ok[idx])) next
      monthly_t <- mean(tavg[idx], na.rm = TRUE)
      monthly_p <- sum(precip[idx], na.rm = TRUE)
      total <- total + monthly_t * monthly_p
    }
    total
  }, numeric(1))

  build_result(as.character(unique_years), values, "branas",
               "mm\u00b7\u00b0C", "annual")
}

#' First Frost Date
#'
#' Day of year of the first autumn frost (Tmin < 0 degrees C) in each
#' year. Hemisphere is selected by `lat`: in the Northern Hemisphere
#' (`lat >= 0`) the search starts at July 1 (DOY 183); in the Southern
#' Hemisphere it starts at March 1 (DOY 60), matching the autumn entry
#' for each.
#'
#' @param tmin Numeric vector of daily minimum temperatures (degrees C).
#' @param dates Date vector of the same length as `tmin`.
#' @param lat Numeric. Latitude in decimal degrees, used to select the
#'   hemisphere convention. Default 50 (Northern Hemisphere).
#'
#' @return A data frame with columns `period`, `value` (day of year),
#'   `date` (the frost date), `index`, and `unit`.
#'
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
#' tmin <- 4 + 8 * season + rnorm(length(dates), sd = 3)
#' ck_first_frost(tmin, dates)
ck_first_frost <- function(tmin, dates, lat = 50) {
  validate_temperature(tmin, "tmin")
  validate_dates(dates, length(tmin))
  if (!is.numeric(lat) || length(lat) != 1L) {
    cli::cli_abort("{.arg lat} must be a single numeric value.")
  }
  d <- .daily_calendar(dates, tmin = tmin)
  dates <- d$dates
  tmin <- d$tmin

  years <- as.integer(format(dates, "%Y"))
  doy <- as.integer(format(dates, "%j"))
  unique_years <- unique(years)

  # NH autumn: search after July 1 (DOY 183).
  # SH autumn: search after March 1 (DOY 60).
  cutoff <- if (lat >= 0) 183L else 60L

  incomplete <- is.na(.mask_incomplete_periods(
    rep(0, length(unique_years)), !is.na(tmin), dates, "annual"))

  rows <- lapply(seq_along(unique_years), function(i) {
    yr <- unique_years[i]
    mask <- years == yr & doy >= cutoff & !is.na(tmin) & tmin < 0
    if (incomplete[i] || !any(mask)) {
      data.frame(period = as.Date(paste0(yr, "-01-01")),
                 value = NA_real_, date = as.Date(NA),
                 index = "first_frost", unit = "day of year",
                 stringsAsFactors = FALSE)
    } else {
      first_idx <- which(mask)[1]
      data.frame(period = as.Date(paste0(yr, "-01-01")),
                 value = as.double(doy[first_idx]),
                 date = dates[first_idx],
                 index = "first_frost", unit = "day of year",
                 stringsAsFactors = FALSE)
    }
  })
  do.call(rbind, rows)
}

#' Last Frost Date
#'
#' Day of year of the last spring frost (Tmin < 0 degrees C) in each
#' year. Hemisphere is selected by `lat`: in the Northern Hemisphere
#' the search runs from 1 January to 1 July (30 June in a leap year); in
#' the Southern Hemisphere it covers the whole calendar year, because
#' southern spring frosts fall as late as December.
#'
#' @param tmin Numeric vector of daily minimum temperatures (degrees C).
#' @param dates Date vector of the same length as `tmin`.
#' @param lat Numeric. Latitude in decimal degrees, used to select the
#'   hemisphere convention. Default 50 (Northern Hemisphere).
#'
#' @return A data frame with columns `period`, `value` (day of year),
#'   `date` (the frost date), `index`, and `unit`.
#'
#' @inheritSection ck_completeness Missing data
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
#' tmin <- 4 + 8 * season + rnorm(length(dates), sd = 3)
#' ck_last_frost(tmin, dates)
ck_last_frost <- function(tmin, dates, lat = 50) {
  validate_temperature(tmin, "tmin")
  validate_dates(dates, length(tmin))
  if (!is.numeric(lat) || length(lat) != 1L) {
    cli::cli_abort("{.arg lat} must be a single numeric value.")
  }
  d <- .daily_calendar(dates, tmin = tmin)
  dates <- d$dates
  tmin <- d$tmin

  years <- as.integer(format(dates, "%Y"))
  doy <- as.integer(format(dates, "%j"))
  unique_years <- unique(years)

  # NH: days before DOY 183. SH: spring runs to the end of the year.
  cutoff <- if (lat >= 0) 183L else 367L

  incomplete <- is.na(.mask_incomplete_periods(
    rep(0, length(unique_years)), !is.na(tmin), dates, "annual"))

  rows <- lapply(seq_along(unique_years), function(i) {
    yr <- unique_years[i]
    mask <- years == yr & doy < cutoff & !is.na(tmin) & tmin < 0
    if (incomplete[i] || !any(mask)) {
      data.frame(period = as.Date(paste0(yr, "-01-01")),
                 value = NA_real_, date = as.Date(NA),
                 index = "last_frost", unit = "day of year",
                 stringsAsFactors = FALSE)
    } else {
      last_idx <- max(which(mask))
      data.frame(period = as.Date(paste0(yr, "-01-01")),
                 value = as.double(doy[last_idx]),
                 date = dates[last_idx],
                 index = "last_frost", unit = "day of year",
                 stringsAsFactors = FALSE)
    }
  })
  do.call(rbind, rows)
}
