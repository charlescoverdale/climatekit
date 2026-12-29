# ET-SCI heatwave indices, and their mirror image for cold waves.
#
# The heatwaves follow the Expert Team on Sector-specific Climate Indices as
# set out in Appendix D.1 of the Climpact user guide
# (github.com/ARCCSS-extremes/climpact, www/user_guide): at least three
# consecutive days with daily maximum temperature above the calendar-day
# 90th percentile, "using a 15-day moving window over the user-specified
# base period" (default 1961-1990), "calculated over the extended summer of
# the relevant hemisphere (i.e. only 'summer' heatwaves are detected)". The
# cold waves turn that round, with daily minimum temperature below the 10th
# percentile in the extended winter. ET-SCI itself defines cold waves
# by the Excess Cold Factor, which is not implemented here. Each family
# has five annual statistics:
#
# - HWN / CWN: number of events
# - HWF / CWF: frequency (total days in events)
# - HWD / CWD: duration (longest event in days)
# - HWM / CWM: magnitude (the mean over events of each event's mean
#   temperature)
# - HWA / CWA: amplitude (the peak temperature of the event with the
#   highest mean)
#
# With `mode = "excess"`, HWM and HWA are the mean and largest distance from
# the threshold on event days, which are not ET-SCI indices.
#
# Note: `ck_cwd` here is cold-wave duration; the ETCCDI CWD
# (Consecutive Wet Days) is a different index and lives in
# precipitation.R as `ck_wet_days`.

#' Per-season heatwave / cold-wave family statistics
#'
#' Returns one row per season year with columns:
#'   year, period (first day of the season), n (events), f (days in
#'   events), d (longest event), m_excess, a_excess, m_value, a_extreme.
#'
#' The series is laid on a complete daily grid, so a gap in `dates` breaks
#' a spell rather than joining the days either side of it.
#'
#' With `season = "summer"` or `"winter"`, a season has the events that
#' climpact gives it (user guide, Appendix D.1): those that start in it, and
#' those that start before it and run into it. Of the second kind only the
#' days inside the season count; of an event that outlasts the season, no
#' more than 14 days after its end. With `"calendar"` or `"july_june"`,
#' where one year follows another, each event belongs to the year in which it
#' starts and keeps its full length, so it is counted once.
#'
#' `m_excess` and `a_excess` are the mean and peak of (value - threshold)
#' for `op = ">"` heatwaves, or (threshold - value) for `op = "<"` cold
#' waves (always non-negative). `m_value` is the mean of the event means of
#' the raw values, and `a_extreme` the peak raw value of the most intense
#' event, both as in climpact: for `op = ">"` the max in the event with the
#' highest mean, for `op = "<"` the min in the event with the lowest. The
#' first event wins a tie. For seasons with no events, n and f are 0 and the
#' rest NA, as the user guide says; everything is NA for seasons with more
#' than 15 missing days.
#' @noRd
.spell_family_stats <- function(values, dates, ref_start, ref_end,
                                percentile, op, min_spell, season, lat) {
  .validate_season_lat(season, lat)
  d <- .daily_calendar(dates, v = values)
  grid <- d$dates
  v <- d$v
  thresholds <- .calendar_day_percentile(v, grid, percentile,
                                         ref_start, ref_end, window = 15L)

  thr <- thresholds[.calendar_day(grid)]
  sy <- .season_years(grid, season, lat)

  if (identical(op, ">")) {
    matches <- !is.na(v) & !is.na(thr) & v > thr
    excess <- v - thr
  } else if (identical(op, "<")) {
    matches <- !is.na(v) & !is.na(thr) & v < thr
    excess <- thr - v
  } else {
    cli::cli_abort("Internal: unsupported {.arg op}.")
  }
  min_spell <- validate_min_spell(min_spell)
  in_spell <- .find_spells(matches, min_spell)

  r <- rle(in_spell)
  ends <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1L
  ev_start <- starts[r$values]
  ev_end <- ends[r$values]

  labels <- sort(unique(sy[!is.na(sy)]))
  bounds <- .season_bounds(labels, season, lat)
  first <- as.integer(bounds$start - grid[1L]) + 1L
  last <- as.integer(bounds$end - grid[1L]) + 1L
  part_year <- season %in% c("summer", "winter")

  rows <- lapply(seq_along(labels), function(i) {
    if (part_year) {
      k <- which(ev_start <= last[i] & ev_end >= first[i])
      from <- pmax(ev_start[k], first[i])
      to <- pmin(ev_end[k], last[i] + 14L)
    } else {
      k <- which(ev_start >= first[i] & ev_start <= last[i])
      from <- ev_start[k]
      to <- ev_end[k]
    }
    if (length(k) == 0L) {
      return(c(0, 0, NA_real_, NA_real_, NA_real_, NA_real_, NA_real_))
    }
    lens <- to - from + 1L
    events <- Map(seq.int, from, to)
    ex <- excess[unlist(events)]
    means <- vapply(events, function(e) mean(v[e]), numeric(1))
    peak <- if (identical(op, ">")) {
      max(v[events[[which.max(means)]]])
    } else {
      min(v[events[[which.min(means)]]])
    }
    c(length(k), sum(lens), max(lens), mean(ex), max(ex), mean(means), peak)
  })
  m <- matrix(unlist(rows), ncol = 7L, byrow = TRUE)
  # A day without a value or a threshold cannot be judged, so it is missing
  incomplete <- .incomplete_seasons(labels, !is.na(excess), grid, sy, season,
                                    lat)
  m[incomplete, ] <- NA_real_

  data.frame(
    year      = as.integer(labels),
    period    = bounds$start,
    n         = m[, 1],
    f         = m[, 2],
    d         = m[, 3],
    m_excess  = m[, 4],
    a_excess  = m[, 5],
    m_value   = m[, 6],
    a_extreme = m[, 7],
    stringsAsFactors = FALSE
  )
}

#' Build a spell-family result from `.spell_family_stats()` output
#' @noRd
.spell_result <- function(stats, values, index_name, unit) {
  data.frame(
    period = stats$period,
    value = as.numeric(values),
    index = index_name,
    unit = unit,
    stringsAsFactors = FALSE
  )
}

#' Validate the spell-family `mode` argument
#' @noRd
.validate_spell_mode <- function(mode) {
  match.arg(mode, c("absolute", "excess"))
}

# Heatwave family (TX > 90th percentile, calendar-day base) -----------------

#' Heatwave Number (HWN)
#'
#' Number of heatwaves in each summer, the ET-SCI index Tx90-HWN. A heatwave
#' is a run of at least three days with daily Tmax above the 90th percentile
#' for the calendar day, taken over a 15-day window in a reference period
#' (default 1961 to 1990). Summer is May to September in the north and
#' November to March in the south, so `lat` is needed.
#'
#' This is the definition based on daily maximum temperature. Perkins and
#' Alexander (2013) also define heatwaves by daily minimum temperature and
#' by the Excess Heat Factor. climpact computes all three, and [ck_ehf()]
#' gives the Excess Heat Factor here.
#'
#' @inheritParams ck_tx10p
#' @param min_spell Integer. Minimum spell length in days (default 3,
#'   the ET-SCI standard).
#' @param season Character. The part of the year searched. `"summer"`
#'   (default) is the ET-SCI extended summer: May to September in the north,
#'   November to March in the south. `"calendar"` and `"july_june"` search
#'   the whole year, from 1 January or from 1 July. They count unusually
#'   warm spells at any time of year, including mild spells in winter, and
#'   are not ET-SCI indices. Seasons are labelled by their first day, so the
#'   2019-20 southern summer is `period` 2019-11-01.
#' @param lat Numeric latitude, needed for `season = "summer"`: its sign
#'   picks the hemisphere.
#'
#' @section Which days count:
#' With `season = "summer"`, a heatwave counts if any of its days falls in
#' the season. The days before the season are left out, and so are those
#' more than 14 days after its end, as in climpact. With `"calendar"` and
#' `"july_june"`, a heatwave belongs to the year in which it starts and
#' keeps its full length. A gap in `dates` breaks a heatwave. A season with
#' more than 15 missing days is `NA` (see [ck_completeness()]).
#'
#' @section Comparison with climpact:
#' The definitions are those of the climpact user guide, Appendix D.1. The
#' five heatwave indices equal those of climpact's own code in every summer
#' at New York (1950 to 2024), Melbourne (1900 to 2014) and Adelaide (1955 to
#' 2025), with one exception. climpact drops 29 February, so a heatwave of
#' 27 to 29 February 1972 at Adelaide has only two days there and does not
#' count. climpact also leaves a summer missing when days are missing
#' elsewhere in its calendar year.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @references
#' Perkins, S. E., & Alexander, L. V. (2013). On the measurement of heat
#' waves. *Journal of Climate*, 26(13), 4500-4517.
#' \doi{10.1175/JCLI-D-12-00383.1}
#'
#' Climpact user guide, Appendix D: heatwave calculations.
#' <https://github.com/ARCCSS-extremes/climpact/blob/master/www/user_guide/Climpact_user_guide.md>
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmax <- 15 - 10 * cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365) +
#'         as.numeric(arima.sim(list(ar = 0.7), length(dates), sd = 2))
#' tail(ck_hwn(tmax, dates, lat = 51))
#'
#' # Warm spells at any time of year, winter included
#' tail(ck_hwn(tmax, dates, season = "calendar"))
ck_hwn <- function(tmax, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L,
                   season = c("summer", "calendar", "july_june"),
                   lat = NULL) {
  season <- match.arg(season)
  validate_temperature(tmax, "tmax")
  validate_dates(dates, length(tmax))
  stats <- .spell_family_stats(tmax, dates, ref_start, ref_end,
                               percentile = 0.90, op = ">",
                               min_spell = min_spell,
                               season = season, lat = lat)
  .spell_result(stats, as.numeric(stats$n), "hwn", "events")
}

#' Heatwave Frequency (HWF)
#'
#' Number of days in heatwaves in each summer, the ET-SCI index Tx90-HWF.
#' See [ck_hwn()] for the heatwave definition.
#'
#' @inheritParams ck_hwn
#' @inheritSection ck_hwn Which days count
#' @inheritSection ck_hwn Comparison with climpact
#' @inherit ck_hwn references
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmax <- 15 - 10 * cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365) +
#'         as.numeric(arima.sim(list(ar = 0.7), length(dates), sd = 2))
#' tail(ck_hwf(tmax, dates, lat = 51))
ck_hwf <- function(tmax, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L,
                   season = c("summer", "calendar", "july_june"),
                   lat = NULL) {
  season <- match.arg(season)
  validate_temperature(tmax, "tmax")
  validate_dates(dates, length(tmax))
  stats <- .spell_family_stats(tmax, dates, ref_start, ref_end,
                               percentile = 0.90, op = ">",
                               min_spell = min_spell,
                               season = season, lat = lat)
  .spell_result(stats, as.numeric(stats$f), "hwf", "days")
}

#' Heatwave Duration (HWD)
#'
#' Length in days of the longest heatwave in each summer, the ET-SCI index
#' Tx90-HWD. Returns `NA`, not 0, for summers with no heatwaves, as the
#' definition says. See [ck_hwn()] for the heatwave definition.
#'
#' @inheritParams ck_hwn
#' @inheritSection ck_hwn Which days count
#' @inheritSection ck_hwn Comparison with climpact
#' @inherit ck_hwn references
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmax <- 15 - 10 * cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365) +
#'         as.numeric(arima.sim(list(ar = 0.7), length(dates), sd = 2))
#' tail(ck_hwd(tmax, dates, lat = 51))
ck_hwd <- function(tmax, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L,
                   season = c("summer", "calendar", "july_june"),
                   lat = NULL) {
  season <- match.arg(season)
  validate_temperature(tmax, "tmax")
  validate_dates(dates, length(tmax))
  stats <- .spell_family_stats(tmax, dates, ref_start, ref_end,
                               percentile = 0.90, op = ">",
                               min_spell = min_spell,
                               season = season, lat = lat)
  .spell_result(stats, as.numeric(stats$d), "hwd", "days")
}

#' Heatwave Magnitude (HWM)
#'
#' Average temperature of the summer's heatwaves, the ET-SCI index Tx90-HWM:
#' the mean over heatwaves of each one's mean Tmax, so a short heatwave
#' counts as much as a long one. Returns `NA` for summers with no heatwaves.
#' See [ck_hwn()] for the heatwave definition.
#'
#' `mode = "excess"` gives the mean of (Tmax - threshold) over all heatwave
#' days instead. It is useful for comparing places with different climates,
#' but it is not the ET-SCI index.
#'
#' @inheritParams ck_hwn
#' @param mode One of `"absolute"` (default), the ET-SCI definition, or
#'   `"excess"`, in degrees above the threshold. Both are in degrees C.
#'
#' @inheritSection ck_hwn Which days count
#' @inheritSection ck_hwn Comparison with climpact
#' @inherit ck_hwn references
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmax <- 15 - 10 * cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365) +
#'         as.numeric(arima.sim(list(ar = 0.7), length(dates), sd = 2))
#' tail(ck_hwm(tmax, dates, lat = 51))
ck_hwm <- function(tmax, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L, mode = c("absolute", "excess"),
                   season = c("summer", "calendar", "july_june"),
                   lat = NULL) {
  season <- match.arg(season)
  validate_temperature(tmax, "tmax")
  validate_dates(dates, length(tmax))
  mode <- .validate_spell_mode(mode)
  stats <- .spell_family_stats(tmax, dates, ref_start, ref_end,
                               percentile = 0.90, op = ">",
                               min_spell = min_spell,
                               season = season, lat = lat)
  vals <- if (mode == "excess") stats$m_excess else stats$m_value
  .spell_result(stats, vals, "hwm", "\u00b0C")
}

#' Heatwave Amplitude (HWA)
#'
#' Peak temperature of the summer's hottest heatwave, the ET-SCI index
#' Tx90-HWA: the highest Tmax in the heatwave with the highest mean Tmax. A
#' hotter day in a heatwave with a lower mean does not count. Returns `NA`
#' for summers with no heatwaves. See [ck_hwn()] for the heatwave definition.
#'
#' `mode = "excess"` gives the largest (Tmax - threshold) on any heatwave
#' day instead, which is not the ET-SCI index.
#'
#' @inheritParams ck_hwm
#'
#' @inheritSection ck_hwn Which days count
#' @inheritSection ck_hwn Comparison with climpact
#' @inherit ck_hwn references
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmax <- 15 - 10 * cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365) +
#'         as.numeric(arima.sim(list(ar = 0.7), length(dates), sd = 2))
#' tail(ck_hwa(tmax, dates, lat = 51))
ck_hwa <- function(tmax, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L, mode = c("absolute", "excess"),
                   season = c("summer", "calendar", "july_june"),
                   lat = NULL) {
  season <- match.arg(season)
  validate_temperature(tmax, "tmax")
  validate_dates(dates, length(tmax))
  mode <- .validate_spell_mode(mode)
  stats <- .spell_family_stats(tmax, dates, ref_start, ref_end,
                               percentile = 0.90, op = ">",
                               min_spell = min_spell,
                               season = season, lat = lat)
  vals <- if (mode == "excess") stats$a_excess else stats$a_extreme
  .spell_result(stats, vals, "hwa", "\u00b0C")
}

# Cold-wave family (TN < 10th percentile, calendar-day base) ----------------

#' Cold-Wave Number (CWN)
#'
#' Number of cold waves in each winter, where a cold wave is a run of at
#' least three days with daily Tmin below the 10th percentile for the
#' calendar day, taken over a 15-day window in a reference period (default
#' 1961 to 1990). Winter is November to March in the north and May to
#' September in the south, so `lat` is needed.
#'
#' This is the heatwave definition of [ck_hwn()] turned round. It is not
#' the ET-SCI cold wave, which is defined by the Excess Cold Factor of
#' Nairn and Fawcett (2013) and computed by climpact.
#'
#' @inheritParams ck_tn10p
#' @param min_spell Integer. Minimum spell length in days (default 3, as
#'   for heatwaves).
#' @param season Character. The part of the year searched. `"winter"`
#'   (default) is November to March in the north and May to September in the
#'   south, the mirror of the heatwave summer. `"calendar"` and
#'   `"july_june"` search the whole year, from 1 January or from 1 July, and
#'   so count unusually cool spells in summer too. Seasons are labelled by
#'   their first day, so the 2009-10 northern winter is `period` 2009-11-01.
#' @param lat Numeric latitude, needed for `season = "winter"`: its sign
#'   picks the hemisphere.
#'
#' @details
#' With `season = "winter"`, a cold wave counts if any of its days falls in
#' the season; days before the season, and those more than 14 days after its
#' end, are left out. With `"calendar"` and `"july_june"`, a cold wave
#' belongs to the year in which it starts and keeps its full length. A gap in
#' `dates` breaks a cold wave. A season with more than 15 missing days is
#' `NA` (see [ck_completeness()]).
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @references
#' Nairn, J. R., & Fawcett, R. J. B. (2013). Defining heatwaves: heatwave
#' defined as a heat-impact event servicing all community and business
#' sectors in Australia. *CAWCR Technical Report No. 060*.
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmin <- 5 - 8 * cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365) +
#'         as.numeric(arima.sim(list(ar = 0.7), length(dates), sd = 2))
#' tail(ck_cwn(tmin, dates, lat = 51))
ck_cwn <- function(tmin, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L,
                   season = c("winter", "calendar", "july_june"),
                   lat = NULL) {
  season <- match.arg(season)
  validate_temperature(tmin, "tmin")
  validate_dates(dates, length(tmin))
  stats <- .spell_family_stats(tmin, dates, ref_start, ref_end,
                               percentile = 0.10, op = "<",
                               min_spell = min_spell,
                               season = season, lat = lat)
  .spell_result(stats, as.numeric(stats$n), "cwn", "events")
}

#' Cold-Wave Frequency (CWF)
#'
#' Number of days in cold waves in each winter. See [ck_cwn()] for the
#' definition, which is not the ET-SCI one.
#'
#' @inheritParams ck_cwn
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmin <- 5 - 8 * cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365) +
#'         as.numeric(arima.sim(list(ar = 0.7), length(dates), sd = 2))
#' tail(ck_cwf(tmin, dates, lat = 51))
ck_cwf <- function(tmin, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L,
                   season = c("winter", "calendar", "july_june"),
                   lat = NULL) {
  season <- match.arg(season)
  validate_temperature(tmin, "tmin")
  validate_dates(dates, length(tmin))
  stats <- .spell_family_stats(tmin, dates, ref_start, ref_end,
                               percentile = 0.10, op = "<",
                               min_spell = min_spell,
                               season = season, lat = lat)
  .spell_result(stats, as.numeric(stats$f), "cwf", "days")
}

#' Cold-Wave Duration (CWD)
#'
#' Length in days of the longest cold wave in each winter, or `NA` if there
#' was none. See [ck_cwn()] for the definition, which is not the ET-SCI one.
#'
#' Note: the same letters CWD also denote the ETCCDI **Consecutive Wet
#' Days** precipitation index, which is unrelated and is implemented in
#' [ck_wet_days()]. These are two different indices that share an
#' acronym in the climate-extremes literature.
#'
#' @inheritParams ck_cwn
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmin <- 5 - 8 * cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365) +
#'         as.numeric(arima.sim(list(ar = 0.7), length(dates), sd = 2))
#' tail(ck_cwd(tmin, dates, lat = 51))
ck_cwd <- function(tmin, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L,
                   season = c("winter", "calendar", "july_june"),
                   lat = NULL) {
  season <- match.arg(season)
  validate_temperature(tmin, "tmin")
  validate_dates(dates, length(tmin))
  stats <- .spell_family_stats(tmin, dates, ref_start, ref_end,
                               percentile = 0.10, op = "<",
                               min_spell = min_spell,
                               season = season, lat = lat)
  .spell_result(stats, as.numeric(stats$d), "cwd", "days")
}

#' Cold-Wave Magnitude (CWM)
#'
#' Average temperature of the winter's cold waves: the mean over cold waves
#' of each one's mean Tmin, the mirror image of [ck_hwm()]. `mode = "excess"`
#' gives the mean of (threshold - Tmin) over all cold-wave days, a positive
#' number. Returns `NA` for winters with no cold waves. See [ck_cwn()] for
#' the definition, which is not the ET-SCI one.
#'
#' @inheritParams ck_cwn
#' @param mode One of `"absolute"` (default), the temperature in degrees C,
#'   or `"excess"`, in degrees below the threshold.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmin <- 5 - 8 * cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365) +
#'         as.numeric(arima.sim(list(ar = 0.7), length(dates), sd = 2))
#' tail(ck_cwm(tmin, dates, lat = 51))
ck_cwm <- function(tmin, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L, mode = c("absolute", "excess"),
                   season = c("winter", "calendar", "july_june"),
                   lat = NULL) {
  season <- match.arg(season)
  validate_temperature(tmin, "tmin")
  validate_dates(dates, length(tmin))
  mode <- .validate_spell_mode(mode)
  stats <- .spell_family_stats(tmin, dates, ref_start, ref_end,
                               percentile = 0.10, op = "<",
                               min_spell = min_spell,
                               season = season, lat = lat)
  vals <- if (mode == "excess") stats$m_excess else stats$m_value
  .spell_result(stats, vals, "cwm", "\u00b0C")
}

#' Cold-Wave Amplitude (CWA)
#'
#' Lowest Tmin in the winter's coldest cold wave, which is the one with the
#' lowest mean Tmin, the mirror image of [ck_hwa()]. `mode = "excess"` gives
#' the largest (threshold - Tmin) on any cold-wave day, a positive number.
#' Returns `NA` for winters with no cold waves. See [ck_cwn()] for the
#' definition, which is not the ET-SCI one.
#'
#' @inheritParams ck_cwm
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmin <- 5 - 8 * cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365) +
#'         as.numeric(arima.sim(list(ar = 0.7), length(dates), sd = 2))
#' tail(ck_cwa(tmin, dates, lat = 51))
ck_cwa <- function(tmin, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L, mode = c("absolute", "excess"),
                   season = c("winter", "calendar", "july_june"),
                   lat = NULL) {
  season <- match.arg(season)
  validate_temperature(tmin, "tmin")
  validate_dates(dates, length(tmin))
  mode <- .validate_spell_mode(mode)
  stats <- .spell_family_stats(tmin, dates, ref_start, ref_end,
                               percentile = 0.10, op = "<",
                               min_spell = min_spell,
                               season = season, lat = lat)
  vals <- if (mode == "excess") stats$a_excess else stats$a_extreme
  .spell_result(stats, vals, "cwa", "\u00b0C")
}
