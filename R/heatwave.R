# ET-SCI heatwave indices, and their mirror image for cold waves.
#
# The heatwaves follow the Expert Team on Sector-specific Climate Indices:
# at least three consecutive days with daily maximum temperature above the
# 90th percentile of the calendar-day distribution from a reference period
# (default 1961-1990). The cold waves turn that round, with daily minimum
# temperature below the 10th percentile. ET-SCI itself defines cold waves
# by the Excess Cold Factor, which is not implemented here. Each family
# has five annual statistics:
#
# - HWN / CWN: number of events
# - HWF / CWF: frequency (total days in events)
# - HWD / CWD: duration (longest event in days)
# - HWM / CWM: magnitude (by default the mean excess of TX over the
#   threshold, or threshold minus TN, on event days)
# - HWA / CWA: amplitude (by default the peak excess on event days)
#
# With `mode = "absolute"`, HWM and HWA follow climpact: the mean over
# events of each event's mean temperature, and the peak temperature of the
# event with the highest mean.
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
#' a spell rather than joining the days either side of it. Each event
#' belongs to the season in which it starts and keeps its full length, so
#' a spell running across 31 December (or 30 June) is counted once. With
#' `season = "summer"` or `"winter"`, days outside the season cannot be
#' part of an event.
#'
#' `m_excess` and `a_excess` are the mean and peak of (value - threshold)
#' for `op = ">"` heatwaves, or (threshold - value) for `op = "<"` cold
#' waves (always non-negative). `m_value` is the mean of the event means of
#' the raw values, and `a_extreme` the peak raw value of the most intense
#' event, both as in climpact: for `op = ">"` the max in the event with the
#' highest mean, for `op = "<"` the min in the event with the lowest. The
#' first event wins a tie. Magnitudes are NA for seasons
#' with no events; everything is NA for seasons with more than 15 missing
#' days.
#' @noRd
.spell_family_stats <- function(values, dates, ref_start, ref_end,
                                percentile, op, min_spell,
                                season = "calendar", lat = NULL) {
  .validate_season_lat(season, lat)
  d <- .daily_calendar(dates, v = values)
  grid <- d$dates
  v <- d$v
  thresholds <- .calendar_day_percentile(v, grid, percentile,
                                         ref_start, ref_end, window = 5L)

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
  matches <- matches & !is.na(sy)
  min_spell <- validate_min_spell(min_spell)
  in_spell <- .find_spells(matches, min_spell)

  r <- rle(in_spell)
  ends <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1L
  ev_start <- starts[r$values]
  ev_end <- ends[r$values]
  ev_label <- sy[ev_start]

  labels <- sort(unique(sy[!is.na(sy)]))
  rows <- lapply(labels, function(lab) {
    k <- which(ev_label == lab)
    if (length(k) == 0L) {
      return(c(0, 0, 0, NA_real_, NA_real_, NA_real_, NA_real_))
    }
    lens <- ev_end[k] - ev_start[k] + 1L
    events <- Map(seq.int, ev_start[k], ev_end[k])
    ex <- excess[unlist(events)]
    means <- vapply(events, function(i) mean(v[i]), numeric(1))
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
    period    = .season_bounds(labels, season, lat)$start,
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
  match.arg(mode, c("excess", "absolute"))
}

# Heatwave family (TX > 90th percentile, calendar-day base) -----------------

#' Heatwave Number (HWN)
#'
#' ET-SCI heatwave family index. Annual count of distinct heatwave events,
#' where a heatwave is a span of at least three consecutive days with
#' daily Tmax above the 90th percentile of the calendar-day distribution
#' from a reference period (default 1961 to 1990).
#'
#' This is the definition based on daily maximum temperature. Perkins and
#' Alexander (2013) also define heatwaves by daily minimum temperature and
#' by the Excess Heat Factor. climpact computes all three, and [ck_ehf()]
#' gives the Excess Heat Factor here.
#'
#' @inheritParams ck_tx10p
#' @param min_spell Integer. Minimum spell length in days (default 3,
#'   the ET-SCI standard).
#' @param season Character. The period each value covers.
#'   `"calendar"` (default) is the calendar year. `"july_june"` is the year
#'   starting 1 July, which keeps a Southern Hemisphere summer in one
#'   period. `"summer"` is the extended summer of Perkins and Alexander
#'   (2013) and climpact, May to September in the north and November to
#'   March in the south: only days in it can be part of a heatwave, as in
#'   climpact. Seasons are labelled by their first day, so the 2019-20
#'   southern summer is `period` 2019-11-01.
#' @param lat Numeric latitude, needed for `season = "summer"`: its sign
#'   picks the hemisphere.
#'
#' @details
#' Each heatwave belongs to the season in which it starts and keeps its
#' full length, so a heatwave running across the end of a season is counted
#' once. A gap in `dates` breaks a heatwave. A season with more than 15
#' missing days is `NA` (see [ck_completeness()]).
#'
#' @section Comparison with climpact:
#' `season = "summer"` follows climpact's definition of HWN, HWF and HWD,
#' as does `mode = "absolute"` for HWM and HWA. Values can still differ,
#' because climpact takes its percentiles over a 15-day window (5 days
#' here), counts the last day or two of a heatwave that began before the
#' season, and cuts a heatwave that outlasts the season 14 days after its
#' end.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @references
#' Perkins, S. E., & Alexander, L. V. (2013). On the measurement of heat
#' waves. *Journal of Climate*, 26(13), 4500-4517.
#' \doi{10.1175/JCLI-D-12-00383.1}
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmax <- 15 + 10 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
#'         rnorm(length(dates))
#' tail(ck_hwn(tmax, dates))
#'
#' # Southern Hemisphere extended summers (November to March)
#' tail(ck_hwn(tmax, dates, season = "summer", lat = -34))
ck_hwn <- function(tmax, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L,
                   season = c("calendar", "july_june", "summer"),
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
#' ET-SCI heatwave family index. Annual total number of days inside any
#' heatwave event (see [ck_hwn()] for the heatwave definition).
#'
#' @inheritParams ck_hwn
#' @inheritSection ck_hwn Comparison with climpact
#' @inherit ck_hwn references
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmax <- 15 + 10 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
#'         rnorm(length(dates))
#' tail(ck_hwf(tmax, dates))
ck_hwf <- function(tmax, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L,
                   season = c("calendar", "july_june", "summer"),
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
#' ET-SCI heatwave family index. Length in days of the longest heatwave
#' event in each year (see [ck_hwn()] for the heatwave definition).
#'
#' @inheritParams ck_hwn
#' @inheritSection ck_hwn Comparison with climpact
#' @inherit ck_hwn references
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmax <- 15 + 10 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
#'         rnorm(length(dates))
#' tail(ck_hwd(tmax, dates))
ck_hwd <- function(tmax, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L,
                   season = c("calendar", "july_june", "summer"),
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
#' Mean intensity of the year's heatwaves. `mode = "excess"` (default)
#' gives the mean of (Tmax - threshold) over all heatwave days.
#' `mode = "absolute"` gives the ET-SCI index, the mean over heatwaves of
#' each one's mean Tmax (Perkins and Alexander 2013), as climpact does: a
#' short heatwave counts as much as a long one. Returns `NA` for years with
#' no heatwaves.
#'
#' @inheritParams ck_hwn
#' @param mode One of `"excess"` (default), in degrees above the threshold,
#'   or `"absolute"`, the ET-SCI definition in degrees C.
#'
#' @inheritSection ck_hwn Comparison with climpact
#' @inherit ck_hwn references
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmax <- 15 + 10 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
#'         rnorm(length(dates))
#' tail(ck_hwm(tmax, dates))
ck_hwm <- function(tmax, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L, mode = c("excess", "absolute"),
                   season = c("calendar", "july_june", "summer"),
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
#' Peak intensity of the year's heatwaves. `mode = "excess"` (default)
#' gives the largest (Tmax - threshold) on any heatwave day. `mode =
#' "absolute"` gives the ET-SCI index, the highest Tmax in the hottest
#' heatwave, which is the one with the highest mean Tmax (Perkins and
#' Alexander 2013), as climpact does. A hotter day in a heatwave with a
#' lower mean does not count. Returns `NA` for years with no heatwaves.
#'
#' @inheritParams ck_hwn
#' @param mode One of `"excess"` (default), in degrees above the threshold,
#'   or `"absolute"`, the ET-SCI definition in degrees C.
#'
#' @inheritSection ck_hwn Comparison with climpact
#' @inherit ck_hwn references
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmax <- 15 + 10 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
#'         rnorm(length(dates))
#' tail(ck_hwa(tmax, dates))
ck_hwa <- function(tmax, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L, mode = c("excess", "absolute"),
                   season = c("calendar", "july_june", "summer"),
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
#' Annual count of distinct cold waves, where a cold wave is a span of at
#' least three consecutive days with daily Tmin below the 10th percentile
#' of the calendar-day distribution from a reference period (default 1961
#' to 1990).
#'
#' This is the heatwave definition of [ck_hwn()] turned round. It is not
#' the ET-SCI cold wave, which is defined by the Excess Cold Factor of
#' Nairn and Fawcett (2013) and computed by climpact.
#'
#' @inheritParams ck_tn10p
#' @param min_spell Integer. Minimum spell length in days (default 3, as
#'   for heatwaves).
#' @param season Character. The period each value covers.
#'   `"calendar"` (default) is the calendar year. `"july_june"` is the year
#'   starting 1 July. `"winter"` is the extended winter, November to March
#'   in the north and May to September in the south (the mirror of the
#'   heatwave extended summer): only days in it can be part of a cold wave.
#'   It keeps a Northern Hemisphere winter in one period. Seasons are
#'   labelled by their first day, so the 2009-10 northern winter is
#'   `period` 2009-11-01.
#' @param lat Numeric latitude, needed for `season = "winter"`: its sign
#'   picks the hemisphere.
#'
#' @details
#' Each cold wave belongs to the season in which it starts and keeps its
#' full length, so a cold wave running across the end of a season is
#' counted once. A gap in `dates` breaks a cold wave. A season with more
#' than 15 missing days is `NA` (see [ck_completeness()]).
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
#' tmin <- 5 + 8 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
#'         rnorm(length(dates))
#' tail(ck_cwn(tmin, dates))
ck_cwn <- function(tmin, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L,
                   season = c("calendar", "july_june", "winter"),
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
#' Annual total number of days inside any cold wave. See [ck_cwn()] for the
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
#' tmin <- 5 + 8 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
#'         rnorm(length(dates))
#' tail(ck_cwf(tmin, dates))
ck_cwf <- function(tmin, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L,
                   season = c("calendar", "july_june", "winter"),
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
#' Length in days of the longest cold wave in each year. See [ck_cwn()] for
#' the definition, which is not the ET-SCI one.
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
#' tmin <- 5 + 8 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
#'         rnorm(length(dates))
#' tail(ck_cwd(tmin, dates))
ck_cwd <- function(tmin, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L,
                   season = c("calendar", "july_june", "winter"),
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
#' Mean intensity of the year's cold waves. `mode = "excess"` (default)
#' gives the mean of (threshold - Tmin) over all cold-wave days, a positive
#' number. `mode = "absolute"` gives the mean over cold waves of each one's
#' mean Tmin, the mirror image of [ck_hwm()]. Returns `NA` for years with
#' no cold waves.
#'
#' @inheritParams ck_cwn
#' @param mode One of `"excess"` (default), in degrees below the threshold,
#'   or `"absolute"`, in degrees C.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmin <- 5 + 8 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
#'         rnorm(length(dates))
#' tail(ck_cwm(tmin, dates))
ck_cwm <- function(tmin, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L, mode = c("excess", "absolute"),
                   season = c("calendar", "july_june", "winter"),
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
#' Peak intensity of the year's cold waves. `mode = "excess"` (default)
#' gives the largest (threshold - Tmin) on any cold-wave day, a positive
#' number. `mode = "absolute"` gives the lowest Tmin in the coldest cold
#' wave, which is the one with the lowest mean Tmin, the mirror image of
#' [ck_hwa()]. Returns `NA` for years with no cold waves.
#'
#' @inheritParams ck_cwn
#' @param mode One of `"excess"` (default), in degrees below the threshold,
#'   or `"absolute"`, in degrees C.
#'
#' @return A data frame with columns `period`, `value`, `index`, and `unit`.
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1961-01-01"), as.Date("1991-12-31"), by = "day")
#' tmin <- 5 + 8 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
#'         rnorm(length(dates))
#' tail(ck_cwa(tmin, dates))
ck_cwa <- function(tmin, dates, ref_start = 1961L, ref_end = 1990L,
                   min_spell = 3L, mode = c("excess", "absolute"),
                   season = c("calendar", "july_june", "winter"),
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
