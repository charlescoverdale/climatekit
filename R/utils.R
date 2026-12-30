# Input validation and period aggregation helpers

#' Validate numeric vector input
#' @noRd
validate_numeric <- function(x, name) {

if (!is.numeric(x)) {
    cli::cli_abort("{.arg {name}} must be a numeric vector.")
  }
  invisible(x)
}

#' Validate a single number, such as a base temperature or a threshold
#' @noRd
validate_number <- function(x, name) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x)) {
    cli::cli_abort("{.arg {name}} must be a single number.")
  }
  invisible(x)
}

#' Validate a TRUE or FALSE argument
#' @noRd
validate_flag <- function(x, name) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    cli::cli_abort("{.arg {name}} must be {.val TRUE} or {.val FALSE}.")
  }
  invisible(x)
}

#' Validate a vector that cannot be negative, such as wind speed
#' @noRd
validate_nonnegative <- function(x, name) {
  validate_numeric(x, name)
  bad <- !is.na(x) & (x < 0 | is.infinite(x))
  if (any(bad)) {
    cli::cli_abort(c(
      "{.arg {name}} contains {sum(bad)} negative or infinite value{?s}.",
      "i" = "Convert missing-data sentinels such as -999 to {.val NA} before calling."
    ))
  }
  invisible(x)
}

#' Validate relative humidity in per cent
#'
#' Sensors can read a little over 100, so that warns. So does a vector with
#' nothing above 1, which is a share: air is never that dry.
#' @noRd
validate_humidity <- function(x, name) {
  validate_nonnegative(x, name)
  over <- !is.na(x) & x > 100
  if (any(over)) {
    cli::cli_warn(
      "{.arg {name}} contains {sum(over)} value{?s} above 100 per cent."
    )
  }
  if (any(x > 0, na.rm = TRUE) && all(x <= 1, na.rm = TRUE)) {
    cli::cli_warn(c(
      "{.arg {name}} has no value above 1, so it looks like a share.",
      "i" = "Give relative humidity in per cent: 60, not 0.6."
    ))
  }
  invisible(x)
}

#' Validate the length of a spell in days
#' @noRd
validate_min_spell <- function(min_spell) {
  if (!is.numeric(min_spell) || length(min_spell) != 1L ||
      !is.finite(min_spell) || min_spell < 1 ||
      min_spell != round(min_spell)) {
    cli::cli_abort("{.arg min_spell} must be a whole number of days, 1 or more.")
  }
  as.integer(min_spell)
}

#' Validate a precipitation vector
#'
#' Precipitation cannot be negative, so a negative value always signals bad
#' input: most often a missing-data sentinel such as -999 that was never
#' converted to `NA`. Left unchecked these are silently summed into totals
#' and counted as dry days, so this errors rather than warns.
#' @noRd
validate_precip <- function(x, name = "precip") {
  validate_numeric(x, name)
  neg <- !is.na(x) & x < 0
  if (any(neg)) {
    cli::cli_abort(c(
      "{.arg {name}} contains {sum(neg)} negative value{?s}; precipitation cannot be negative.",
      "i" = "The smallest value is {min(x, na.rm = TRUE)}.",
      "i" = "Convert missing-data sentinels such as -999 to {.val NA} before calling."
    ))
  }
  invisible(x)
}

#' Validate a temperature vector
#'
#' Warns on values outside a generous physical range. The lowest and highest
#' temperatures ever recorded on Earth are -89.2 and 56.7 degrees C, so
#' anything beyond -95 to 70 is almost certainly a sentinel value, of which
#' -99.9 is a common one, rather than an observation. This warns rather than
#' errors because a caller may legitimately be working with model output on
#' another scale.
#'
#' Also warns when a year or more of values has a middle no place on Earth
#' reaches, which is what Fahrenheit looks like. Makkah is about the hottest
#' city there is: its highest yearly median is 40.8 for the daily maximum
#' and 33.3 for the mean (GHCN-Daily SAM00041030); Death Valley's is 20.6
#' for the daily minimum (USC00042319). A cold place in Fahrenheit passes.
#' @noRd
validate_temperature <- function(x, name) {
  validate_numeric(x, name)
  odd <- !is.na(x) & (x < -95 | x > 70)
  if (any(odd)) {
    cli::cli_warn(c(
      "{.arg {name}} contains {sum(odd)} value{?s} outside -95 to 70 degrees C.",
      "i" = "The range is {min(x, na.rm = TRUE)} to {max(x, na.rm = TRUE)}.",
      "i" = "Convert missing-data sentinels such as -99.9 and -999 to {.val NA} before calling, and check that the values are not in Fahrenheit or kelvin."
    ))
  } else if (sum(!is.na(x)) >= 360L) {
    middle <- stats::median(x, na.rm = TRUE)
    if (middle > switch(name, tmin = 35, tavg = 40, 45)) {
      cli::cli_warn(c(
        "Half the values of {.arg {name}} are above {round(middle, 1)}, hotter than any place on Earth in degrees C.",
        "i" = "They look like Fahrenheit. Convert with {.code (x - 32) * 5 / 9}."
      ))
    }
  }
  invisible(x)
}

#' Check that tmin never exceeds tmax
#'
#' A minimum above the maximum means the two columns have been swapped or
#' the data are corrupt. Without this, indices such as DTR return negative
#' values that look like real results.
#' @noRd
validate_tmin_tmax <- function(tmin, tmax) {
  bad <- !is.na(tmin) & !is.na(tmax) & tmin > tmax
  if (any(bad)) {
    i <- which(bad)[1]
    cli::cli_abort(c(
      "{.arg tmin} exceeds {.arg tmax} on {sum(bad)} day{?s}.",
      "i" = "First at position {i}: tmin = {tmin[i]}, tmax = {tmax[i]}.",
      "i" = "Check that {.arg tmin} and {.arg tmax} have not been swapped."
    ))
  }
  invisible(TRUE)
}

#' Say which hemisphere is taken when `lat` is left out
#' @noRd
say_north <- function() {
  cli::cli_inform(
    c("i" = "Taking the seasons of the northern hemisphere. Set {.arg lat} for a place in the south."),
    .frequency = "once", .frequency_id = "climatekit_north"
  )
}

#' Validate dates vector
#' @noRd
validate_dates <- function(dates, n) {
  if (!inherits(dates, "Date")) {
    cli::cli_abort("{.arg dates} must be a {.cls Date} vector.")
  }
  if (length(dates) != n) {
    cli::cli_abort(
      "{.arg dates} must have the same length as the data vector ({n}), not {length(dates)}."
    )
  }
  bad <- which(!is.finite(as.numeric(dates)))
  if (length(bad) > 0L) {
    cli::cli_abort(c(
      "{.arg dates} must not contain missing values: {length(bad)} found.",
      "i" = "At position{cli::qty(length(bad))}{?s} {(.first_few(bad))}",
      "i" = "Drop those rows, or fill in the dates, before calling."
    ))
  }
  invisible(dates)
}

#' The first five elements as text, for error messages
#' @noRd
.first_few <- function(x) {
  shown <- paste(x[seq_len(min(5L, length(x)))], collapse = ", ")
  if (length(x) > 5L) paste0(shown, ", ...") else shown
}

#' Lay daily data on a complete calendar
#'
#' Indices that aggregate days or look across them call this first, so that
#' none depends on how the rows were supplied: repeated dates stop, rows
#' are put in date order, and days absent between the first and last date
#' are added with `NA` values. `...` holds the daily vectors, named. Returns
#' a list of those vectors plus `dates`.
#' @noRd
.daily_calendar <- function(dates, ...) {
  x <- list(...)
  day <- floor(as.numeric(dates))
  if (length(day) == 0L) {
    cli::cli_abort("{.arg dates} is empty: there are no days to work on.")
  }
  if (any(diff(day) != 1)) {
    if (anyDuplicated(day)) {
      dup <- format(.Date(sort(unique(day[duplicated(day)]))))
      cli::cli_abort(c(
        "{.arg dates} must not contain duplicates: {length(dup)} duplicated date{?s}.",
        "x" = "{(.first_few(dup))}",
        "i" = "Each day must appear once. Remove repeated rows, or run each station separately."
      ))
    }
    grid <- seq(min(day), max(day))
    pos <- match(grid, day)
    x <- lapply(x, `[`, pos)
    day <- as.numeric(grid)
  }
  c(list(dates = .Date(day)), x)
}

#' Validate a latitude
#' @noRd
validate_lat <- function(lat) {
  if (!is.numeric(lat) || length(lat) != 1L || is.na(lat) || abs(lat) > 90) {
    cli::cli_abort("{.arg lat} must be a single number from -90 to 90.")
  }
  invisible(lat)
}

#' Validate an accumulation period in months
#' @noRd
validate_scale <- function(scale) {
  if (!is.numeric(scale) || length(scale) != 1L || !is.finite(scale) ||
      scale < 1 || scale != round(scale)) {
    cli::cli_abort("{.arg scale} must be a whole number of months, 1 or more.")
  }
  as.integer(scale)
}

#' Which dates fall in the reference period, with a warning if few years do
#'
#' WMO-No. 1203 asks for data in at least 80 per cent of the years behind a
#' climate normal. The defaults, 1961 to 1990, start before many records do.
#' @param values The data behind the threshold. Years without any are not
#'   counted.
#' @noRd
.in_reference <- function(dates, values, ref_start, ref_end) {
  validate_number(ref_start, "ref_start")
  validate_number(ref_end, "ref_end")
  if (ref_start > ref_end) {
    cli::cli_abort(
      "{.arg ref_start} ({ref_start}) must not be after {.arg ref_end} ({ref_end})."
    )
  }
  years <- as.integer(format(dates, "%Y"))
  in_ref <- years >= ref_start & years <= ref_end
  if (!any(in_ref)) {
    cli::cli_abort(
      "No data in reference period {ref_start}-{ref_end}; supply data covering the period or pass {.arg ref_start} / {.arg ref_end}."
    )
  }
  wanted <- ref_end - ref_start + 1
  found <- length(unique(years[in_ref & !is.na(values)]))
  if (found > 0L && found < 0.8 * wanted) {
    cli::cli_warn(c(
      "The reference period {ref_start}-{ref_end} has data in only {found} of its {wanted} years.",
      "i" = "The threshold comes from those years. Pass {.arg ref_start} and {.arg ref_end} to choose a period the record covers."
    ))
  }
  in_ref
}

#' Validate and parse period argument
#' @noRd
validate_period <- function(period) {
  period <- match.arg(period, c("annual", "monthly"))
  period
}

#' Extract period labels from dates
#' @noRd
get_periods <- function(dates, period) {
  if (period == "annual") {
    as.integer(format(dates, "%Y"))
  } else {
    format(dates, "%Y-%m")
  }
}

#' Convert period labels to Date objects
#' @noRd
period_to_date <- function(period_labels, period) {
  if (period == "annual") {
    as.Date(paste0(period_labels, "-01-01"))
  } else {
    as.Date(paste0(period_labels, "-01"))
  }
}

#' Build output data.frame
#' @noRd
build_result <- function(period_labels, values, index_name, unit, period) {
  data.frame(
    period = period_to_date(period_labels, period),
    value = values,
    index = index_name,
    unit = unit,
    stringsAsFactors = FALSE
  )
}

#' Aggregate by period applying a function
#'
#' Rows may be in any order and days may be absent (see
#' `.daily_calendar()`); results are in period order. Periods that fail
#' the completeness rule are NA (see `.mask_incomplete_periods()`). `ok` is
#' TRUE where the day has a usable value; it defaults to the
#' non-missingness of `x`.
#' @noRd
aggregate_by_period <- function(x, dates, period, fun, na.rm = TRUE,
                                ok = !is.na(x)) {
  d <- .daily_calendar(dates, x = x, ok = ok)
  dates <- d$dates
  x <- d$x
  ok <- d$ok %in% TRUE
  periods <- get_periods(dates, period)
  unique_periods <- unique(periods)
  values <- vapply(unique_periods, function(p) {
    v <- x[periods == p]
    if (na.rm && all(is.na(v))) return(NA_real_)
    fun(v, na.rm = na.rm)
  }, numeric(1))
  values <- .mask_incomplete_periods(values, ok, dates, period)
  list(periods = unique_periods, values = values)
}

#' Count by period where condition is TRUE
#'
#' `condition` is NA wherever the input was NA, so by default its
#' missingness is the input's. Pass `ok` when the condition has already
#' had its NAs replaced (spell indicators, for example). Periods that fail
#' the completeness rule are NA.
#' @noRd
count_by_period <- function(condition, dates, period,
                            ok = !is.na(condition)) {
  d <- .daily_calendar(dates, condition = condition, ok = ok)
  dates <- d$dates
  condition <- d$condition
  ok <- d$ok %in% TRUE
  periods <- get_periods(dates, period)
  unique_periods <- unique(periods)
  values <- vapply(unique_periods, function(p) {
    sum(condition[periods == p], na.rm = TRUE)
  }, numeric(1))
  values <- .mask_incomplete_periods(values, ok, dates, period)
  list(periods = unique_periods, values = values)
}

#' Is it a leap year?
#' @noRd
.is_leap <- function(yr) {
  (yr %% 4L == 0L & yr %% 100L != 0L) | yr %% 400L == 0L
}

#' Calendar days in each labelled period
#' @noRd
.days_in_period <- function(labels, period) {
  if (period == "annual") {
    return(ifelse(.is_leap(as.integer(labels)), 366, 365))
  }
  first <- as.Date(paste0(labels, "-01"))
  as.numeric(as.Date(format(first + 31, "%Y-%m-01")) - first)
}

#' Missing days in each period
#'
#' For each period, in the order of `unique(get_periods(dates, period))`,
#' the number of calendar days without a usable value: `ok` is FALSE, or
#' the date is absent from `dates`.
#' @noRd
.missing_days_by_period <- function(ok, dates, period) {
  periods <- get_periods(dates, period)
  unique_periods <- unique(periods)
  observed <- as.numeric(table(factor(periods[ok], levels = unique_periods)))
  .days_in_period(unique_periods, period) - observed
}

#' The most missing days a complete period may have
#'
#' The ETCCDI completeness rule (Zhang et al. 2011; `max.missing.days` in
#' climdex.pcic): a month with more than 3 missing days, or a year with
#' more than 15, has no value. A year also has none if one of its months
#' fails: see `.incomplete_periods()`.
#' @noRd
.max_missing_days <- function(period) {
  if (period == "annual") 15 else 3
}

#' Is the completeness rule switched off?
#'
#' `options(climatekit.missing = "ignore")` computes every index over
#' whatever days are present, as climatekit did before 0.3.0.
#' @noRd
.ignore_missing <- function() {
  policy <- getOption("climatekit.missing", "climdex")
  if (!is.character(policy) || length(policy) != 1L ||
      !policy %in% c("climdex", "ignore")) {
    cli::cli_abort(
      "{.code options(climatekit.missing)} must be {.val climdex} or {.val ignore}."
    )
  }
  identical(policy, "ignore")
}

#' Which periods fail the completeness rule
#'
#' One logical per period, in the order of
#' `unique(get_periods(dates, period))`. A year fails with more than 15
#' missing days, or when any of its months has more than 3, as in
#' climdex.pcic.
#' @noRd
.incomplete_periods <- function(ok, dates, period) {
  too_many <- .missing_days_by_period(ok, dates, period) >
    .max_missing_days(period)
  if (period == "annual") {
    months <- .complete_months(ok, dates)
    failed <- as.integer(sub("-.*$", "", names(months)[!months]))
    too_many <- too_many | unique(get_periods(dates, period)) %in% failed
  }
  too_many
}

#' Set periods with too many missing days to NA
#'
#' Applies `.incomplete_periods()` unless the rule is switched off, when
#' only periods with no usable day at all are NA. `ok` is TRUE where the
#' day has a usable value.
#' @noRd
.mask_incomplete_periods <- function(values, ok, dates, period) {
  drop <- if (.ignore_missing()) {
    periods <- get_periods(dates, period)
    !unique(periods) %in% periods[ok]
  } else {
    .incomplete_periods(ok, dates, period)
  }
  values[drop] <- NA_real_
  values
}

#' Which calendar months pass the completeness rule
#'
#' A named logical vector, one element per `"YYYY-MM"` label present in
#' `dates`, TRUE when the month has no more than `.max_missing_days()`
#' missing days.
#' @noRd
.complete_months <- function(ok, dates) {
  labels <- unique(get_periods(dates, "monthly"))
  missing <- .missing_days_by_period(ok, dates, "monthly")
  stats::setNames(missing <= .max_missing_days("monthly"), labels)
}

#' Does every month of a season pass the completeness rule?
#'
#' `months` are `"YYYY-MM"` labels; a month absent from the record fails.
#' Always TRUE when the rule is switched off.
#' @noRd
.season_complete <- function(months, complete) {
  if (.ignore_missing()) {
    return(TRUE)
  }
  ok <- complete[months]
  all(!is.na(ok) & ok)
}

#' Season year of each date
#'
#' `"calendar"`: calendar year. `"july_june"`: the year starting 1 July.
#' `"summer"`: the extended summer of Perkins and Alexander (2013) and
#' climpact, May-September in the north and November-March in the south.
#' Seasons are labelled by the year in which they start; days outside a
#' summer are NA. `lat` picks the hemisphere.
#' @noRd
.season_years <- function(dates, season, lat = NULL) {
  yr <- as.integer(format(dates, "%Y"))
  mo <- as.integer(format(dates, "%m"))
  nov_mar <- ifelse(mo >= 11L, yr, ifelse(mo <= 3L, yr - 1L, NA_integer_))
  may_sep <- ifelse(mo >= 5L & mo <= 9L, yr, NA_integer_)
  switch(season,
    calendar  = yr,
    july_june = yr - as.integer(mo < 7L),
    summer    = if (lat >= 0) may_sep else nov_mar
  )
}

#' First and last day of each labelled season
#' @noRd
.season_bounds <- function(labels, season, lat = NULL) {
  d <- function(y, md) as.Date(sprintf("%d-%s", as.integer(y), md))
  nov_mar <- list(start = d(labels, "11-01"), end = d(labels + 1L, "03-31"))
  may_sep <- list(start = d(labels, "05-01"), end = d(labels, "09-30"))
  switch(season,
    calendar  = list(start = d(labels, "01-01"), end = d(labels, "12-31")),
    july_june = list(start = d(labels, "07-01"), end = d(labels + 1L, "06-30")),
    summer    = if (lat >= 0) may_sep else nov_mar
  )
}

#' Check that a summer has a latitude to work from
#' @noRd
.validate_season_lat <- function(season, lat) {
  if (season == "summer" &&
      (is.null(lat) || !is.numeric(lat) || length(lat) != 1L || is.na(lat))) {
    cli::cli_abort(c(
      "{.arg lat} is needed when {.code season = \"{season}\"}.",
      "i" = "Its sign picks the hemisphere: May-September or November-March.",
      "i" = "For spells at any time of year, use {.code season = \"calendar\"}."
    ))
  }
  if (!is.null(lat)) validate_lat(lat)
  invisible(TRUE)
}

#' Seasons with more than 15 missing days
#'
#' `sy` is the season year of each day (NA outside the season), `ok` TRUE
#' where the day has a usable value. A day absent from `dates` is missing,
#' so a season the record only partly covers is incomplete. With the rule
#' switched off, only a season with no usable day is.
#' @noRd
.incomplete_seasons <- function(labels, ok, dates, sy, season, lat = NULL) {
  observed <- tabulate(match(sy[ok & !is.na(sy)], labels),
                       nbins = length(labels))
  if (.ignore_missing()) {
    return(observed == 0)
  }
  b <- .season_bounds(labels, season, lat)
  expected <- as.numeric(b$end - b$start) + 1
  expected - observed > .max_missing_days("annual")
}

#' Calendar day on a 365-day calendar
#'
#' 1 to 365, the same date having the same number in every year. 29 February
#' takes the number of 28 February, as in climdex.pcic. Day of year would
#' shift every date after February by one in a leap year.
#' @noRd
.calendar_day <- function(dates) {
  lt <- as.POSIXlt(dates)
  doy <- lt$yday + 1L
  doy - as.integer(.is_leap(lt$year + 1900L) & doy >= 60L)
}

#' Calendar-day percentile thresholds for a daily series
#'
#' Returns a length-365 vector of thresholds, one per calendar day, computed
#' from the supplied reference window pooled across the reference period.
#' Used by the ETCCDI percentile indices (TX10p, TN10p, TX90p, TN90p, CSDI,
#' WSDI). Follows the ETCCDI +/-2-day window convention (a 5-day window
#' centred on each calendar day, wrapped at year boundaries). Index the
#' result with `.calendar_day()`. Does not
#' implement the Zhang et al. (2005) in-base bootstrap; thresholds are
#' applied directly, so values inside the reference period have a small
#' self-inclusion bias.
#'
#' @noRd
.calendar_day_percentile <- function(values, dates, percentile,
                                     ref_start = 1961L, ref_end = 1990L,
                                     window = 5L) {
  if (!is.numeric(percentile) || length(percentile) != 1L ||
      percentile <= 0 || percentile >= 1) {
    cli::cli_abort("{.arg percentile} must be a single number in (0, 1).")
  }
  if (window < 1L || window %% 2L != 1L) {
    cli::cli_abort("{.arg window} must be a positive odd integer.")
  }

  day <- .calendar_day(dates)
  in_ref <- .in_reference(dates, values, ref_start, ref_end)

  # 29 February has no calendar day of its own, so it is left out of the
  # base sample, as in climdex.pcic.
  in_ref <- in_ref & format(dates, "%m-%d") != "02-29"
  ref_values <- values[in_ref]
  ref_day <- day[in_ref]

  half <- (window - 1L) %/% 2L
  thresholds <- rep(NA_real_, 365L)

  for (d in seq_len(365L)) {
    target_days <- ((d - half - 1L):(d + half - 1L)) %% 365L + 1L
    pool <- ref_values[ref_day %in% target_days]
    if (length(pool) > 0L && !all(is.na(pool))) {
      thresholds[d] <- stats::quantile(pool, percentile, na.rm = TRUE,
                                       names = FALSE, type = 8L)
    }
  }
  thresholds
}

#' Mark days that fall inside spans of at least `min_spell` consecutive TRUE
#' values in a logical vector. Used by spell-duration indices (CSDI, WSDI).
#' @noRd
.find_spells <- function(condition, min_spell = 6L) {
  n <- length(condition)
  in_spell <- logical(n)
  i <- 1L
  while (i <= n) {
    if (!is.na(condition[i]) && condition[i]) {
      start <- i
      while (i <= n && !is.na(condition[i]) && condition[i]) {
        i <- i + 1L
      }
      if (i - start >= min_spell) {
        in_spell[start:(i - 1L)] <- TRUE
      }
    } else {
      i <- i + 1L
    }
  }
  in_spell
}
