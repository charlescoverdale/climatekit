# Regression tests for faults found by an audit against independent
# calculations. Expected values come from dates counted by hand, published
# definitions, or a reference package where one is installed. climdex.pcic
# is not on CRAN, so it is looked up by name and its tests skip without it.

audit_dates <- function(from = "1961-01-01", to = "1966-12-31") {
  seq(as.Date(from), as.Date(to), by = "day")
}

audit_climate <- function(dates = audit_dates(), seed = 1) {
  set.seed(seed)
  season <- -cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365.25)
  noise <- 2 * as.numeric(stats::arima.sim(list(ar = 0.75), length(dates)))
  tmax <- round(16 + 10 * season + noise, 1)
  list(
    dates = dates,
    tmax = tmax,
    tmin = round(tmax - 9 - abs(stats::rnorm(length(dates))), 1),
    precip = round(ifelse(stats::runif(length(dates)) < 0.4,
                          stats::rgamma(length(dates), 0.7, scale = 9), 0), 1)
  )
}

climdex <- function(name) getExportedValue("climdex.pcic", name)

climdex_input <- function(x, base = c(1961, 1990), ...) {
  px <- getExportedValue("PCICt", "as.PCICt")(as.character(x$dates),
                                              cal = "gregorian")
  climdex("climdexInput.raw")(x$tmax, x$tmin, x$precip, px, px, px,
                              base.range = base, ...)
}

# Every index that aggregates or looks across days, as a function of the
# rows it is given
audit_indices <- function() {
  ref <- function(f, ...) {
    force(f)
    function(x, v) f(x[[v]], x$dates, ref_start = 1961L, ref_end = 1964L, ...)
  }
  one <- function(f, ...) {
    force(f)
    function(x, v) f(x[[v]], x$dates, ...)
  }
  tmin <- list(frost_days = one(ck_frost_days), tropical = one(ck_tropical_nights),
               tnn = one(ck_tnn, period = "monthly"), tn10p = ref(ck_tn10p),
               csdi = ref(ck_csdi), cwf = ref(ck_cwf), cwm = ref(ck_cwm),
               first_frost = one(ck_first_frost), last_frost = one(ck_last_frost),
               completeness = one(ck_completeness))
  tmax <- list(ice_days = one(ck_ice_days), txx = one(ck_txx),
               tx90p = ref(ck_tx90p), wsdi = ref(ck_wsdi), hwn = ref(ck_hwn),
               hwd = ref(ck_hwd, season = "july_june"),
               warm_spell = one(ck_warm_spell), hdd = one(ck_heating_degree_days),
               growing_season = one(ck_growing_season), winkler = one(ck_winkler))
  precip <- list(cdd = one(ck_dry_days), cwd = one(ck_wet_days),
                 rx5day = one(ck_max_5day_precip, period = "monthly"),
                 sdii = one(ck_precip_intensity), prcptot = one(ck_total_precip),
                 r10mm = one(ck_heavy_precip), r95p = ref(ck_r95p),
                 spi = one(ck_spi, scale = 3))
  fix <- function(fs, v) lapply(fs, function(f) function(x) f(x, v))
  c(fix(tmin, "tmin"), fix(tmax, "tmax"), fix(precip, "precip"), list(
    dtr = function(x) ck_diurnal_range(x$tmin, x$tmax, x$dates),
    ehf = function(x) ck_ehf(x$tmax, x$tmin, x$dates, 1961L, 1964L),
    huglin = function(x) ck_huglin(x$tmin, x$tmax, x$dates, lat = 45),
    branas = function(x) ck_branas(x$precip, x$tmax, x$dates),
    spei = function(x) ck_spei(x$precip, x$precip / 2 + 1, x$dates)
  ))
}

rows <- function(x, i) lapply(x, `[`, i)

# Dates ----------------------------------------------------------------------

test_that("days absent from dates break spells and five-day windows", {
  dates <- audit_dates("1961-01-01", "1964-12-31")
  day <- function(from, n) dates %in% (as.Date(from) + 0:(n - 1))
  keep <- !day("1963-07-05", 3)
  value <- function(f, x) f(x[keep], dates[keep])$value[3]

  # Ten days either side of the gap: 25 June to 4 July, 8 to 17 July
  run <- day("1963-06-25", 10) | day("1963-07-05", 3) | day("1963-07-08", 10)
  expect_equal(value(ck_dry_days, ifelse(run, 0, 5)), 10) # was 20
  expect_equal(value(ck_wet_days, ifelse(run, 5, 0)), 10) # was 20

  # 40 mm on 3, 4, 8 and 9 July: no five days hold more than two of them
  storm <- ifelse(day("1963-07-03", 2) | day("1963-07-08", 2), 40, 0)
  expect_equal(value(ck_max_5day_precip, storm), 80) # was 160

  # Two four-day hot spells three days apart are not a six-day spell
  hot <- ifelse(day("1963-07-01", 4) | day("1963-07-08", 4), 40, 20)
  ref <- function(f, sign = 1) {
    f(sign * hot[keep], dates[keep], ref_start = 1961L, ref_end = 1964L)$value[3]
  }
  expect_equal(ref(ck_wsdi), 0) # was 8
  expect_equal(ref(ck_csdi, -1), 0)
  expect_equal(value(ck_warm_spell, hot), 0)
})

test_that("absent rows and NA rows give the same result in every index", {
  x <- audit_climate()
  set.seed(2)
  gone <- c(sample(2:2000, 40), which(format(x$dates, "%Y") == "1963"))
  gone <- setdiff(gone, c(1, length(x$dates)))
  as_na <- x
  for (v in c("tmax", "tmin", "precip")) as_na[[v]][gone] <- NA
  absent <- rows(x, -gone)
  for (nm in names(audit_indices())) {
    f <- audit_indices()[[nm]]
    expect_identical(f(absent), f(as_na), info = nm)
  }
})

test_that("a year fails when one of its months fails", {
  dates <- audit_dates("1970-01-01", "1971-12-31")
  july <- dates %in% (as.Date("1970-07-01") + 0:14)
  t <- ifelse(july, NA, 30)
  expect_equal(ck_txx(t, dates)$value, c(NA, 30))         # was 30, 30
  expect_equal(ck_summer_days(t, dates)$value, c(NA, 365))
  expect_equal(ck_total_precip(t, dates)$value, c(NA, 30 * 365))
  expect_equal(ck_growing_season(t, dates)$value, c(NA, 365))
  r <- ck_completeness(t, dates)
  expect_equal(r$n_missing, c(15, 0))
  expect_equal(r$complete, c(FALSE, TRUE))
  # Four missing days fail a year if they share a month, not if they do not
  four <- function(i) ck_frost_days(replace(rep(-1, 730), i, NA), dates)$value[1]
  expect_true(is.na(four(182:185)))
  expect_equal(four(c(1, 100, 182, 300)), 361)
})

test_that("missing days give the same NA years as climdex.pcic", {
  skip_if_not_installed("climdex.pcic")
  x <- audit_climate()
  set.seed(3)
  for (v in c("tmax", "tmin", "precip")) {
    x[[v]][sample(length(x$dates), 60)] <- NA
  }
  ci <- climdex_input(x, base = c(1961, 1964))
  same <- function(ck, name, ...) {
    expect_equal(ck$value, as.numeric(climdex(name)(ci, ...)), info = name)
  }
  same(ck_txx(x$tmax, x$dates), "climdex.txx", "annual")
  same(ck_tnn(x$tmin, x$dates, "monthly"), "climdex.tnn", "monthly")
  same(ck_frost_days(x$tmin, x$dates), "climdex.fd")
  same(ck_total_precip(x$precip, x$dates), "climdex.prcptot")
  same(ck_growing_season((x$tmin + x$tmax) / 2, x$dates), "climdex.gsl")
})

test_that("a missing date is an error that says where", {
  x <- audit_climate()
  x$dates[c(100, 250)] <- NA
  for (nm in names(audit_indices())) {
    expect_error(audit_indices()[[nm]](x), "missing values: 2 found", info = nm)
  }
  expect_error(ck_frost_days(x$tmin, x$dates), "100, 250")
  expect_error(ck_pet(x$tmin, x$tmax, 45, x$dates), "missing values")
  expect_error(ck_pet_pm(x$tmin, x$tmax, 45, x$dates), "missing values")
})

test_that("row order does not change any index, and results are in date order", {
  x <- audit_climate()
  n <- length(x$dates)
  set.seed(4)
  shuffled <- rows(x, sample(n))
  newest_first <- rows(x, n:1)
  for (nm in names(audit_indices())) {
    f <- audit_indices()[[nm]]
    sorted <- f(x)
    expect_identical(f(shuffled), sorted, info = nm)
    expect_identical(f(newest_first), sorted, info = nm)
    expect_false(is.unsorted(sorted$period), info = nm)
  }
  # Frosts on 3 April and 20 October, supplied newest first
  dates <- audit_dates("1990-01-01", "1990-12-31")
  t <- ifelse(dates %in% as.Date(c("1990-01-20", "1990-04-03", "1990-10-20",
                                   "1990-12-20")), -1, 6)
  expect_equal(ck_last_frost(rev(t), rev(dates))$date, as.Date("1990-04-03"))
  expect_equal(ck_first_frost(rev(t), rev(dates))$date, as.Date("1990-10-20"))
})

test_that("evapotranspiration comes back in the caller's row order", {
  x <- rows(audit_climate(), c(200, 10, 90, 10))
  each <- function(f) {
    vapply(1:4, function(i) f(x$tmin[i], x$tmax[i], 45, x$dates[i])$value,
           numeric(1))
  }
  for (f in list(ck_pet, ck_pet_pm)) {
    r <- f(x$tmin, x$tmax, 45, x$dates)
    expect_equal(r$date, x$dates)
    expect_equal(r$value, each(f))
  }
})

test_that("a duplicated date is an error that names the date", {
  x <- audit_climate()
  twice <- rows(x, c(seq_along(x$dates), 60:61))
  for (nm in names(audit_indices())) {
    expect_error(audit_indices()[[nm]](twice), "1961-03-01, 1961-03-02",
                 info = nm)
  }
  expect_error(ck_frost_days(numeric(0), as.Date(character(0))), "empty")
})

# Spells and windows that cross a period end ---------------------------------

test_that("Rx5day counts the five days ending in the period", {
  dates <- audit_dates("2001-01-01", "2004-12-31")
  storm <- function(from, mm) ifelse(dates %in% (as.Date(from) + 0:4), mm, 0)
  # 250 mm from 28 June to 2 July and 400 mm from 29 December to 2 January
  p <- storm("2002-06-28", 50) + storm("2003-12-29", 80)
  expect_equal(ck_max_5day_precip(p, dates)$value, c(0, 250, 240, 400)) # was 160
  m <- ck_max_5day_precip(p, dates, "monthly")
  at <- function(x) m$value[m$period == as.Date(x)]
  expect_equal(at("2002-06-01"), 150)
  expect_equal(at("2002-07-01"), 250) # was 100
  expect_equal(at("2004-01-01"), 400) # was 160

  # RR(k) = sum of days k-4 to k, by stats::filter
  x <- audit_climate()
  five <- as.numeric(stats::filter(x$precip, rep(1, 5), sides = 1))
  by_month <- tapply(five, format(x$dates, "%Y-%m"), max, na.rm = TRUE)
  expect_equal(ck_max_5day_precip(x$precip, x$dates, "monthly")$value,
               as.numeric(by_month))
})

test_that("dry and wet spells keep their length across 31 December", {
  dates <- audit_dates("2001-01-01", "2004-12-31")
  month <- as.integer(format(dates, "%m"))
  # Rain from June to September only: dry from 1 October to 31 May
  p <- ifelse(month %in% 6:9, 10, 0)
  oct_to_may <- as.integer(diff(as.Date(c("2001-10-01", "2002-06-01"))))
  expect_equal(oct_to_may, 243)
  expect_equal(ck_dry_days(p, dates)$value, c(151, 243, 243, 244)) # was 151
  expect_equal(ck_dry_days(p, dates, span_years = FALSE)$value,
               c(151, 151, 151, 152))
  # Rain from November to March only
  w <- ifelse(month %in% c(11, 12, 1:3), 5, 0)
  expect_equal(ck_wet_days(w, dates)$value, c(90, 151, 151, 152)) # was 90
  expect_equal(ck_wet_days(w, dates, span_years = FALSE)$value,
               c(90, 90, 90, 91))
  # Months are always counted on their own
  expect_equal(ck_dry_days(p, dates, period = "monthly")$value[1:6],
               c(31, 28, 31, 30, 31, 0))
  expect_error(ck_dry_days(p, dates, span_years = NA), "span_years")
})

test_that("a spell counts in the year it ends, or on the last day of the record", {
  dates <- audit_dates("2001-01-01", "2004-12-31")
  dry_from <- function(from, to) {
    ifelse(dates >= as.Date(from) & dates <= as.Date(to), 0, 5)
  }
  # Dry from 1 July 2001 to 31 March 2003: no spell ends in 2002
  p <- dry_from("2001-07-01", "2003-03-31")
  expect_equal(ck_dry_days(p, dates)$value, c(0, NA, 184 + 365 + 90, 0))
  expect_equal(ck_dry_days(p, dates, span_years = FALSE)$value,
               c(184, 365, 90, 0))
  # Still dry when the record stops
  p <- dry_from("2003-12-01", "2004-12-31")
  expect_equal(ck_dry_days(p, dates)$value, c(0, 0, 0, 31 + 366))
})

test_that("spells and five-day totals match climdex.pcic", {
  skip_if_not_installed("climdex.pcic")
  x <- audit_climate()
  x$precip[x$dates >= as.Date("1962-11-20") & x$dates <= as.Date("1964-02-10")] <- 0
  ci <- climdex_input(x, base = c(1961, 1964))
  for (span in c(TRUE, FALSE)) {
    expect_equal(ck_dry_days(x$precip, x$dates, span_years = span)$value,
                 as.numeric(climdex("climdex.cdd")(ci, span)))
    expect_equal(ck_wet_days(x$precip, x$dates, span_years = span)$value,
                 as.numeric(climdex("climdex.cwd")(ci, span)))
  }
  for (freq in c("annual", "monthly")) {
    expect_equal(
      ck_max_5day_precip(x$precip, x$dates, freq)$value,
      as.numeric(climdex("climdex.rx5day")(ci, freq, center.mean.on.last.day = TRUE))
    )
  }
})

# Calendar-day thresholds ----------------------------------------------------

# Thresholds worked out by month and day. `x` holds the values and `md` the
# "mm-dd" labels of the base sample; the window wraps from 31 December to
# 1 January.
by_calendar_day <- function(x, md, p) {
  keys <- format(audit_dates("2001-01-01", "2001-12-31"), "%m-%d")
  day <- match(md, keys) # NA for 29 February, which is left out
  thr <- vapply(seq_along(keys), function(k) {
    near <- c(361:365, 1:365, 1:5)[k + 5 + (-2:2)]
    stats::quantile(x[day %in% near], p, type = 8, names = FALSE, na.rm = TRUE)
  }, numeric(1))
  stats::setNames(c(thr, thr[59]), c(keys, "02-29"))
}

test_that("percentile thresholds follow the calendar date in leap years", {
  x <- audit_climate(audit_dates("1961-01-01", "1972-12-31"))
  md <- format(x$dates, "%m-%d")
  base <- x$dates <= as.Date("1966-12-31")
  for (hot in c(TRUE, FALSE)) {
    v <- if (hot) x$tmax else x$tmin
    thr <- by_calendar_day(v[base], md[base], if (hot) 0.9 else 0.1)[md]
    beyond <- if (hot) v > thr else v < thr
    ck <- if (hot) ck_tx90p else ck_tn10p
    r <- ck(v, x$dates, ref_start = 1961L, ref_end = 1966L, period = "monthly")
    expect_equal(r$value,
                 100 * as.numeric(tapply(beyond, format(x$dates, "%Y-%m"), mean)))
    spells <- rle(as.vector(beyond))
    in_spell <- rep(spells$values & spells$lengths >= 6, spells$lengths)
    ck <- if (hot) ck_wsdi else ck_csdi
    expect_equal(ck(v, x$dates, ref_start = 1961L, ref_end = 1966L)$value,
                 as.numeric(tapply(in_spell, format(x$dates, "%Y"), sum)))
  }
  # The heatwave family uses the same thresholds: days in heatwaves over the
  # whole record, so that the season they belong to does not matter
  thr <- by_calendar_day(x$tmax[base], md[base], 0.9)[md]
  spells <- rle(as.vector(x$tmax > thr))
  r <- ck_hwf(x$tmax, x$dates, ref_start = 1961L, ref_end = 1966L)
  expect_equal(sum(r$value),
               sum(spells$lengths[spells$values & spells$lengths >= 3]))
})

test_that("the bootstrap uses calendar-day thresholds too", {
  x <- audit_climate(audit_dates("1961-01-01", "1965-12-31"))
  md <- format(x$dates, "%m-%d")
  year <- as.integer(format(x$dates, "%Y"))
  # Zhang et al. (2005): leave the year out, repeat each other year in turn,
  # and average the exceedances
  share <- numeric(length(x$dates))
  for (y in 1961:1964) {
    others <- setdiff(1961:1964, y)
    for (w in others) {
      pool <- c(which(year %in% others), which(year == w))
      thr <- by_calendar_day(x$tmax[pool], md[pool], 0.9)[md]
      share <- share + (year == y) * (x$tmax > thr) / 3
    }
  }
  base <- year <= 1964
  thr <- by_calendar_day(x$tmax[base], md[base], 0.9)[md]
  share[!base] <- (x$tmax > thr)[!base]
  r <- ck_tx90p(x$tmax, x$dates, ref_start = 1961L, ref_end = 1964L,
                period = "monthly", bootstrap = TRUE)
  expect_equal(r$value,
               100 * as.numeric(tapply(share, format(x$dates, "%Y-%m"), mean)))
})

test_that("percentile indices match climdex.pcic", {
  skip_if_not_installed("climdex.pcic")
  x <- audit_climate(audit_dates("1961-01-01", "1968-12-31"))
  # Data to one decimal can equal a threshold exactly, and climdex.pcic's
  # quantiles are then off in the last binary digit. Break the ties.
  x$tmax <- x$tmax + stats::runif(length(x$tmax), 0, 0.01)
  x$tmin <- x$tmin - stats::runif(length(x$tmin), 0, 0.01)
  ci <- climdex_input(x, base = c(1961, 1965))
  same <- function(ck, v, name, ...) {
    expect_equal(ck(x[[v]], x$dates, ref_start = 1961L, ref_end = 1965L, ...)$value,
                 as.numeric(climdex(name)(ci)), info = name)
  }
  same(ck_tx90p, "tmax", "climdex.tx90p", bootstrap = TRUE, period = "monthly")
  same(ck_tx10p, "tmax", "climdex.tx10p", bootstrap = TRUE, period = "monthly")
  same(ck_tn90p, "tmin", "climdex.tn90p", bootstrap = TRUE, period = "monthly")
  same(ck_tn10p, "tmin", "climdex.tn10p", bootstrap = TRUE, period = "monthly")
  expect_equal(ck_wsdi(x$tmax, x$dates, 1961L, 1965L)$value,
               as.numeric(climdex("climdex.wsdi")(ci, spells.can.span.years = TRUE)))
})
