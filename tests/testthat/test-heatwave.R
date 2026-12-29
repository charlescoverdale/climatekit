# ET-SCI heatwave / cold-wave family tests.
# Reference period 1961-1961 (one year) keeps thresholds out of the
# analysis years so injected events show up cleanly.

make_tmax_two_years <- function(seed = 31) {
  set.seed(seed)
  dates <- seq(as.Date("1961-01-01"), as.Date("1962-12-31"), by = "day")
  tmax <- 15 + 10 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
          rnorm(length(dates))
  list(dates = dates, tmax = tmax)
}

make_tmin_two_years <- function(seed = 32) {
  set.seed(seed)
  dates <- seq(as.Date("1961-01-01"), as.Date("1962-12-31"), by = "day")
  tmin <- 5 + 8 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
          rnorm(length(dates))
  list(dates = dates, tmin = tmin)
}

# A flat series with chosen days changed, so every event is known
flat_series <- function(level = 20, from = "1961-01-01", to = "2002-12-31") {
  dates <- seq(as.Date(from), as.Date(to), by = "day")
  list(dates = dates, x = rep(level, length(dates)))
}

inject <- function(d, from, to, value) {
  d$x[d$dates >= as.Date(from) & d$dates <= as.Date(to)] <- value
  d
}

row_of <- function(res, period) res$value[res$period == as.Date(period)]

# Heatwave family ------------------------------------------------------------

test_that("heatwave family functions return sane structure and units", {
  d <- make_tmax_two_years()
  for (fn in c("ck_hwn", "ck_hwf", "ck_hwd", "ck_hwm", "ck_hwa")) {
    result <- do.call(fn, list(d$tmax, d$dates,
                               ref_start = 1961L, ref_end = 1961L, lat = 51))
    expect_s3_class(result, "data.frame")
    expect_true(all(c("period", "value", "index", "unit") %in% names(result)),
                label = fn)
  }
})

test_that("ck_hwn detects injected 7-day heatwave in 1962", {
  d <- make_tmax_two_years(seed = 41)
  hot <- which(d$dates >= as.Date("1962-07-15") & d$dates <= as.Date("1962-07-21"))
  d$tmax[hot] <- d$tmax[hot] + 25  # well above any reasonable threshold
  result <- ck_hwn(d$tmax, d$dates, ref_start = 1961L, ref_end = 1961L, lat = 51)
  yr_1962 <- result$value[format(result$period, "%Y") == "1962"]
  expect_gte(yr_1962, 1L)
})

test_that("HWF >= HWD >= 0 (frequency dominates duration)", {
  d <- make_tmax_two_years(seed = 42)
  hot <- which(d$dates >= as.Date("1962-07-15") & d$dates <= as.Date("1962-07-21"))
  d$tmax[hot] <- d$tmax[hot] + 25
  hwf <- ck_hwf(d$tmax, d$dates, ref_start = 1961L, ref_end = 1961L, lat = 51)
  hwd <- ck_hwd(d$tmax, d$dates, ref_start = 1961L, ref_end = 1961L, lat = 51)
  expect_true(all(hwf$value >= hwd$value, na.rm = TRUE))
  # No heatwave has no length: NA, not 0
  expect_equal(is.na(hwd$value), hwf$value == 0)
  expect_gte(hwd$value[2], 7)
})

test_that("HWA >= HWM (peak >= mean)", {
  d <- make_tmax_two_years(seed = 43)
  hot <- which(d$dates >= as.Date("1962-07-15") & d$dates <= as.Date("1962-07-21"))
  d$tmax[hot] <- d$tmax[hot] + 25
  hwm <- ck_hwm(d$tmax, d$dates, ref_start = 1961L, ref_end = 1961L, lat = 51)
  hwa <- ck_hwa(d$tmax, d$dates, ref_start = 1961L, ref_end = 1961L, lat = 51)
  yr <- format(hwm$period, "%Y") == "1962"
  expect_true(hwa$value[yr] >= hwm$value[yr])
})

test_that("HWM and HWA return NA for years with no heatwaves", {
  d <- make_tmax_two_years(seed = 44)
  # No injection: noisy data shouldn't reliably produce 3-day spells in 1962
  hwm <- ck_hwm(d$tmax, d$dates, ref_start = 1961L, ref_end = 1961L, lat = 51)
  hwa <- ck_hwa(d$tmax, d$dates, ref_start = 1961L, ref_end = 1961L, lat = 51)
  # Where HWN is 0, HWM/HWA should be NA
  hwn <- ck_hwn(d$tmax, d$dates, ref_start = 1961L, ref_end = 1961L, lat = 51)
  zero_years <- hwn$value == 0
  if (any(zero_years)) {
    expect_true(all(is.na(hwm$value[zero_years])))
    expect_true(all(is.na(hwa$value[zero_years])))
  }
  # The user guide: "If there are no heatwaves ... HWN and HWF = 0. All other
  # aspects = NA"
  f <- flat_series()
  expect_equal(row_of(ck_hwf(f$x, f$dates, lat = 51), "1970-05-01"), 0)
  expect_equal(row_of(ck_hwd(f$x, f$dates, lat = 51), "1970-05-01"), NA_real_)
})

# Cold-wave family -----------------------------------------------------------

test_that("cold-wave family functions return sane structure", {
  d <- make_tmin_two_years()
  for (fn in c("ck_cwn", "ck_cwf", "ck_cwd", "ck_cwm", "ck_cwa")) {
    result <- do.call(fn, list(d$tmin, d$dates,
                               ref_start = 1961L, ref_end = 1961L, lat = 51))
    expect_s3_class(result, "data.frame")
  }
})

test_that("ck_cwn detects injected cold spell", {
  d <- make_tmin_two_years(seed = 51)
  cold <- which(d$dates >= as.Date("1962-02-01") & d$dates <= as.Date("1962-02-07"))
  d$tmin[cold] <- d$tmin[cold] - 25
  result <- ck_cwn(d$tmin, d$dates, ref_start = 1961L, ref_end = 1961L, lat = 51)
  # February 1962 is in the winter that starts in November 1961
  expect_gte(result$value[result$period == as.Date("1961-11-01")], 1L)
})

test_that("cold-wave excess is positive (threshold - tmin)", {
  d <- make_tmin_two_years(seed = 52)
  cold <- which(d$dates >= as.Date("1962-02-01") & d$dates <= as.Date("1962-02-07"))
  d$tmin[cold] <- d$tmin[cold] - 25
  cwm <- ck_cwm(d$tmin, d$dates, ref_start = 1961L, ref_end = 1961L, lat = 51,
                mode = "excess")
  cwa <- ck_cwa(d$tmin, d$dates, ref_start = 1961L, ref_end = 1961L, lat = 51,
                mode = "excess")
  yr <- format(cwm$period, "%Y") == "1961"
  expect_true(cwm$value[yr] > 0)
  expect_true(cwa$value[yr] >= cwm$value[yr])
})

# Argument validation --------------------------------------------------------

test_that("heatwave / cold-wave functions reject mismatched lengths", {
  expect_error(ck_hwn(c(1, 2), as.Date("1961-01-01")), "same length")
  expect_error(ck_cwa(c(1, 2), as.Date("1961-01-01")), "same length")
})

test_that("heatwave / cold-wave functions error on missing reference data", {
  dates <- seq(as.Date("2000-01-01"), as.Date("2000-12-31"), by = "day")
  tmax <- rnorm(length(dates), 15, 5)
  tmin <- rnorm(length(dates), 5, 5)
  expect_error(ck_hwn(tmax, dates, ref_start = 1961L, ref_end = 1990L, lat = 51),
               "reference period")
  expect_error(ck_cwn(tmin, dates, ref_start = 1961L, ref_end = 1990L, lat = 51),
               "reference period")
})

# Excess vs absolute mode (Phase B) ------------------------------------------

test_that("ck_hwm / ck_hwa absolute mode returns raw Tmax", {
  d <- make_tmax_two_years(seed = 61)
  hot <- which(d$dates >= as.Date("1962-07-15") & d$dates <= as.Date("1962-07-21"))
  d$tmax[hot] <- d$tmax[hot] + 25  # injected heatwave
  hwm_ex  <- ck_hwm(d$tmax, d$dates, ref_start = 1961L, ref_end = 1961L,
                    lat = 51, mode = "excess")
  hwm_abs <- ck_hwm(d$tmax, d$dates, ref_start = 1961L, ref_end = 1961L,
                    lat = 51, mode = "absolute")
  hwa_ex  <- ck_hwa(d$tmax, d$dates, ref_start = 1961L, ref_end = 1961L,
                    lat = 51, mode = "excess")
  hwa_abs <- ck_hwa(d$tmax, d$dates, ref_start = 1961L, ref_end = 1961L,
                    lat = 51, mode = "absolute")
  yr <- format(hwm_ex$period, "%Y") == "1962"
  # Absolute Tmax must be larger than the excess (absolute = excess + threshold).
  expect_gt(hwm_abs$value[yr], hwm_ex$value[yr])
  expect_gt(hwa_abs$value[yr], hwa_ex$value[yr])
})

test_that("ck_cwm / ck_cwa absolute mode returns raw Tmin", {
  d <- make_tmin_two_years(seed = 62)
  cold <- which(d$dates >= as.Date("1962-02-01") & d$dates <= as.Date("1962-02-07"))
  d$tmin[cold] <- d$tmin[cold] - 25
  cwm_ex  <- ck_cwm(d$tmin, d$dates, ref_start = 1961L, ref_end = 1961L,
                    lat = 51, mode = "excess")
  cwm_abs <- ck_cwm(d$tmin, d$dates, ref_start = 1961L, ref_end = 1961L,
                    lat = 51, mode = "absolute")
  cwa_ex  <- ck_cwa(d$tmin, d$dates, ref_start = 1961L, ref_end = 1961L,
                    lat = 51, mode = "excess")
  cwa_abs <- ck_cwa(d$tmin, d$dates, ref_start = 1961L, ref_end = 1961L,
                    lat = 51, mode = "absolute")
  yr <- format(cwm_ex$period, "%Y") == "1961" # the winter of 1961-62
  # excess is positive; absolute Tmin during deep cold should be negative or much lower
  expect_lt(cwm_abs$value[yr], cwm_ex$value[yr])
  expect_lt(cwa_abs$value[yr], cwa_ex$value[yr])
})

test_that("invalid mode is rejected", {
  d <- make_tmax_two_years(seed = 63)
  expect_error(
    ck_hwm(d$tmax, d$dates, ref_start = 1961L, ref_end = 1961L, lat = 51,
           mode = "bogus"),
    "should be one of"
  )
})

# Seasons and spells across season boundaries (0.3.0) -----------------------

test_that("by calendar year, an event is in the year in which it starts", {
  d <- inject(flat_series(), "1975-12-29", "1976-01-03", 30)
  cal <- function(f) f(d$x, d$dates, season = "calendar")
  expect_equal(row_of(cal(ck_hwn), "1975-01-01"), 1)
  expect_equal(row_of(cal(ck_hwn), "1976-01-01"), 0)
  expect_equal(row_of(cal(ck_hwd), "1975-01-01"), 6)
  expect_equal(row_of(cal(ck_hwf), "1975-01-01"), 6)
  expect_equal(row_of(cal(ck_hwm), "1975-01-01"), 30)
})

test_that("a mild spell in winter is not a heatwave", {
  # New York, 3 to 6 January 1990: maxima of 11.7, 10.6, 9.4 and 7.2 C were
  # one ET-SCI heatwave by default
  d <- flat_series()
  d$x <- 17 - 12 * cos(2 * pi * (as.integer(format(d$dates, "%j")) - 25) / 365)
  d <- inject(d, "1990-01-03", "1990-01-05", c(11.7, 10.6, 9.4))
  d <- inject(d, "1990-07-10", "1990-07-12", 36)
  r <- ck_hwn(d$x, d$dates, lat = 40.8)
  expect_true(all(format(r$period, "%m-%d") == "05-01"))
  expect_equal(sum(r$value), 1)
  expect_equal(row_of(r, "1990-05-01"), 1)
  expect_equal(row_of(ck_hwm(d$x, d$dates, lat = 40.8), "1990-05-01"), 36)
  expect_equal(row_of(ck_hwa(d$x, d$dates, lat = 40.8), "1990-05-01"), 36)
  # On request, both count as warm spells
  r <- ck_hwn(d$x, d$dates, season = "calendar")
  expect_equal(row_of(r, "1990-01-01"), 2)
})

test_that("a summer has the days climpact gives it", {
  # An event that starts before the season counts, from the season's first day
  d <- inject(flat_series(), "1975-04-25", "1975-05-02", 30)
  expect_equal(row_of(ck_hwn(d$x, d$dates, lat = 51), "1975-05-01"), 1)
  expect_equal(row_of(ck_hwf(d$x, d$dates, lat = 51), "1975-05-01"), 2)
  # One that outlasts the season keeps 14 days after 30 September
  d <- inject(flat_series(), "1975-09-29", "1975-10-31", 30)
  expect_equal(row_of(ck_hwd(d$x, d$dates, lat = 51), "1975-05-01"), 16)
  # One that starts after it does not count
  d <- inject(flat_series(), "1975-10-01", "1975-10-10", 30)
  expect_equal(row_of(ck_hwn(d$x, d$dates, lat = 51), "1975-05-01"), 0)
})

test_that("july_june seasons start on 1 July", {
  d <- inject(flat_series(), "1975-12-29", "1976-01-03", 30)
  r <- ck_hwd(d$x, d$dates, season = "july_june")
  expect_true(all(format(r$period, "%m-%d") == "07-01"))
  expect_equal(row_of(r, "1975-07-01"), 6)
  expect_true(is.na(row_of(r, "1960-07-01"))) # only half covered
})

test_that("southern extended summer runs November to March", {
  d <- inject(flat_series(), "1975-12-29", "1976-01-03", 30)
  d <- inject(d, "1980-06-10", "1980-06-20", 30) # southern winter: excluded
  r <- ck_hwn(d$x, d$dates, lat = -34)
  expect_true(all(format(r$period, "%m-%d") == "11-01"))
  expect_equal(row_of(r, "1975-11-01"), 1)
  expect_equal(sum(r$value, na.rm = TRUE), 1)
  expect_true(is.na(row_of(r, "1960-11-01"))) # Nov 1960 is before the record
  expect_true(is.na(row_of(r, "2002-11-01"))) # Mar 2003 is after it

  # the northern extended summer is May to September: the June spell
  # counts and the December one does not
  n <- ck_hwd(d$x, d$dates, lat = 51)
  expect_true(all(format(n$period, "%m-%d") == "05-01"))
  expect_equal(row_of(n, "1980-05-01"), 11)
  expect_equal(sum(n$value, na.rm = TRUE), 11)
})

test_that("summer and winter seasons need a latitude", {
  d <- flat_series()
  for (f in list(ck_hwn, ck_hwf, ck_hwd, ck_hwm, ck_hwa,
                 ck_cwn, ck_cwf, ck_cwd, ck_cwm, ck_cwa)) {
    expect_error(f(d$x, d$dates), "calendar") # says how to do without
  }
  expect_error(ck_hwn(d$x, d$dates, season = "winter"), "should be one of")
})

test_that("a gap in the dates breaks a heatwave", {
  d <- inject(flat_series(), "1975-12-29", "1976-01-03", 30)
  keep <- d$dates != as.Date("1976-01-01")
  r <- ck_hwd(d$x[keep], d$dates[keep], season = "calendar")
  expect_equal(row_of(r, "1975-01-01"), 3) # 29-31 Dec; 2-3 Jan is too short
  expect_equal(row_of(r, "1976-01-01"), NA_real_)
  expect_error(ck_hwn(c(d$x, 20), c(d$dates, d$dates[1]), lat = 51),
               "duplicated")
})

test_that("a season with more than 15 missing days is NA", {
  d <- inject(flat_series(), "1975-12-29", "1976-01-03", 30)
  d$x[d$dates >= as.Date("1985-12-01") & d$dates <= as.Date("1985-12-16")] <- NA
  r <- ck_hwn(d$x, d$dates, lat = -34)
  expect_true(is.na(row_of(r, "1985-11-01")))
  expect_equal(row_of(r, "1984-11-01"), 0)
  expect_true(is.na(row_of(ck_hwn(d$x, d$dates, season = "calendar"),
                           "1985-01-01")))
})

test_that("northern winter cold waves are not split at New Year", {
  d <- inject(flat_series(5), "2000-12-30", "2001-01-04", -10)
  cal <- ck_cwn(d$x, d$dates, season = "calendar")
  expect_equal(row_of(cal, "2000-01-01"), 1)
  expect_equal(row_of(cal, "2001-01-01"), 0)
  w <- ck_cwd(d$x, d$dates, lat = 51)
  expect_true(all(format(w$period, "%m-%d") == "11-01"))
  expect_equal(row_of(w, "2000-11-01"), 6)
  expect_equal(row_of(ck_cwa(d$x, d$dates, lat = 51), "2000-11-01"), -10)
})

test_that("spell indices are NA, not 0, when the reference period has no data", {
  x <- fake_climate()
  before <- x$dates < as.Date("1965-01-01")
  x$tmax[before] <- NA
  x$tmin[before] <- NA
  at <- function(f) function(...) f(..., lat = 51)
  hot <- list(ck_wsdi, at(ck_hwn), at(ck_hwf), at(ck_hwd))
  cold <- list(ck_csdi, at(ck_cwn), at(ck_cwf), at(ck_cwd))
  for (f in hot) {
    expect_true(all(is.na(f(x$tmax, x$dates, 1961L, 1964L)$value))) # was 0
  }
  for (f in cold) {
    expect_true(all(is.na(f(x$tmin, x$dates, 1961L, 1964L)$value)))
  }
})
