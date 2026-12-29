# The ETCCDI completeness rule: a month with more than 3 missing days, or a
# year with more than 15, is NA. A missing day is NA or absent from dates.

full_year <- function(yr = 2021) {
  seq(as.Date(sprintf("%d-01-01", yr)), as.Date(sprintf("%d-12-31", yr)),
      by = "day")
}

test_that("ck_completeness counts missing and absent days", {
  dates <- seq(as.Date("2020-01-01"), as.Date("2021-12-31"), by = "day")
  x <- rep(1, length(dates))
  x[1:16] <- NA
  r <- ck_completeness(x, dates)
  expect_equal(r$period, as.Date(c("2020-01-01", "2021-01-01")))
  expect_equal(r$n_days, c(366, 365))
  expect_equal(r$n_missing, c(16, 0))
  expect_equal(r$complete, c(FALSE, TRUE))

  keep <- dates != as.Date("2021-03-01")
  m <- ck_completeness(x[keep], dates[keep], period = "monthly")
  expect_equal(m$n_missing[m$period == as.Date("2021-03-01")], 1)
  expect_equal(m$n_missing[m$period == as.Date("2020-01-01")], 16)
  expect_true(all(m$n_days[m$period == as.Date("2020-02-01")] == 29))
})

test_that("an all-missing year is NA, not zero, across index families", {
  dates <- seq(as.Date("2020-01-01"), as.Date("2021-12-31"), by = "day")
  t <- rep(-1, length(dates))
  t[format(dates, "%Y") == "2021"] <- NA
  expect_true(is.na(ck_frost_days(t, dates)$value[2]))
  expect_true(is.na(ck_txx(t, dates)$value[2]))
  expect_true(is.na(ck_heating_degree_days(t, dates)$value[2]))
  p <- rep(2, length(dates))
  p[format(dates, "%Y") == "2021"] <- NA
  expect_true(is.na(ck_dry_days(p, dates)$value[2]))
  expect_true(is.na(ck_wet_days(p, dates)$value[2]))
  expect_true(is.na(ck_heavy_precip(p, dates)$value[2]))
  expect_true(is.na(ck_max_5day_precip(p, dates)$value[2]))
  expect_true(is.na(ck_precip_intensity(p, dates)$value[2]))
  expect_equal(ck_frost_days(t, dates)$value[1], 366)
})

test_that("15 missing days a year pass, 16 do not; 3 a month pass, 4 do not", {
  # Three a month for five months: 15 in one month would fail that month,
  # and a year fails if any of its months does
  dates <- full_year()
  t <- rep(-1, length(dates))
  day <- as.integer(format(dates, "%d"))
  mon <- as.integer(format(dates, "%m"))
  t[day <= 3 & mon <= 5] <- NA
  expect_equal(ck_frost_days(t, dates)$value, 350)
  t[day == 1 & mon == 6] <- NA
  expect_true(is.na(ck_frost_days(t, dates)$value))

  t <- rep(-1, length(dates))
  t[32:34] <- NA
  m <- ck_frost_days(t, dates, period = "monthly")
  expect_equal(m$value[2], 25)
  t[35] <- NA
  m <- ck_frost_days(t, dates, period = "monthly")
  expect_true(is.na(m$value[2]))
  expect_equal(m$value[c(1, 3)], c(31, 31))
})

test_that("partial first and last years are NA", {
  dates <- seq(as.Date("2020-07-01"), as.Date("2022-06-30"), by = "day")
  r <- ck_txx(rep(30, length(dates)), dates)
  expect_equal(r$value, c(NA, 30, NA))
})

test_that("spell indices see missing days even though spells drop them", {
  set.seed(1)
  dates <- seq(as.Date("1961-01-01"), as.Date("1992-12-31"), by = "day")
  doy <- as.integer(format(dates, "%j"))
  tmax <- 20 + 8 * sin(2 * pi * doy / 365) + rnorm(length(dates))
  tmax[format(dates, "%Y") == "1992"][1:20] <- NA
  expect_true(is.na(utils::tail(ck_wsdi(tmax, dates)$value, 1)))
  expect_true(is.na(utils::tail(ck_csdi(tmax, dates)$value, 1)))
  expect_true(is.na(utils::tail(ck_warm_spell(tmax, dates)$value, 1)))
  expect_true(is.na(utils::tail(ck_tx90p(tmax, dates)$value, 1)))
  expect_false(anyNA(ck_wsdi(tmax, dates)$value[-32]))
})

test_that("Rx5day skips windows with a missing day", {
  dates <- full_year()
  p <- rep(1, length(dates))
  p[100:104] <- c(50, 50, NA, 50, 50)
  withr::local_options(climatekit.missing = "climdex")
  # Windows 98-102 to 102-106 include the gap and are skipped; with the gap
  # read as 0 mm, days 100-104 would give 200. The best complete window is
  # 97-101 (or 103-107): 1 + 1 + 1 + 50 + 50.
  expect_equal(ck_max_5day_precip(p, dates)$value, 103)
})

test_that("seasonal agroclimatic indices need every season month complete", {
  dates <- seq(as.Date("2020-01-01"), as.Date("2021-12-31"), by = "day")
  doy <- as.integer(format(dates, "%j"))
  tmax <- 25 + 8 * sin(2 * pi * (doy - 100) / 365)
  tmin <- tmax - 10
  base <- ck_huglin(tmin, tmax, dates, lat = 45)$value
  expect_false(anyNA(base))

  tmin[format(dates, "%Y-%m") == "2021-07"][1:4] <- NA
  h <- ck_huglin(tmin, tmax, dates, lat = 45)$value
  expect_equal(h[1], base[1])
  expect_true(is.na(h[2]))

  tavg <- (tmin + tmax) / 2
  expect_true(is.na(ck_winkler(tavg, dates)$value[2]))
  expect_true(is.na(ck_branas(rep(2, length(dates)), tavg, dates)$value[2]))

  # a Southern Hemisphere season running past the end of the record is NA
  sh <- ck_huglin(tmax - 10, tmax, dates, lat = -35)
  expect_true(is.na(sh$value[sh$period == as.Date("2021-01-01")]))
})

test_that("frost dates are NA in an incomplete year", {
  dates <- seq(as.Date("2020-01-01"), as.Date("2021-12-31"), by = "day")
  doy <- as.integer(format(dates, "%j"))
  tmin <- 5 - 10 * cos(2 * pi * doy / 366)
  tmin[format(dates, "%Y") == "2021"][200:230] <- NA
  ff <- ck_first_frost(tmin, dates)
  expect_false(is.na(ff$value[1]))
  expect_true(is.na(ff$value[2]))
  expect_true(is.na(ck_last_frost(tmin, dates)$value[2]))
})

test_that("options(climatekit.missing = 'ignore') restores the old behaviour", {
  dates <- full_year()
  t <- rep(-1, length(dates))
  t[1:100] <- NA
  expect_true(is.na(ck_frost_days(t, dates)$value))
  withr::with_options(list(climatekit.missing = "ignore"), {
    expect_equal(ck_frost_days(t, dates)$value, 265)
  })
  withr::with_options(list(climatekit.missing = "sometimes"), {
    expect_error(ck_frost_days(t, dates), "climatekit.missing")
  })
})

test_that("complete records are unchanged by the rule", {
  set.seed(2)
  dates <- seq(as.Date("2001-01-01"), as.Date("2004-12-31"), by = "day")
  t <- rnorm(length(dates), 5, 8)
  p <- rgamma(length(dates), shape = 0.5, rate = 0.2)
  for (f in list(
    function() ck_frost_days(t, dates),
    function() ck_txx(t, dates, period = "monthly"),
    function() ck_dry_days(p, dates),
    function() ck_max_5day_precip(p, dates),
    function() ck_precip_intensity(p, dates)
  )) {
    strict <- f()
    loose <- withr::with_options(list(climatekit.missing = "ignore"), f())
    expect_equal(strict, loose)
  }
})

test_that("days absent from dates break spells and five-day windows", {
  dates <- day_seq("1961-01-01", "1964-12-31")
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

test_that("a year fails when one of its months fails", {
  dates <- day_seq("1970-01-01", "1971-12-31")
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
