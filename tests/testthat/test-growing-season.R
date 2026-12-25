# Regression tests for ck_growing_season(): missing days and the Southern
# Hemisphere GSL year (1 July to 30 June).

gsl_nh_year <- function(year = 2023L) {
  dates <- seq(as.Date(sprintf("%d-01-01", year)),
               as.Date(sprintf("%d-12-31", year)), by = "day")
  tavg <- rep(0, length(dates))
  tavg[60:250] <- 10
  list(tavg = tavg, dates = dates)
}

test_that("an NA inside a warm or cold spell does not error", {
  x <- gsl_nh_year()
  x$tavg[c(62, 253)] <- NA
  expect_no_error(res <- ck_growing_season(x$tavg, x$dates))
  # The NA breaks both spells: the warm spell starts on day 63 and the
  # season ends the day before the cold spell that starts on day 254.
  expect_equal(res$value, 253 - 63 + 1)
})

test_that("an NA in the middle of the season leaves GSL unchanged", {
  x <- gsl_nh_year()
  base <- ck_growing_season(x$tavg, x$dates)$value
  for (day in c(100, 150, 200, 240)) {
    y <- x$tavg
    y[day] <- NA
    expect_equal(ck_growing_season(y, x$dates)$value, base)
  }
})

test_that("a year with more than 15 missing days is NA", {
  x <- gsl_nh_year()
  y <- x$tavg
  # Mid-month, 3 a month, so that no month fails on its own
  day <- as.integer(format(x$dates, "%d"))
  mon <- as.integer(format(x$dates, "%m"))
  y[day %in% 14:16 & mon %in% 4:8] <- NA
  expect_false(is.na(ck_growing_season(y, x$dates)$value))
  y[day == 15 & mon == 10] <- NA
  expect_true(is.na(ck_growing_season(y, x$dates)$value))
})

test_that("days absent from dates count as missing and break spells", {
  x <- gsl_nh_year()
  keep <- -c(62, 253)
  res <- ck_growing_season(x$tavg[keep], x$dates[keep])
  expect_equal(res$value, 253 - 63 + 1)
  keep <- -(101:116)
  expect_true(is.na(ck_growing_season(x$tavg[keep], x$dates[keep])$value))
})

test_that("partial years at the ends of a record are NA", {
  dates <- seq(as.Date("2023-03-01"), as.Date("2024-12-31"), by = "day")
  tavg <- rep(10, length(dates))
  res <- ck_growing_season(tavg, dates)
  expect_equal(format(res$period, "%Y"), c("2023", "2024"))
  expect_true(is.na(res$value[1]))
  expect_equal(res$value[2], 366)
})

test_that("a synthetic Southern Hemisphere year gives the warm-season length", {
  dates <- seq(as.Date("2001-07-01"), as.Date("2002-06-30"), by = "day")
  doy <- as.integer(format(dates, "%j"))
  # Warmest in mid-January, coldest in mid-July; one warm block a year.
  tavg <- 12 + 10 * cos(2 * pi * (doy - 15) / 365)
  res <- ck_growing_season(tavg, dates, lat = -35)
  expect_equal(nrow(res), 1L)
  expect_equal(res$period, as.Date("2001-07-01"))
  expect_equal(res$value, sum(tavg > 5))
  expect_gt(res$value, 250)
})

test_that("mirroring a Northern Hemisphere series by six months gives the same GSL", {
  set.seed(1)
  nh_dates <- seq(as.Date("2001-01-01"), as.Date("2002-12-31"), by = "day")
  doy <- as.integer(format(nh_dates, "%j"))
  tavg <- 8 - 12 * cos(2 * pi * (doy - 15) / 365) +
    stats::rnorm(length(nh_dates), sd = 3)
  # The same values laid on 1 July 2001 to 30 June 2003 (no leap days in
  # either span), read as a Southern Hemisphere station.
  sh_dates <- seq(as.Date("2001-07-01"), by = "day",
                  length.out = length(nh_dates))
  nh <- ck_growing_season(tavg, nh_dates, lat = 50)
  sh <- ck_growing_season(tavg, sh_dates, lat = -35)
  expect_equal(sh$value, nh$value)
  expect_equal(sh$period, as.Date(c("2001-07-01", "2002-07-01")))
  expect_true(all(nh$value > 100))
})

test_that("Southern Hemisphere GSL is not cut short at 1 January", {
  # Warm from October to April: the season crosses the calendar year.
  dates <- seq(as.Date("2001-07-01"), as.Date("2002-06-30"), by = "day")
  tavg <- ifelse(dates >= as.Date("2001-10-01") &
                   dates <= as.Date("2002-04-30"), 15, 0)
  res <- ck_growing_season(tavg, dates, lat = -35)
  expect_equal(res$value,
               as.numeric(as.Date("2002-04-30") - as.Date("2001-10-01")) + 1)
})

test_that("a day at exactly 5 degrees is neither warm nor cold", {
  x <- gsl_nh_year()
  y <- x$tavg
  y[251:365] <- 5
  # No cold spell (Tmean < 5) after 1 July, so the season runs to 31 December.
  expect_equal(ck_growing_season(y, x$dates)$value, 365 - 60 + 1)
})

test_that("lat must be a single non-missing number", {
  x <- gsl_nh_year()
  expect_error(ck_growing_season(x$tavg, x$dates, lat = NA_real_))
  expect_error(ck_growing_season(x$tavg, x$dates, lat = c(1, 2)))
})
