test_that("ck_huglin returns annual data frame", {
  dates <- seq(as.Date("2024-04-01"), as.Date("2024-09-30"), by = "day")
  set.seed(42)
  tmin <- rnorm(length(dates), mean = 12, sd = 3)
  tmax <- tmin + runif(length(dates), 8, 15)
  result <- ck_huglin(tmin, tmax, dates, lat = 45)
  expect_s3_class(result, "data.frame")
  expect_equal(result$index, "huglin")
  expect_true(result$value > 0)
})

test_that("ck_huglin rejects mismatched lengths", {
  dates <- as.Date("2024-04-01") + 0:4
  expect_error(ck_huglin(1:5, 1:3, dates, lat = 45), "same length")
})

test_that("ck_huglin rejects non-numeric lat", {
  dates <- as.Date("2024-04-01") + 0:4
  expect_error(ck_huglin(1:5, 6:10, dates, lat = "a"), "single number")
})

test_that("ck_winkler returns annual GDD", {
  dates <- seq(as.Date("2024-04-01"), as.Date("2024-10-31"), by = "day")
  set.seed(42)
  tavg <- rnorm(length(dates), mean = 18, sd = 4)
  result <- ck_winkler(tavg, dates)
  expect_s3_class(result, "data.frame")
  expect_equal(result$index, "winkler")
  expect_true(result$value > 0)
})

test_that("ck_winkler ignores temps below 10", {
  local_ignore_missing()
  dates <- as.Date("2024-04-01") + 0:4
  tavg <- c(5, 8, 15, 20, 9)
  result <- ck_winkler(tavg, dates)
  # Only (15-10) + (20-10) = 15
  expect_equal(result$value, 15)
})

test_that("ck_branas computes hydrothermal index", {
  dates <- seq(as.Date("2024-04-01"), as.Date("2024-08-31"), by = "day")
  set.seed(42)
  tavg <- rnorm(length(dates), mean = 12, sd = 3)
  precip <- rgamma(length(dates), shape = 0.5, rate = 0.2)
  result <- ck_branas(precip, tavg, dates)
  expect_s3_class(result, "data.frame")
  expect_equal(result$index, "branas")
})

test_that("ck_branas rejects mismatched lengths", {
  dates <- as.Date("2024-04-01") + 0:4
  expect_error(ck_branas(1:5, 1:3, dates), "same length")
})

test_that("ck_first_frost finds first frost after July 1", {
  local_ignore_missing()
  dates <- seq(as.Date("2024-07-01"), as.Date("2024-12-31"), by = "day")
  tmin <- rep(10, length(dates))
  # Set frost on Oct 15 (day index for Oct 15 from Jul 1 = 106)
  frost_date <- as.Date("2024-10-15")
  tmin[dates == frost_date] <- -2
  result <- ck_first_frost(tmin, dates)
  expect_equal(result$date, frost_date)
  expect_equal(result$value, as.integer(format(frost_date, "%j")))
})

test_that("ck_first_frost returns NA when no frost", {
  dates <- seq(as.Date("2024-07-01"), as.Date("2024-12-31"), by = "day")
  tmin <- rep(10, length(dates))
  result <- ck_first_frost(tmin, dates)
  expect_true(is.na(result$value))
})

test_that("ck_last_frost finds last frost before July 1", {
  local_ignore_missing()
  dates <- seq(as.Date("2024-01-01"), as.Date("2024-06-30"), by = "day")
  tmin <- rep(10, length(dates))
  frost_date <- as.Date("2024-04-10")
  tmin[dates == frost_date] <- -1
  result <- ck_last_frost(tmin, dates)
  expect_equal(result$date, frost_date)
})

test_that("ck_last_frost returns NA when no frost", {
  dates <- seq(as.Date("2024-01-01"), as.Date("2024-06-30"), by = "day")
  tmin <- rep(10, length(dates))
  result <- ck_last_frost(tmin, dates)
  expect_true(is.na(result$value))
})

# --- Reference value tests ---

test_that("Winkler with all temps exactly 10C returns 0", {
  dates <- seq(as.Date("2024-04-01"), as.Date("2024-10-31"), by = "day")
  tavg <- rep(10, length(dates))
  result <- ck_winkler(tavg, dates)
  expect_equal(result$value, 0)
})

test_that("Branas with known monthly means and precip", {
  local_ignore_missing()
  # April only: mean temp = 15, total precip = 100
  # HI = 15 * 100 = 1500
  dates <- seq(as.Date("2024-04-01"), as.Date("2024-04-30"), by = "day")
  tavg <- rep(15, 30)
  precip <- rep(100 / 30, 30)  # totals to 100mm
  result <- ck_branas(precip, tavg, dates)
  expect_equal(result$value, 15 * 100, tolerance = 1)
})

# Hemisphere fixes -----------------------------------------------------------

test_that("ck_first_frost detects SH autumn frost (lat < 0)", {
  dates <- seq(as.Date("2024-01-01"), as.Date("2024-12-31"), by = "day")
  tmin <- rep(10, length(dates))
  # Inject SH autumn frost (DOY 140-142, May)
  tmin[140:142] <- -1
  expect_true(is.na(ck_first_frost(tmin, dates, lat = 50)$value))
  expect_equal(ck_first_frost(tmin, dates, lat = -33)$value, 140)
})

test_that("ck_last_frost detects SH spring frost (lat < 0)", {
  dates <- seq(as.Date("2024-01-01"), as.Date("2024-12-31"), by = "day")
  tmin <- rep(10, length(dates))
  # Inject SH spring frost (DOY 240-242, late August)
  tmin[240:242] <- -1
  expect_true(is.na(ck_last_frost(tmin, dates, lat = 50)$value))
  expect_equal(ck_last_frost(tmin, dates, lat = -33)$value, 242)
})

test_that("ck_first_frost / ck_last_frost reject non-numeric lat", {
  dates <- as.Date("2024-01-01") + 0:9
  tmin <- rep(0, 10)
  expect_error(ck_first_frost(tmin, dates, lat = "a"), "single number")
  expect_error(ck_last_frost(tmin, dates, lat = c(1, 2)), "single number")
})

test_that("ck_branas SH growing season spans Oct-Feb across calendar years", {
  dates <- seq(as.Date("2024-01-01"), as.Date("2025-12-31"), by = "day")
  set.seed(7)
  tavg <- rnorm(length(dates), mean = 12, sd = 3)
  precip <- rgamma(length(dates), shape = 0.5, rate = 0.2)
  nh <- ck_branas(precip, tavg, dates, lat = 50)
  sh <- ck_branas(precip, tavg, dates, lat = -33)
  expect_equal(nrow(nh), 2L)
  expect_equal(nrow(sh), 2L)
  expect_false(identical(nh$value, sh$value))
})

test_that("the Huglin coefficient follows the published steps", {
  dates <- day_seq("2023-04-01", "2023-09-30")
  k <- function(lat) {
    # (20 - 10 + 25 - 10) / 2 = 12.5 a day before the coefficient
    ck_huglin(rep(15, 183), rep(25, 183), dates, lat)$value / (183 * 12.5)
  }
  # Huglin (1978), table of day-length coefficients
  expect_equal(vapply(c(0, 35, 40, 41, 42, 43, 44, 45, 46, 47, 48, 49, 50), k, 1),
               c(1, 1, 1, 1.02, 1.02, 1.03, 1.03, 1.04, 1.04, 1.05, 1.05, 1.06, 1.06))
  expect_equal(k(51), 1) # beyond the table: no adjustment
  south <- day_seq("2023-10-01", "2024-03-31")
  expect_equal(ck_huglin(rep(15, 183), rep(25, 183), south, -45)$value[1],
               183 * 12.5 * 1.04)
})
