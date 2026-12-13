# Regression guards for the issues recorded about climatekit 0.2.3 in the
# climate_indices comparator study (method-matrix.md): missing days summed
# as zero, windows over rows rather than calendar months, an undocumented
# estimator, and a data-dependent shift before the log-logistic fit.

daily_series <- function(from = "2000-01-01", to = "2019-12-31", seed = 1) {
  set.seed(seed)
  dates <- seq(as.Date(from), as.Date(to), by = "day")
  list(dates = dates,
       precip = rgamma(length(dates), shape = 0.6, rate = 0.15),
       pet = 3 + 2 * sin(2 * pi * as.integer(format(dates, "%j")) / 365))
}

test_that("a month with a missing day is NA, not a total that counts it as zero", {
  d <- daily_series()
  tot <- climatekit:::.monthly_totals(replace(d$precip, 40, NA), d$dates)
  expect_true(is.na(tot$total[tot$month == as.Date("2000-02-01")]))
  expect_equal(sum(is.na(tot$total)), 1L)

  p <- d$precip
  p[d$dates == as.Date("2010-02-14")] <- NA
  spi <- ck_spi(p, d$dates, scale = 3)
  # February, March and April 2010 windows all contain February
  gone <- as.Date(c("2010-02-01", "2010-03-01", "2010-04-01"))
  expect_false(any(spi$period %in% gone))
  expect_true(all(setdiff(seq(as.Date("2000-03-01"), as.Date("2019-12-01"),
                              by = "month"), gone) %in% spi$period))

  # A zero in place of the missing day is a different input, and must not
  # give the same index as the missing day did in 0.2.3
  p0 <- d$precip
  p0[d$dates == as.Date("2010-02-14")] <- 0
  spi0 <- ck_spi(p0, d$dates, scale = 3)
  expect_true(all(gone %in% spi0$period))

  # SPEI follows the same rule, for a missing PET day too
  pet <- d$pet
  pet[d$dates == as.Date("2010-02-14")] <- NA
  spei <- suppressWarnings(ck_spei(d$precip, pet, d$dates, scale = 3))
  expect_false(any(spei$period %in% gone))
})

test_that("days absent from dates count as missing", {
  d <- daily_series()
  drop <- d$dates == as.Date("2010-02-14")
  na_day <- ck_spi(replace(d$precip, drop, NA), d$dates, scale = 3)
  absent <- ck_spi(d$precip[!drop], d$dates[!drop], scale = 3)
  expect_identical(absent, na_day)
})

test_that("windows span calendar months when whole months are absent", {
  d <- daily_series()
  june <- format(d$dates, "%Y-%m") == "2010-06"
  gapped <- ck_spi(d$precip[!june], d$dates[!june], scale = 3)
  as_na <- ck_spi(replace(d$precip, june, NA), d$dates, scale = 3)
  expect_identical(gapped, as_na)
  expect_false(any(gapped$period %in%
                     as.Date(c("2010-06-01", "2010-07-01", "2010-08-01"))))
  expect_true(as.Date("2010-09-01") %in% gapped$period)

  # The September window is July + August + September, not the three rows
  # before it (which in 0.2.3 reached back to May)
  tot <- climatekit:::.monthly_totals(d$precip[!june], d$dates[!june])
  expect_true(as.Date("2010-06-01") %in% tot$month)
  acc <- climatekit:::.rolling_months(tot$total, 3L)
  i <- which(tot$month == as.Date("2010-09-01"))
  expect_equal(acc[i], sum(tot$total[(i - 2):i]))

  gapped_spei <- suppressWarnings(
    ck_spei(d$precip[!june], d$pet[!june], d$dates[!june], scale = 3))
  as_na_spei <- suppressWarnings(
    ck_spei(replace(d$precip, june, NA), d$pet, d$dates, scale = 3))
  expect_identical(gapped_spei, as_na_spei)
})

test_that("partial first and last months are not used", {
  d <- daily_series(from = "2000-01-15", to = "2019-12-20")
  tot <- climatekit:::.monthly_totals(d$precip, d$dates)
  expect_true(is.na(tot$total[1]))
  expect_true(is.na(tot$total[nrow(tot)]))
  expect_false(anyNA(tot$total[-c(1, nrow(tot))]))
})

test_that("monthly or duplicated input is refused rather than misread", {
  months <- seq(as.Date("2000-01-01"), by = "month", length.out = 120)
  expect_error(ck_spi(rep(50, 120), months), "complete daily record")
  d <- as.Date("2020-01-01") + c(0:30, 30)
  expect_error(ck_spi(rep(1, 32), d), "duplicates")
})

test_that("the gamma fit is Thom's closed-form estimator", {
  # One wet day per month, so each monthly total is known exactly
  dates <- seq(as.Date("1990-01-01"), as.Date("2019-12-31"), by = "day")
  set.seed(5)
  first <- format(dates, "%d") == "01"
  totals <- rgamma(sum(first), shape = 2, rate = 0.04)
  totals[c(7, 50, 200)] <- 0
  precip <- numeric(length(dates))
  precip[first] <- totals
  spi <- ck_spi(precip, dates, scale = 1)

  month <- as.integer(format(dates[first], "%m"))
  expected <- numeric(length(totals))
  for (m in 1:12) {
    x <- totals[month == m]
    q <- mean(x == 0)
    xp <- x[x > 0]
    A <- log(mean(xp)) - mean(log(xp))
    shape <- (1 + sqrt(1 + 4 * A / 3)) / (4 * A)
    cdf <- ifelse(x == 0, q,
                  q + (1 - q) * stats::pgamma(x, shape = shape,
                                              scale = mean(xp) / shape))
    expected[month == m] <- stats::qnorm(pmin(pmax(cdf, 0.001), 0.999))
  }
  expect_equal(spi$period, dates[first])
  expect_equal(spi$value, expected, tolerance = 1e-12)
})

test_that("the log-logistic fit applies no data-dependent offset", {
  # The L-moment fit is location-equivariant, so adding a constant to the
  # water balance must leave the index unchanged (up to rounding)
  set.seed(9)
  x <- rnorm(200, -20, 30) + rexp(200, 1 / 15)
  z <- climatekit:::.loglogistic_to_normal(x)
  expect_equal(climatekit:::.loglogistic_to_normal(x + 1000), z,
               tolerance = 1e-8)
  expect_equal(climatekit:::.loglogistic_to_normal(x - 1e4), z,
               tolerance = 1e-8)
})
