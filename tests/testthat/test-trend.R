test_that("uncorrected Mann-Kendall matches base R's Kendall test", {
  set.seed(1)
  t <- 1961:2020
  y <- 0.02 * (t - 1961) + rnorm(60)
  y[c(5, 9)] <- y[3] # ties
  ref <- stats::cor.test(t, y, method = "kendall", exact = FALSE,
                         continuity = TRUE)
  r <- ck_trend(y, time = t, per = "year")
  expect_equal(r$p_value, ref$p.value, tolerance = 1e-10)
  expect_equal(sign(r$z), sign(unname(ref$estimate)))
})

test_that("Sen's slope recovers an exact linear trend", {
  t <- 1:40
  r <- ck_trend(3 + 0.5 * t, time = t, per = "year")
  expect_equal(r$slope, 0.5)
  expect_equal(r$slope_lower, 0.5)
  expect_equal(r$slope_upper, 0.5)
  expect_equal(r$tau, 1)
  expect_equal(ck_trend(3 + 0.5 * t, time = t)$slope, 5) # per decade
})

test_that("the slope interval contains the slope and widens under Hamed-Rao", {
  set.seed(2)
  t <- 1:80
  y <- 0.05 * t + as.numeric(stats::arima.sim(list(ar = 0.6), 80))
  a <- ck_trend(y, time = t, per = "year")
  b <- ck_trend(y, time = t, per = "year", correction = "hamed_rao")
  expect_true(a$slope_lower <= a$slope && a$slope <= a$slope_upper)
  expect_equal(a$slope, b$slope)
  expect_gt(b$slope_upper - b$slope_lower, a$slope_upper - a$slope_lower)
})

test_that("pre-whitening holds size; TFPW over-rejects, as published", {
  set.seed(3)
  reject <- function(correction) {
    mean(replicate(200, {
      y <- as.numeric(stats::arima.sim(list(ar = 0.5), 60))
      suppressWarnings(ck_trend(y, time = 1:60, correction = correction)$p_value) < 0.05
    }))
  }
  none <- reject("none")
  expect_gt(none, 0.15)                 # autocorrelation inflates rejections
  expect_lt(reject("pw"), 0.09)         # von Storch pre-whitening holds 5%
  expect_lt(reject("hamed_rao"), none)  # variance correction helps
  expect_gte(reject("tfpw"), none)      # worse than no correction
})

test_that("ck_trend takes stacked ck_* output and groups by index", {
  set.seed(4)
  dates <- seq(as.Date("1981-01-01"), as.Date("2010-12-31"), by = "day")
  tmin <- 5 + 8 * sin(2 * pi * as.integer(format(dates, "%j")) / 365) +
    rnorm(length(dates), sd = 3)
  x <- rbind(ck_frost_days(tmin, dates), ck_tnn(tmin, dates))
  r <- ck_trend(x)
  expect_identical(sort(r$index), c("frost_days", "tnn"))
  expect_identical(r$unit[r$index == "frost_days"], "days per decade")
  expect_true(all(r$n == 30L))
})

test_that("ck_trend groups by extra columns such as station", {
  x <- data.frame(period = rep(2001:2020, 2), value = c(1:20, 20:1),
                  index = "x", unit = "days", station = rep(c("a", "b"), each = 20))
  r <- ck_trend(x, by = "station", per = "year")
  expect_equal(r$slope[r$station == "a"], 1)
  expect_equal(r$slope[r$station == "b"], -1)
})

test_that("short or empty series warn and return NA, missing values are dropped", {
  expect_warning(r <- ck_trend(c(1, 2, 3), time = 1:3), "Fewer than 4")
  expect_true(is.na(r$p_value))
  y <- c(NA, 1:15, NA)
  expect_equal(ck_trend(y, time = 1:17, per = "year")$n, 15L)
  expect_warning(ck_trend(1:6, time = 1:6), "unreliable")
})

test_that("bad input errors", {
  expect_error(ck_trend(1:10), "time")
  expect_error(ck_trend(data.frame(a = 1)), "period")
  expect_error(ck_trend(1:10, time = 1:10, conf_level = 2), "conf_level")
  x <- data.frame(period = 1:10, value = 1:10)
  expect_error(ck_trend(x, by = "station"), "station")
})
