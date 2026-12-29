test_that("ck_wind_chill computes correctly", {
  result <- ck_wind_chill(tavg = c(-5, -10), wind_speed = c(20, 30))
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 2)
  expect_true(all(result$value < c(-5, -10)))  # wind chill is colder
  expect_equal(result$index[1], "wind_chill")
})

test_that("ck_wind_chill returns tavg for warm temps", {
  result <- ck_wind_chill(tavg = c(15), wind_speed = c(20))
  expect_equal(result$value, 15)
})

test_that("ck_wind_chill returns tavg for calm winds", {
  result <- ck_wind_chill(tavg = c(-5), wind_speed = c(3))
  expect_equal(result$value, -5)
})

test_that("ck_wind_chill rejects mismatched lengths", {
  expect_error(ck_wind_chill(c(1, 2), c(10)), "same length")
})

test_that("ck_heat_index computes correctly", {
  result <- ck_heat_index(tavg = c(30, 35), humidity = c(60, 70))
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 2)
  expect_true(all(result$value > c(30, 35)))  # heat index is hotter
  expect_equal(result$index[1], "heat_index")
})

test_that("ck_heat_index for cool temps uses simple formula", {
  result <- ck_heat_index(tavg = c(20), humidity = c(50))
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 1)
})

test_that("ck_heat_index rejects mismatched lengths", {
  expect_error(ck_heat_index(c(1, 2), c(50)), "same length")
})

test_that("ck_humidex computes correctly", {
  result <- ck_humidex(tavg = c(30, 35), dewpoint = c(20, 25))
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 2)
  expect_true(all(result$value > c(30, 35)))  # humidex is higher
  expect_equal(result$index[1], "humidex")
})

test_that("ck_humidex rejects mismatched lengths", {
  expect_error(ck_humidex(c(1, 2), c(10)), "same length")
})

test_that("ck_fire_danger computes positive values", {
  result <- ck_fire_danger(
    tavg = c(30, 25),
    humidity = c(20, 40),
    wind_speed = c(25, 10),
    precip = c(0, 0)
  )
  expect_s3_class(result, "data.frame")
  expect_true(all(result$value > 0))
  expect_equal(result$index[1], "fire_danger")
})

test_that("ck_fire_danger dampened by rain", {
  dry <- ck_fire_danger(tavg = 30, humidity = 20, wind_speed = 25, precip = 0)
  wet <- ck_fire_danger(tavg = 30, humidity = 20, wind_speed = 25, precip = 10)
  expect_true(dry$value > wet$value)
})

test_that("ck_fire_danger rejects mismatched lengths", {
  expect_error(
    ck_fire_danger(c(1, 2), c(50), c(10, 20), c(0, 0)),
    "same length"
  )
})

# --- Reference value tests ---

test_that("wind chill reference: T=-10C, V=20 km/h", {
  # WC = 13.12 + 0.6215*(-10) - 11.37*(20^0.16) + 0.3965*(-10)*(20^0.16)
  expected <- 13.12 + 0.6215 * (-10) - 11.37 * (20^0.16) + 0.3965 * (-10) * (20^0.16)
  result <- ck_wind_chill(tavg = -10, wind_speed = 20)
  expect_equal(result$value, expected, tolerance = 0.01)
})

test_that("humidex reference: T=30C, Td=20C", {
  # e = 6.11 * exp(5417.7530 * (1/273.16 - 1/293.15))
  # humidex = 30 + 5/9 * (e - 10)
  e <- 6.11 * exp(5417.7530 * (1 / 273.16 - 1 / 293.15))
  expected <- 30 + 5 / 9 * (e - 10)
  result <- ck_humidex(tavg = 30, dewpoint = 20)
  expect_equal(result$value, expected, tolerance = 0.1)
})

test_that("ck_compute dispatches fire_danger", {
  d <- list(
    tavg = c(30, 25),
    humidity = c(20, 40),
    wind_speed = c(25, 10),
    precip = c(0, 0)
  )
  result <- ck_compute(d, "fire_danger")
  expect_equal(result$index[1], "fire_danger")
})

test_that("wind chill is NA on a day with a missing input", {
  # The 2001 North American formula
  formula <- function(t, v) 13.12 + 0.6215 * t - 11.37 * v^0.16 + 0.3965 * t * v^0.16
  r <- ck_wind_chill(c(NA, 15, 0, -5, 0), c(20, 20, 15, NA, 3))$value
  expect_equal(r, c(NA, 15, formula(0, 15), NA, 0)) # was an error
})

test_that("the heat index adjustments apply only to the full regression", {
  # NWS procedure, in degrees F: the simple formula below 80, otherwise the
  # regression with its adjustments
  nws <- function(t, rh) {
    simple <- 0.5 * (t + 61 + (t - 68) * 1.2 + rh * 0.094)
    if (simple < 80) return(simple)
    hi <- -42.379 + 2.04901523 * t + 10.14333127 * rh - 0.22475541 * t * rh -
      6.83783e-3 * t^2 - 5.481717e-2 * rh^2 + 1.22874e-3 * t^2 * rh +
      8.5282e-4 * t * rh^2 - 1.99e-6 * t^2 * rh^2
    if (rh < 13 && t >= 80 && t <= 112) {
      hi <- hi - (13 - rh) / 4 * sqrt((17 - abs(t - 95)) / 17)
    }
    if (rh > 85 && t >= 80 && t <= 87) {
      hi <- hi + (rh - 85) / 10 * (87 - t) / 5
    }
    hi
  }
  grid <- expand.grid(t = seq(70, 115, by = 1), rh = seq(1, 99, by = 2))
  expected <- mapply(nws, grid$t, grid$rh)
  r <- ck_heat_index((grid$t - 32) * 5 / 9, grid$rh)$value
  expect_equal(r, (expected - 32) * 5 / 9)
  # 81 F and 5 per cent: 79.0 F, not 78.2
  expect_equal(ck_heat_index((81 - 32) * 5 / 9, 5)$value * 9 / 5 + 32, 79.035)
})

test_that("comfort indices of nothing are empty tables", {
  none <- numeric(0)
  for (x in list(ck_wind_chill(none, none), ck_heat_index(none, none),
                 ck_humidex(none, none),
                 ck_fire_danger(none, none, none, none))) {
    expect_identical(dim(x), c(0L, 3L))
  }
})

test_that("humidity, wind, radiation and dewpoint are checked", {
  expect_warning(ck_heat_index(35, 0.6), "looks like a share")
  expect_warning(ck_heat_index(35, 103), "above 100")
  expect_error(ck_heat_index(35, -999), "negative or infinite")
  expect_silent(ck_heat_index(c(35, 30, NA), c(60, NA, 100)))
  expect_silent(ck_heat_index(numeric(), numeric()))
  expect_error(ck_wind_chill(-5, -10), "negative or infinite")
  expect_error(ck_fire_danger(35, 30, Inf, 0), "negative or infinite")
  expect_warning(ck_humidex(15, 30), "swapped")
  expect_silent(ck_humidex(c(15, NA), c(15.4, 10)))
  day <- as.Date("2015-07-06")
  pm <- function(...) ck_pet_pm(12.3, 21.5, lat = 50.8, dates = day, ...)
  expect_error(pm(wind = -5), "negative or infinite")
  expect_error(pm(rs = -999), "negative or infinite")
  expect_error(pm(rh_min = 84, rh_max = 63), "exceeds")
  expect_error(pm(rh_min = 60), "both")
  expect_error(pm(rh_max = 60), "both")
  expect_error(pm(elev = 20000), "metres")
  # A July that is very wet, dry, calm or without sun is not an error
  expect_silent(pm(wind = 0, rh_min = 100, rh_max = 100, rs = 0))
})

test_that("the heat index is the air temperature below 40 degrees F", {
  # The rule in the NWS algorithm as published with NCL; -2.6 and -24.6 before
  expect_equal(ck_heat_index(c(0, -20, 4.4), rep(50, 3))$value, c(0, -20, 4.4))
  expect_equal(ck_heat_index(NA_real_, 50)$value, NA_real_)
  expect_false(ck_heat_index(5, 50)$value == 5)
})
