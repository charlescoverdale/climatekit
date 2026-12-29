test_that("ck_frost_days handles single observation", {
  local_ignore_missing()
  result <- ck_frost_days(c(-1), as.Date("2024-01-01"))
  expect_equal(result$value, 1)
})

test_that("ck_frost_days with single non-frost day", {
  local_ignore_missing()
  result <- ck_frost_days(c(5), as.Date("2024-01-01"))
  expect_equal(result$value, 0)
})

test_that("ck_frost_days handles all-NA input", {
  dates <- as.Date("2024-01-01") + 0:4
  result <- ck_frost_days(c(NA_real_, NA_real_, NA_real_, NA_real_, NA_real_), dates)
  expect_s3_class(result, "data.frame")
})

test_that("ck_frost_days handles cross-year boundary", {
  local_ignore_missing()
  dates <- as.Date("2024-12-30") + 0:3
  tmin <- c(-5, -3, -2, -1)
  result <- ck_frost_days(tmin, dates, period = "annual")
  # 2024 has 2 days, 2025 has 2 days
  expect_equal(nrow(result), 2)
  expect_equal(result$value, c(2, 2))
})

test_that("ck_frost_days exactly at 0C boundary", {
  local_ignore_missing()
  dates <- as.Date("2024-01-01") + 0:2
  tmin <- c(-0.001, 0, 0.001)
  result <- ck_frost_days(tmin, dates)
  # Only -0.001 is < 0
  expect_equal(result$value, 1)
})

test_that("temperature convert round-trip", {
  expect_equal(ck_convert_temp(ck_convert_temp(42, "C", "F"), "F", "C"),
               42, tolerance = 1e-10)
})

test_that("ck_dry_days with empty-like input (all wet)", {
  local_ignore_missing()
  dates <- as.Date("2024-01-01") + 0:4
  precip <- c(5, 10, 15, 20, 25)
  result <- ck_dry_days(precip, dates)
  expect_equal(result$value, 0)
})

test_that("ck_total_precip handles all-zero", {
  dates <- seq(as.Date("2023-01-01"), as.Date("2023-12-31"), by = "day")
  precip <- rep(0, length(dates))
  result <- ck_total_precip(precip, dates)
  expect_equal(result$value, 0)
})

test_that("ck_growing_season handles short data", {
  dates <- as.Date("2024-01-01") + 0:4
  tavg <- rep(20, 5)
  result <- ck_growing_season(tavg, dates)
  expect_true(is.na(result$value))  # < 6 days
})

test_that("ck_heating_degree_days single day", {
  local_ignore_missing()
  result <- ck_heating_degree_days(c(10), as.Date("2024-01-01"), base = 18)
  expect_equal(result$value, 8)
})

test_that("ck_heat_index handles NA in input", {
  result <- ck_heat_index(tavg = c(35, NA), humidity = c(60, 60))
  expect_true(is.na(result$value[2]))
})

test_that("a latitude outside -90 to 90 is an error in every function", {
  d <- as.Date("2001-01-01") + 0:364
  t <- rep(15, 365)
  expect_error(ck_pet(t, t + 5, lat = 145, dates = d), "-90 to 90")
  expect_error(ck_pet_pm(t, t + 5, lat = 145, dates = d), "-90 to 90")
  expect_error(ck_huglin(t, t + 5, d, lat = 145), "-90 to 90")
  expect_error(ck_winkler(t, d, lat = -350), "-90 to 90")
  expect_error(ck_branas(t, t, d, lat = 145), "-90 to 90")
  expect_error(ck_first_frost(t, d, lat = NA_real_), "-90 to 90")
  expect_error(ck_last_frost(t, d, lat = 145), "-90 to 90")
  expect_error(ck_growing_season(t, d, lat = 145), "-90 to 90")
  expect_error(ck_hwn(t, d, 2001, 2001, season = "summer", lat = 145),
               "-90 to 90")
  expect_equal(ck_pet(t, t, lat = -90, dates = d)$value, rep(0, 365))
})

test_that("bases, thresholds, reference years and spells are checked", {
  d <- seq(as.Date("1961-01-01"), as.Date("1962-12-31"), by = "day")
  x <- rep(12, length(d))
  for (f in list(ck_heating_degree_days, ck_cooling_degree_days,
                 ck_growing_degree_days)) {
    expect_error(f(x, d, base = NA), "single number")
    expect_error(f(x, d, base = c(10, 18)), "single number")
  }
  for (f in list(ck_heavy_precip, ck_very_heavy_precip, ck_dry_days,
                 ck_wet_days)) {
    expect_error(f(x, d, threshold = NA), "single number")
  }
  expect_error(ck_total_precip(x, d, wet_day_threshold = NA), "single")
  expect_error(ck_warm_spell(x, d, threshold = 90), "between 0 and 1")
  for (bad in list(0, 2.5, NA, c(3, 6))) {
    expect_error(ck_hwn(x, d, 1961, 1962, min_spell = bad, lat = 51),
                 "whole number")
    expect_error(ck_cwa(x, d, 1961, 1962, min_spell = bad, lat = 51),
                 "whole number")
    expect_error(ck_wsdi(x, d, 1961, 1962, min_spell = bad), "whole number")
    expect_error(ck_csdi(x, d, 1961, 1962, min_spell = bad), "whole number")
  }
  expect_error(ck_tx90p(x, d, 1962, 1961), "must not be after")
  expect_error(ck_r95p(x, d, NA, 1962), "single number")
  expect_error(ck_ehf(x, x, d, "1961", 1962), "single number")
})

test_that("physically impossible input is rejected rather than computed on", {
  d <- as.Date("2024-01-01") + 0:9
  expect_error(ck_total_precip(c(-5, rep(1, 9)), d), "cannot be negative")
  expect_error(ck_total_precip(c(-999, rep(1, 9)), d), "cannot be negative")
  expect_error(ck_spi(c(-999, rep(1, 9)), d), "cannot be negative")
  expect_error(ck_diurnal_range(rep(30, 10), rep(10, 10), d), "exceeds")
  expect_error(ck_pet(rep(30, 10), rep(10, 10), lat = 45, dates = d), "exceeds")
  expect_warning(ck_frost_days(c(-999, rep(1, 9)), d), "outside -95 to 70")
  # -99.9 is a common missing code, and was let through
  expect_warning(ck_frost_days(c(-99.9, rep(1, 9)), d), "outside -95 to 70")

  # valid input is untouched
  expect_silent(ck_total_precip(c(0, 5, 3, 0, 8, 2, 0, 1, 4, 0), d))
  expect_silent(ck_frost_days(c(-2, 3, -1, 5, -3, 0, 2, -4, 1, -1), d))
})

test_that("a date that is NA or repeated is an error in every index", {
  x <- fake_climate()
  x <- c(x, list(tavg = (x$tmin + x$tmax) / 2, pet = x$precip / 2 + 1, lat = 45))
  absent <- twice <- x
  absent$dates[c(100, 250)] <- NA
  twice$dates[61] <- twice$dates[60]
  tab <- as.data.frame(climatekit:::.ck_index_table())
  dated <- tab$index[grepl("dates", tab$args)]
  expect_gt(length(dated), 45)
  for (i in dated) {
    # The record is short of the reference period, which is not the point here
    expect_error(suppressWarnings(ck_compute(absent, i)),
                 "missing values: 2 found", info = i)
    # Evapotranspiration is worked out row by row, so a date may repeat
    if (!i %in% c("pet", "pet_pm")) {
      expect_error(suppressWarnings(ck_compute(twice, i)), "1961-03-01",
                   info = i)
    }
  }
  expect_error(ck_frost_days(absent$tmin, absent$dates), "100, 250")
  expect_error(ck_completeness(absent$tmin, absent$dates), "100, 250")
  expect_error(ck_completeness(twice$tmin, twice$dates), "1961-03-01")
  expect_error(ck_frost_days(numeric(0), as.Date(character(0))), "empty")
})

test_that("a year in Fahrenheit is noticed", {
  d <- seq(as.Date("1962-01-01"), as.Date("1962-12-31"), by = "day")
  mild <- 6 - 6 * cos(2 * pi * (seq_along(d) - 15) / 365) # Oxford-like minima
  expect_silent(ck_tropical_nights(mild, d))
  expect_warning(ck_tropical_nights(mild * 9 / 5 + 32, d), "Fahrenheit")
  expect_warning(ck_txx((mild + 12) * 9 / 5 + 32, d), "Fahrenheit")
  # Makkah: a yearly median of 40.8 for the maximum is real
  expect_silent(ck_txx(rep(40.8, length(d)), d))
})

test_that("bootstrap must be TRUE or FALSE and needs two reference years", {
  d <- seq(as.Date("1961-01-01"), as.Date("1962-12-31"), by = "day")
  x <- 10 + sin(seq_along(d))
  for (f in list(ck_tx90p, ck_tx10p, ck_tn90p, ck_tn10p)) {
    expect_error(f(x, d, 1961, 1962, bootstrap = NA), "TRUE")
    expect_error(f(x, d, 1961, 1961, bootstrap = TRUE), "two years")
  }
})
