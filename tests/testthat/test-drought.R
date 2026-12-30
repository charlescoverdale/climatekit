test_that("ck_spi returns data frame with correct structure", {
  dates <- seq(as.Date("2020-01-01"), as.Date("2023-12-31"), by = "day")
  set.seed(42)
  precip <- rgamma(length(dates), shape = 0.5, rate = 0.1)
  result <- ck_spi(precip, dates, scale = 3)
  expect_s3_class(result, "data.frame")
  expect_true(all(c("period", "value", "index", "unit") %in% names(result)))
  expect_equal(unique(result$index), "spi")
  expect_equal(unique(result$unit), "dimensionless")
})

test_that("ck_spi rejects too-short data", {
  dates <- as.Date("2024-01-01") + 0:29
  precip <- rep(1, 30)
  expect_error(ck_spi(precip, dates, scale = 6), "Not enough months")
})

test_that("ck_spi rejects invalid scale", {
  dates <- seq(as.Date("2020-01-01"), as.Date("2023-12-31"), by = "day")
  precip <- rep(1, length(dates))
  expect_error(ck_spi(precip, dates, scale = -1), "whole number")
})

test_that("ck_spei returns data frame", {
  # Thirty years, so the log-logistic fit has enough data to succeed on
  # every calendar month rather than warning its way to NA.
  dates <- seq(as.Date("1990-01-01"), as.Date("2019-12-31"), by = "day")
  set.seed(42)
  precip <- rgamma(length(dates), shape = 0.5, rate = 0.1)
  pet <- rep(3, length(dates))
  result <- ck_spei(precip, pet, dates, scale = 3)
  expect_s3_class(result, "data.frame")
  expect_equal(unique(result$index), "spei")
})

test_that("ck_spei rejects mismatched lengths", {
  dates <- as.Date("2020-01-01") + 0:99
  expect_error(ck_spei(rep(1, 100), rep(1, 50), dates), "same length")
})

test_that("ck_pet returns daily PET values", {
  dates <- as.Date("2024-07-01") + 0:9
  tmin <- c(15, 16, 14, 17, 15, 13, 16, 14, 15, 16)
  tmax <- c(30, 32, 28, 33, 31, 27, 34, 29, 30, 32)
  result <- ck_pet(tmin, tmax, lat = 45, dates = dates)
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 10)
  expect_true(all(result$value >= 0))
  expect_equal(result$index[1], "pet")
  expect_true("date" %in% names(result))
})

test_that("ck_pet rejects mismatched lengths", {
  dates <- as.Date("2024-07-01") + 0:4
  expect_error(ck_pet(1:5, 1:3, lat = 45, dates = dates), "same length")
})

test_that("ck_pet rejects non-numeric lat", {
  dates <- as.Date("2024-07-01") + 0:4
  expect_error(ck_pet(1:5, 6:10, lat = "a", dates = dates), "single number")
})

test_that("ck_pet at equator produces positive values", {
  dates <- as.Date("2024-06-21") + 0:4
  tmin <- rep(20, 5)
  tmax <- rep(35, 5)
  result <- ck_pet(tmin, tmax, lat = 0, dates = dates)
  expect_true(all(result$value > 0))
})

test_that("monthly totals helper works", {
  dates <- seq(as.Date("2024-01-01"), as.Date("2024-03-31"), by = "day")
  x <- rep(1, length(dates))
  result <- climatekit:::.monthly_totals(x, dates)
  expect_equal(nrow(result), 3)
  expect_equal(result$total[1], 31)  # January
  expect_equal(result$total[2], 29)  # February (2024 is leap year)
  expect_equal(result$total[3], 31)  # March
})

# --- Reference value tests ---

test_that("PET Hargreaves reference value for lat=45, July 15", {
  # Hand calculation: Tmin=15, Tmax=30, Tavg=22.5, TD=15
  # DOY=197 (July 15, 2024)
  # PET = 0.0023 * Ra * sqrt(15) * (22.5 + 17.8)
  dates <- as.Date("2024-07-15")
  result <- ck_pet(tmin = 15, tmax = 30, lat = 45, dates = dates)
  # PET should be a reasonable value (3-8 mm/day for mid-latitude summer)
  expect_true(result$value > 2)
  expect_true(result$value < 10)
})

test_that("SPI fits per calendar month", {
  # With seasonal precipitation (wet summers, dry winters),
  # per-month fitting should produce values closer to 0 within each month
  dates <- seq(as.Date("2010-01-01"), as.Date("2023-12-31"), by = "day")
  set.seed(99)
  doy <- as.integer(format(dates, "%j"))
  # Strong seasonal signal: summer wet, winter dry
  seasonal <- pmax(0, sin(2 * pi * doy / 365) * 8 + 2)
  precip <- rgamma(length(dates), shape = 1, rate = 1) * seasonal
  result <- ck_spi(precip, dates, scale = 3)

  # Per-month fitting: January SPIs should be near 0 as a group
  jan_vals <- result$value[format(result$period, "%m") == "01"]
  if (length(jan_vals) >= 3) {
    expect_true(abs(mean(jan_vals, na.rm = TRUE)) < 1.0)
  }
})

test_that("SPI handles all-zero precipitation gracefully", {
  dates <- seq(as.Date("2020-01-01"), as.Date("2023-12-31"), by = "day")
  precip <- rep(0, length(dates))
  result <- ck_spi(precip, dates, scale = 3)
  # Should return NAs or valid values without error
  expect_s3_class(result, "data.frame")
})

test_that("SPEI warns on fitting failure rather than silently falling back", {
  # With constant water balance, fitting should fail and warn
  dates <- seq(as.Date("2020-01-01"), as.Date("2023-12-31"), by = "day")
  precip <- rep(5, length(dates))
  pet <- rep(3, length(dates))
  # Constant difference -> zero variance -> should warn about fitting
  # failure, once for each calendar month
  msgs <- character(0)
  result <- withCallingHandlers(
    ck_spei(precip, pet, dates, scale = 3),
    warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(length(msgs) > 0L)
  expect_true(all(grepl("SPEI fitting failed", msgs)))
  expect_s3_class(result, "data.frame")
})

# Distribution choice (Phase C) ----------------------------------------------

test_that("invalid distribution argument is rejected", {
  dates <- seq(as.Date("2020-01-01"), as.Date("2023-12-31"), by = "day")
  precip <- rep(1, length(dates))
  pet <- rep(0.5, length(dates))
  expect_error(ck_spi(precip, dates, distribution = "bogus"), "should be one of")
  expect_error(ck_spei(precip, pet, dates, distribution = "bogus"), "should be one of")
})

# FAO-56 Penman-Monteith PET (Phase E) ---------------------------------------

test_that("ck_pet_pm returns sensible mid-summer mid-latitude values", {
  dates <- as.Date("2024-07-01") + 0:9
  tmin <- c(15, 16, 14, 17, 15, 13, 16, 14, 15, 16)
  tmax <- c(30, 32, 28, 33, 31, 27, 34, 29, 30, 32)
  result <- ck_pet_pm(tmin, tmax, lat = 45, dates = dates)
  expect_s3_class(result, "data.frame")
  expect_equal(result$index[1], "pet_pm")
  expect_equal(result$unit[1], "mm")
  # Range check: typical July ETo at 45N is 3-7 mm/day.
  expect_true(all(result$value >= 2 & result$value <= 8))
})

test_that("ck_pet_pm respects elevation (higher = lower P -> nudges PET)", {
  dates <- as.Date("2024-07-01") + 0:9
  tmin <- rep(15, 10)
  tmax <- rep(30, 10)
  sea  <- ck_pet_pm(tmin, tmax, lat = 45, dates = dates, elev = 0)
  high <- ck_pet_pm(tmin, tmax, lat = 45, dates = dates, elev = 2000)
  expect_false(identical(sea$value, high$value))
})

test_that("ck_pet_pm honours supplied solar radiation rs", {
  dates <- as.Date("2024-07-01") + 0:4
  tmin <- rep(15, 5)
  tmax <- rep(30, 5)
  est <- ck_pet_pm(tmin, tmax, lat = 45, dates = dates)
  fix <- ck_pet_pm(tmin, tmax, lat = 45, dates = dates,
                   rs = rep(20, 5))
  expect_false(identical(est$value, fix$value))
})

test_that("ck_pet_pm rejects invalid arguments", {
  dates <- as.Date("2024-07-01") + 0:4
  tmin <- rep(15, 5)
  tmax <- rep(30, 5)
  expect_error(ck_pet_pm(tmin, tmax, lat = "x", dates = dates), "single number")
  expect_error(ck_pet_pm(tmin, c(30, 30), lat = 45, dates = dates),
               "same length")
  expect_error(ck_pet_pm(tmin, tmax, lat = 45, dates = dates, albedo = 1.5),
               "\\[0, 1\\]")
})

test_that("SPEI is a standardised index under every distribution", {
  # SPI and SPEI are standard normal deviates by construction. Before
  # v0.2.2 the default log-logistic fit returned mean 1.61, sd 3.10.
  set.seed(1)
  dates <- seq(as.Date("1940-01-01"), by = "day", length.out = 80 * 365)
  precip <- rgamma(length(dates), shape = 0.6, rate = 0.15)
  pet <- 3 + 2 * sin(2 * pi * as.integer(format(dates, "%j")) / 365)

  for (dist in c("log-logistic", "gev")) {
    v <- suppressWarnings(
      ck_spei(precip, pet, dates, scale = 3, distribution = dist)$value)
    v <- v[is.finite(v)]
    expect_gt(length(v), 500)
    expect_lt(abs(mean(v)), 0.15, label = paste("SPEI", dist, "mean"))
    expect_lt(abs(sd(v) - 1), 0.15, label = paste("SPEI", dist, "sd"))
  }
  for (dist in c("gamma", "pearsonIII")) {
    v <- ck_spi(precip, dates, scale = 3, distribution = dist)$value
    v <- v[is.finite(v)]
    expect_lt(abs(mean(v)), 0.15, label = paste("SPI", dist, "mean"))
    expect_lt(abs(sd(v) - 1), 0.15, label = paste("SPI", dist, "sd"))
  }
})

test_that("SPI and SPEI stay within the documented bounds and keep their order", {
  bound <- stats::qnorm(0.999)
  set.seed(8)
  total <- stats::rgamma(480, 4, scale = 15)
  total[480] <- 5000 # this outlier gave 5.3 before
  d <- monthly_rain(total)
  dry <- 0 * d$x
  runs <- suppressWarnings(list(
    ck_spi(d$x, d$dates, 1), ck_spi(d$x, d$dates, 1, "pearsonIII"),
    ck_spei(d$x, dry, d$dates, 1), ck_spei(d$x, dry, d$dates, 1, "gev")
  ))
  for (r in runs) {
    expect_lte(max(abs(r$value)), bound)
    for (m in 1:12) {
      i <- seq(m, 480, 12)
      expect_false(is.unsorted(r$value[i][order(total[i])]))
    }
  }
  expect_equal(runs[[1]]$value[480], bound)
})

test_that("a record too short to fit is an error", {
  d <- monthly_rain(1:24)
  expect_error(ck_spi(d$x, d$dates, 1), "at least 3")
  expect_error(ck_spei(d$x, 0 * d$x, d$dates, 1), "at least 3")
  # GEV has three parameters and needs a fourth value
  d <- monthly_rain(stats::rgamma(36, 2))
  expect_equal(nrow(ck_spi(d$x, d$dates, 1)), 36)
  expect_error(ck_spei(d$x, 0 * d$x, d$dates, 1, "gev"), "at least 4")
})

test_that("a fractional number of months is an error", {
  d <- seq(as.Date("1991-01-01"), as.Date("1996-12-31"), by = "day")
  p <- rep(c(0, 4, 9), length.out = length(d))
  expect_error(ck_spi(p, d, scale = 2.7), "whole number")
  expect_error(ck_spei(p, p / 2, d, scale = 2.7), "whole number")
  expect_error(ck_spi(p, d, scale = NA_real_), "whole number")
})

test_that("GEV values beyond the fitted bound are extreme, not zero", {
  # GEV fitted by hand: L-moments as mean differences over all pairs and
  # triples, and the exact equation for the shape (Hosking 1990)
  gev_cdf <- function(x) {
    pairs <- utils::combn(sort(x), 2)
    triples <- utils::combn(sort(x), 3)
    l2 <- mean(pairs[2, ] - pairs[1, ]) / 2
    l3 <- mean(triples[3, ] - 2 * triples[2, ] + triples[1, ]) / 3
    k <- stats::uniroot(function(k) 2 * (1 - 3^-k) / (1 - 2^-k) - 3 - l3 / l2,
                        c(0.01, 3), tol = 1e-10)$root
    a <- l2 * k / ((1 - 2^-k) * gamma(1 + k))
    u <- mean(x) - a * (1 - gamma(1 + k)) / k
    list(cdf = exp(-pmax(1 - k * (x - u) / a, 0)^(1 / k)), bound = u + a / k)
  }
  # The fitted upper bound, about 80 mm, is below the wettest January
  january <- c(18, 24, 38, 43, 47, 50, 53, 58, 59, 60, 62, 63, 64, 66, 84)
  hand <- gev_cdf(january)
  expect_lt(hand$bound, 84)
  set.seed(6)
  total <- stats::runif(180, 40, 80)
  total[seq(1, 180, 12)] <- january
  d <- monthly_rain(total)
  index <- function(sign) {
    # A dry bound is the mirror image: the water balance is -total
    zero <- 0 * d$x
    r <- suppressWarnings(
      if (sign > 0) ck_spei(d$x, zero, d$dates, 1, "gev") else
        ck_spei(zero, d$x, d$dates, 1, "gev")
    )
    r$value[format(r$period, "%m") == "01"]
  }
  wet <- index(1)
  expect_equal(wet[15], stats::qnorm(0.999)) # was 0
  # Hosking's approximation to the shape is good to about 0.01 here
  expect_lt(max(abs(wet - stats::qnorm(pmin(pmax(hand$cdf, 0.001), 0.999)))), 0.05)
  expect_false(is.unsorted(wet))
  expect_false(is.unsorted(rev(index(-1))))
  # The log-logistic has bounds too
  r <- ck_spei(d$x, 0 * d$x, d$dates, 1)
  expect_false(is.unsorted(r$value[format(r$period, "%m") == "01"]))
})

test_that("negatively skewed water balances are fitted, not dropped", {
  # Before 0.2.3 the log-logistic fit required L-skewness > 0 and returned
  # NA for the whole month otherwise. The generalised logistic form covers
  # -1 < tau3 < 1.
  set.seed(11)
  x <- 5 - rlnorm(500, 0, 0.6)   # L-skewness about -0.3
  z <- climatekit:::.loglogistic_to_normal(x)
  expect_true(all(is.finite(z)))
  expect_lt(abs(mean(z)), 0.05)
  expect_lt(abs(sd(z) - 1), 0.05)
  expect_true(all(diff(z[order(x)]) >= 0))
})

test_that("the generalised logistic form matches the log-logistic one when tau3 > 0", {
  # Vicente-Serrano et al. (2010): F(x) = 1 / (1 + ((x - xi) / alpha)^-beta)
  # with beta = 1 / tau3 and alpha, xi from the gamma-function identities
  set.seed(3)
  x <- 2 + rlnorm(300, 0, 0.5)
  xs <- sort(x)
  n <- length(xs); r <- seq_len(n)
  b0 <- mean(xs); b1 <- sum((r - 1) / (n - 1) * xs) / n
  b2 <- sum((r - 1) * (r - 2) / ((n - 1) * (n - 2)) * xs) / n
  l1 <- b0; l2 <- 2 * b1 - b0; t3 <- (6 * b2 - 6 * b1 + b0) / l2
  beta <- 1 / t3
  g <- gamma(1 + 1 / beta) * gamma(1 - 1 / beta)
  alpha <- l2 * beta / g
  xi <- l1 - alpha * g
  a <- (x - xi) / alpha
  cdf <- ifelse(a <= 0, 0.001, 1 / (1 + a^(-beta)))
  cdf <- pmin(pmax(cdf, 0.001), 0.999)
  expect_equal(as.numeric(climatekit:::.loglogistic_to_normal(x)),
               stats::qnorm(cdf), tolerance = 1e-10)
})

test_that("extraterrestrial radiation is correct at the poles and in FAO-56", {
  ra <- function(lat, d) {
    climatekit:::.extraterrestrial_radiation(
      lat, as.integer(format(as.Date(d), "%j"))) * 2.45
  }
  # FAO-56 Example 8: 3 September at 20 S -> 32.2 MJ/m2/day
  expect_equal(ra(-20, "2001-09-03"), 32.2, tolerance = 0.01)

  # Ra is a radiation flux and can never be negative. Before v0.2.2 the
  # polar branch was chosen by hemisphere, giving -47.75 at 80 N in December.
  for (lat in c(-89, -80, -70, 0, 70, 80, 89)) {
    for (d in c("2001-03-21", "2001-06-21", "2001-09-21", "2001-12-21")) {
      expect_gte(ra(lat, d), 0)
    }
  }
  # Polar night at both poles gives exactly zero; polar day gives a maximum
  expect_equal(ra(80, "2001-12-21"), 0)
  expect_equal(ra(-80, "2001-06-21"), 0)
  expect_gt(ra(-80, "2001-12-21"), 40)
  expect_gt(ra(80, "2001-06-21"), 40)

  # and ETo stays physical rather than reaching millions of mm/day
  eto <- ck_pet_pm(tmin = -30, tmax = -20, lat = 80,
                   dates = as.Date("2001-12-21"))$value
  expect_lt(eto, 5)
  expect_gte(eto, 0)
})

test_that("evapotranspiration comes back in the caller's row order", {
  x <- lapply(fake_climate(), `[`, c(200, 10, 90, 10))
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

test_that("a day with a missing input has no evapotranspiration", {
  dates <- as.Date("2024-07-01") + 0:4
  tmin <- c(15, NA, 14, 15, 15)
  tmax <- c(30, 32, 28, NA, 30)
  gap <- c(FALSE, TRUE, FALSE, TRUE, FALSE)
  pm <- ck_pet_pm(tmin, tmax, 45, dates)$value
  expect_identical(is.na(pm), gap) # was 0 mm
  expect_true(all(pm[!gap] > 4))
  expect_identical(is.na(ck_pet(tmin, tmax, 45, dates)$value), gap)
  ok <- rep(15, 5)
  one_na <- c(2, NA, 2, 2, 2)
  expect_true(is.na(ck_pet_pm(ok, ok + 15, 45, dates, wind = one_na)$value[2]))
  expect_true(is.na(ck_pet_pm(ok, ok + 15, 45, dates, rs = 10 * one_na)$value[2]))
  # A total below zero, on a clear still winter day, is still 0
  expect_equal(ck_pet_pm(-20, -5, 60, as.Date("2024-01-01"), wind = 0)$value, 0)
})

test_that("months beyond the limit of the fit are counted in a warning", {
  # The Pearson III fitted to a skewed sample starts above its lowest values,
  # which are then at the floor however ordinary they are
  set.seed(3)
  total <- stats::rgamma(480, 1, scale = 40)
  d <- monthly_rain(total)
  n <- 0
  for (m in 1:12) {
    z <- climatekit:::.pearson3_to_normal(total[seq(m, 480, 12)])
    expect_gte(sum(z == stats::qnorm(0.001)), attr(z, "beyond"))
    n <- n + attr(z, "beyond")
  }
  expect_gt(n, 0)
  expect_warning(r <- ck_spi(d$x, d$dates, 1, "pearsonIII"),
                 paste("does not reach", n, "of the 480 months"))
  expect_null(attributes(r$value))
  expect_silent(ck_spi(d$x, d$dates, 1)) # the gamma starts at zero
})

test_that("Pearson III tails are near nominal in 40-year records", {
  # By the method of moments, 1.3 per cent of months were at -2 or below and
  # 2.6 at 2 or above; 2.3 is right
  set.seed(2)
  z <- replicate(1500, {
    as.numeric(climatekit:::.pearson3_to_normal(stats::rgamma(40, 3)))
  })
  expect_gt(mean(z <= -2), 0.018)
  expect_lt(mean(z >= 2), 0.023)
})

test_that("the sky does not warm the ground on dark days", {
  # Polar night at 70 N, worked by hand from FAO-56 Eq. 6 with Rs = 0 and the ratio
  # for dense cloud, 0.33: Rnl = sigma * mean(T^4) * (0.34 - 0.14 * sqrt(ea)) * 0.0955
  tmin <- -5; tmax <- 0; tmean <- -2.5
  e0 <- function(t) 0.6108 * exp(17.27 * t / (t + 237.3))
  rnl <- 4.903e-9 * (273.16^4 + 268.16^4) / 2 * (0.34 - 0.14 * sqrt(e0(tmin))) * (1.35 * 0.33 - 0.35)
  expect_gt(rnl, 0)
  delta <- 4098 * e0(tmean) / (tmean + 237.3)^2
  gamma <- 0.000665 * 101.3
  wanted <- (0.408 * delta * -rnl + gamma * 900 / (tmean + 273) * 2 * ((e0(tmin) + e0(tmax)) / 2 - e0(tmin))) /
    (delta + gamma * (1 + 0.34 * 2))
  got <- ck_pet_pm(tmin, tmax, lat = 70, dates = as.Date("2024-01-15"))
  expect_equal(got$value, wanted, tolerance = 1e-3)
  # A dark winter day in London with measured radiation. Without the limit: 0.47
  dark <- ck_pet_pm(7, 9, lat = 51.5, dates = as.Date("2024-01-15"), rs = 0.4)
  expect_lt(dark$value, 0.2)
})

test_that("functions that need the hemisphere say which one they take", {
  rlang::reset_message_verbosity("climatekit_north")
  dates <- seq(as.Date("2020-01-01"), as.Date("2020-12-31"), by = "day")
  tavg <- 10 - 10 * cos(2 * pi * seq_along(dates) / 366)
  expect_message(ck_winkler(tavg, dates), "northern hemisphere")
  expect_no_message(ck_winkler(tavg, dates, lat = -34))
})
