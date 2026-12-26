# Regression tests for faults found by an audit against independent
# calculations. Expected values come from dates counted by hand, published
# definitions and tables, or a reference package where one is installed.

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
  gone <- c(sample(2:2000, 8), which(format(x$dates, "%Y") == "1965"))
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

# Agroclimatic indices -------------------------------------------------------

test_that("the southern Winkler index sums October to April", {
  dates <- audit_dates("1990-01-01", "1992-12-31")
  month <- as.integer(format(dates, "%m"))
  # 20 degrees from October to April and 12 from May to September: 10 and 2
  # degree-days a day above 10
  tavg <- ifelse(month %in% 5:9, 12, 20)
  south <- ck_winkler(tavg, dates, lat = -35)
  oct_to_apr <- as.integer(diff(as.Date(c("1990-10-01", "1991-05-01"))))
  expect_equal(south$value, c(10 * oct_to_apr, 10 * (oct_to_apr + 1), NA))
  # April and October have 61 days, May to September 153
  expect_equal(ck_winkler(tavg, dates)$value, rep(10 * 61 + 2 * 153, 3))
  expect_error(ck_winkler(tavg, dates, lat = c(1, 2)), "lat")
})

test_that("the southern last frost is found up to the end of the year", {
  dates <- audit_dates("1990-01-01", "1991-12-31")
  frosts <- as.Date(c("1990-07-15", "1990-09-20", "1990-10-20", "1990-11-05",
                      "1991-08-01", "1991-12-31"))
  r <- ck_last_frost(ifelse(dates %in% frosts, -1, 6), dates, lat = -35)
  expect_equal(r$date, as.Date(c("1990-11-05", "1991-12-31"))) # was 20 September
  expect_equal(r$value, c(309, 365))
})

test_that("the Huglin coefficient follows the published steps", {
  dates <- audit_dates("2023-04-01", "2023-09-30")
  k <- function(lat) {
    # (20 - 10 + 25 - 10) / 2 = 12.5 a day before the coefficient
    ck_huglin(rep(15, 183), rep(25, 183), dates, lat)$value / (183 * 12.5)
  }
  # ECA&D algorithm document, table for the Huglin index
  expect_equal(vapply(c(0, 35, 40, 41, 42, 43, 44, 45, 46, 47, 48, 49, 50), k, 1),
               c(1, 1, 1, 1.02, 1.02, 1.03, 1.03, 1.04, 1.04, 1.05, 1.05, 1.06, 1.06))
  expect_equal(k(51), 1) # beyond the table: no adjustment
  south <- audit_dates("2023-10-01", "2024-03-31")
  expect_equal(ck_huglin(rep(15, 183), rep(25, 183), south, -45)$value[1],
               183 * 12.5 * 1.04)
})

# Drought indices ------------------------------------------------------------

# Daily series whose calendar-month totals are `total`, all on the first day
monthly_rain <- function(total, from = "1981-01-01") {
  first <- seq(as.Date(from), by = "month", length.out = length(total) + 1L)
  dates <- seq(first[1], first[length(first)] - 1, by = "day")
  x <- numeric(length(dates))
  x[match(first[-length(first)], dates)] <- total
  list(dates = dates, x = x)
}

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

test_that("a missing day of evapotranspiration leaves no SPEI for the month", {
  set.seed(5)
  x <- audit_climate(audit_dates("1981-01-01", "1990-12-31"))
  x$tmin[x$dates == as.Date("1988-07-10")] <- NA
  pet <- ck_pet_pm(x$tmin, x$tmax, 51.5, x$dates)$value
  r <- ck_spei(x$precip, pet, x$dates, scale = 1)
  expect_equal(nrow(r), 119)
  expect_false(as.Date("1988-07-01") %in% r$period)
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
    r <- if (sign > 0) ck_spei(d$x, zero, d$dates, 1, "gev") else
      ck_spei(zero, d$x, d$dates, 1, "gev")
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

test_that("Pearson III treats dry months as the gamma does", {
  set.seed(7)
  total <- ifelse(stats::runif(480) < 0.5, 0, stats::rgamma(480, 0.8, scale = 20))
  d <- monthly_rain(total)
  p3 <- ck_spi(d$x, d$dates, 1, "pearsonIII")$value
  month <- rep(1:12, 40)
  for (m in 1:12) {
    x <- total[month == m]
    dry <- mean(x == 0)
    pos <- x[x > 0]
    # Moments of the wet months only, on the standardised Pearson III
    z <- (x - mean(pos)) / stats::sd(pos)
    shape <- 4 / (mean((pos - mean(pos))^3) / stats::sd(pos)^3)^2
    p <- dry + (1 - dry) * stats::pgamma(shape + sqrt(shape) * z, shape)
    p[x == 0] <- dry
    expect_equal(p3[month == m], stats::qnorm(pmin(pmax(p, 0.001), 0.999)))
  }
  gamma <- ck_spi(d$x, d$dates, 1)$value
  expect_equal(p3[total == 0], gamma[total == 0])
})

test_that("SPI and SPEI stay within the documented bounds and keep their order", {
  bound <- stats::qnorm(0.999)
  set.seed(8)
  total <- stats::rgamma(480, 4, scale = 15)
  total[480] <- 5000 # this outlier gave 5.3 before
  d <- monthly_rain(total)
  dry <- 0 * d$x
  runs <- list(
    ck_spi(d$x, d$dates, 1), ck_spi(d$x, d$dates, 1, "pearsonIII"),
    ck_spei(d$x, dry, d$dates, 1), ck_spei(d$x, dry, d$dates, 1, "gev")
  )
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

# Heat, cold and comfort -----------------------------------------------------

test_that("wind chill is NA on a day with a missing input", {
  # The 2001 North American formula
  formula <- function(t, v) 13.12 + 0.6215 * t - 11.37 * v^0.16 + 0.3965 * t * v^0.16
  r <- ck_wind_chill(c(NA, 15, 0, -5, 0), c(20, 20, 15, NA, 3))$value
  expect_equal(r, c(NA, 15, formula(0, 15), NA, 0)) # was an error
})

test_that("EHF needs all three days of its three-day mean", {
  dates <- audit_dates("1990-01-01", "1991-12-31")
  day <- function(x) dates == as.Date(x)
  mean_t <- rep(20, length(dates))
  mean_t[seq(1, 360, 12)] <- 24 # so that the 95th percentile is above 20
  mean_t[day("1991-07-10")] <- 32
  gap <- mean_t
  gap[day("1991-07-08") | day("1991-07-09")] <- NA
  ehf <- function(x, stat) ck_ehf(x + 5, x - 5, dates, 1990L, 1990L, stat)$value[2]
  # The warm day alone gives a three-day mean of 24, with the two days before
  # it missing it was 32
  t95 <- stats::quantile(mean_t[1:365], 0.95, type = 8, names = FALSE)
  expect_equal(t95, 24)
  expect_equal(ehf(mean_t, "max"), 0)
  expect_equal(ehf(gap, "n_positive"), 0) # was 1
  daily <- climatekit:::.ck_ehf_daily(gap + 5, gap - 5, dates, 1990L, 1990L)
  expect_equal(dates[is.na(daily$t3)][-(1:2)], as.Date("1991-07-08") + 0:3)
})

test_that("EHF says when the record is too short", {
  dates <- audit_dates("1970-01-01", "1970-01-20")
  expect_error(ck_ehf(rep(30, 20), rep(20, 20), dates), "at least 33")
  expect_error(ck_ehf(30, 20, dates[1]), "at least 33")
})

test_that("absolute heatwave magnitude and amplitude follow climpact", {
  # climpact's get.hw.aspects(): HWM is the mean of the event means, HWA the
  # peak of the event with the highest mean
  dates <- audit_dates("1961-01-01", "1964-12-31")
  t <- rep(24, length(dates))
  short <- dates %in% (as.Date("1964-07-01") + 0:2)
  long <- dates %in% (as.Date("1964-08-01") + 0:8)
  t[short] <- c(37, 38, 39)
  t[long] <- c(33, 33, 33, 33, 42, 33, 33, 33, 33)
  one <- function(f, x, ...) f(x, dates, 1961L, 1963L, ...)$value[4]
  expect_equal(one(ck_hwn, t), 2)
  expect_equal(one(ck_hwm, t, mode = "absolute"), mean(c(38, 34))) # was 35
  expect_equal(one(ck_hwa, t, mode = "absolute"), 39)              # was 42
  # The default is measured from the threshold, 24 here, over all event days
  expect_equal(one(ck_hwm, t), mean(c(t[short], t[long]) - 24))
  expect_equal(one(ck_hwa, t), 42 - 24)
  # Cold waves are the mirror image
  expect_equal(one(ck_cwm, -t, mode = "absolute"), -36)
  expect_equal(one(ck_cwa, -t, mode = "absolute"), -39)
  expect_equal(one(ck_cwa, -t), 18)
  for (nm in c("hwm", "hwa", "cwm", "cwa")) {
    expect_match(ck_metadata(nm)$description, "threshold")
  }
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

test_that("spell indices are NA, not 0, when the reference period has no data", {
  x <- audit_climate()
  before <- x$dates < as.Date("1965-01-01")
  x$tmax[before] <- NA
  x$tmin[before] <- NA
  hot <- list(ck_wsdi, ck_hwn, ck_hwf, ck_hwd)
  cold <- list(ck_csdi, ck_cwn, ck_cwf, ck_cwd)
  for (f in hot) {
    expect_true(all(is.na(f(x$tmax, x$dates, 1961L, 1964L)$value))) # was 0
  }
  for (f in cold) {
    expect_true(all(is.na(f(x$tmin, x$dates, 1961L, 1964L)$value)))
  }
})

# Grids, dispatch and trends -------------------------------------------------

audit_grid <- function(values, dates) {
  r <- terra::rast(nrows = 1, ncols = nrow(values), nlyrs = length(dates),
                   xmin = 0, xmax = nrow(values), ymin = 0, ymax = 1)
  terra::values(r) <- values
  r
}

test_that("a missing day in one cell leaves the other cells of a grid alone", {
  skip_if_not_installed("terra")
  dates <- audit_dates("1961-01-01", "1966-12-31")
  x <- t(vapply(1:4, function(i) audit_climate(dates, seed = i)$precip,
                numeric(length(dates))))
  x[1, dates == as.Date("1962-06-10")] <- NA
  x[2, dates == as.Date("1965-02-10")] <- NA
  got <- terra::values(ck_apply_grid(audit_grid(x, dates), ck_spi, dates, scale = 1))
  expect_equal(rowSums(!is.na(got)), c(71, 71, 72, 72)) # was 71, 71, 0, 0
  for (j in 1:4) {
    own <- ck_spi(x[j, ], dates, scale = 1)
    expect_equal(unname(got[j, as.character(own$period)]), own$value,
                 tolerance = 1e-6)
  }
  expect_true(is.na(got[1, "1962-06-01"]) && is.na(got[2, "1965-02-01"]))
})

test_that("a gridded index equals the index of each cell, for every index", {
  skip_if_not_installed("terra")
  skip_on_cran() # slow: every index on every cell, twice
  dates <- audit_dates("1961-01-01", "1964-12-31")
  n <- length(dates)
  # Which indices work on one variable, from the index table
  tab <- as.data.frame(climatekit:::.ck_index_table())
  tab <- tab[tab$args %in% c("tmin,dates", "tmax,dates", "tavg,dates",
                             "precip,dates"), ]
  expect_gt(nrow(tab), 40)
  cells <- lapply(1:4, function(i) audit_climate(dates, seed = i))
  set.seed(9)
  # Gaps in one year only, as SPI needs three complete years of each month
  gaps <- list(100:103, sample(1200:n, 30), integer(0), seq_len(n))
  for (i in seq_len(nrow(tab))) {
    v <- sub(",dates", "", tab$args[i])
    x <- t(vapply(cells, function(cell) {
      if (v == "tavg") (cell$tmin + cell$tmax) / 2 else cell[[v]]
    }, numeric(n)))
    for (j in 1:4) x[j, gaps[[j]]] <- NA
    f <- get(tab$ck_function[i])
    args <- if ("ref_start" %in% names(formals(f))) {
      list(ref_start = 1961L, ref_end = 1964L)
    }
    g <- suppressWarnings(do.call(
      ck_apply_grid, c(list(audit_grid(x, dates), f, dates), args)))
    got <- terra::values(g)
    for (j in 1:3) {
      own <- do.call(f, c(list(x[j, ], dates), args))
      expected <- own$value[match(colnames(got), as.character(own$period))]
      expect_equal(unname(got[j, ]), expected, tolerance = 1e-6,
                   info = paste(tab$index[i], "cell", j))
      expect_true(all(as.character(own$period) %in% colnames(got)))
    }
    expect_true(all(is.na(got[4, ])), info = tab$index[i])
    expect_false(is.unsorted(colnames(got)))
  }
})

test_that("cells keep their place in a grid of any shape", {
  skip_if_not_installed("terra")
  dates <- audit_dates("1961-01-01", "1963-12-31")
  for (shape in list(c(1, 1), c(1, 4), c(3, 1), c(4, 1), c(2, 3))) {
    n <- prod(shape)
    r <- terra::rast(nrows = shape[1], ncols = shape[2], nlyrs = length(dates))
    terra::values(r) <- matrix(seq_len(n), n, length(dates))
    # Cell i has a constant value of i
    g <- terra::values(ck_apply_grid(r, ck_txx, dates))
    expect_equal(unname(g), matrix(as.numeric(seq_len(n)), n, 3)) # was mixed for one column
  }
})

test_that("a cell where the index fails is NA, with one warning", {
  skip_if_not_installed("terra")
  dates <- audit_dates("1961-01-01", "1964-12-31")
  x <- rbind(rep(NA_real_, length(dates)), audit_climate(dates, 1)$precip,
             audit_climate(dates, 2)$precip)
  x[1, 1:400] <- 5 # two Januaries only: too short to fit
  expect_warning(g <- ck_apply_grid(audit_grid(x, dates), ck_spi, dates, scale = 1),
                 "failed in 1 cell")
  got <- terra::values(g)
  expect_equal(rowSums(!is.na(got)), c(0, 48, 48))
  expect_error(ck_apply_grid(audit_grid(x[c(1, 1), ], dates), ck_spi, dates, scale = 1),
               "every cell")
  # One layer per period is impossible if a period repeats
  twice <- function(x, dates) data.frame(period = c(1, 1), value = 1:2)
  expect_error(ck_apply_grid(audit_grid(x, dates), twice, dates), "one row per period")
})

test_that("ck_compute passes on every element that matches an argument", {
  dates <- audit_dates("2001-07-01", "2003-06-30")
  n <- length(dates)
  s <- cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365)
  x <- list(dates = dates, tmin = 10 + 4 * s, tmax = 22 + 6 * s,
            tavg = 8 + 8 * s, precip = rep(2, n), lat = -35,
            wind = rep(6, n), rh_min = rep(20, n), rh_max = rep(50, n),
            rs = 15 + 8 * s, station = "a")
  direct <- list(
    pet_pm = ck_pet_pm(x$tmin, x$tmax, -35, dates, wind = x$wind,
                       rh_min = x$rh_min, rh_max = x$rh_max, rs = x$rs),
    growing_season = ck_growing_season(x$tavg, dates, lat = -35),
    branas = ck_branas(x$precip, x$tavg, dates, lat = -35),
    winkler = ck_winkler(x$tavg, dates, lat = -35),
    last_frost = ck_last_frost(x$tmin - 8, dates, lat = -35)
  )
  for (nm in names(direct)) {
    y <- x
    if (nm == "last_frost") y$tmin <- y$tmin - 8
    expect_equal(ck_compute(y, nm), direct[[nm]], info = nm)
    # A data frame holds lat as a constant column
    expect_equal(ck_compute(as.data.frame(y), nm), direct[[nm]], info = nm)
  }
  # An argument given directly wins, and may supply a required one
  expect_equal(ck_compute(x, "growing_season", lat = 35),
               ck_growing_season(x$tavg, dates, lat = 35))
  expect_equal(ck_compute(x[c("dates", "tmin", "tmax")], "pet", lat = -35),
               ck_pet(x$tmin, x$tmax, -35, dates))
  # Two stations in one table
  y <- as.data.frame(x)
  y$lat[1] <- 40
  expect_error(ck_compute(y, "growing_season"), "lat.*takes one value")
})

test_that("ck_trend refuses two values for one period", {
  a <- data.frame(period = as.Date(paste0(2001:2012, "-01-01")), value = 1:12,
                  index = "txx", unit = "C", station = "a")
  b <- a
  b$value <- b$value + 0.5
  b$station <- "b"
  expect_error(ck_trend(rbind(a, b)), "same period") # S was 276 or 252
  expect_error(ck_trend(rbind(a, b)), "by = ")
  # Each station rises every year: S is the number of pairs
  r <- ck_trend(rbind(a, b), by = "station")
  expect_equal(r$s, c(choose(12, 2), choose(12, 2)))
  expect_equal(ck_trend(rbind(a, b)[24:1, ], by = "station")$s, r$s)
})

# --- Second pass: inputs that were accepted without a word ----------------------

test_that("ck_trend gives Kendall's tau-b when values are tied", {
  y <- c(3, 3, 5, 4, 4, 4, 7, 6, 6, 8, 8, 9)
  r <- ck_trend(y, time = 1991:2002)
  expect_equal(r$tau, cor(1991:2002, y, method = "kendall"))
  # Without ties nothing changes
  y <- c(3, 1, 5, 4, 2, 7, 6, 10, 9, 8, 12, 11)
  r <- ck_trend(y, time = 1991:2002)
  expect_equal(r$tau, cor(1991:2002, y, method = "kendall"))
  expect_true(is.na(ck_trend(rep(0, 12), time = 1991:2002)$tau))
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

test_that("a reference period with few years of data gives one warning", {
  d <- seq(as.Date("1985-01-01"), as.Date("1995-12-31"), by = "day")
  set.seed(1)
  t <- 15 + 10 * sin(2 * pi * as.integer(format(d, "%j")) / 365) +
    rnorm(length(d))
  p <- rgamma(length(d), 0.5, 0.1)
  few <- "data in only 6 of its 30 years"
  expect_warning(ck_tx90p(t, d), few)
  expect_warning(ck_wsdi(t, d), few)
  expect_warning(ck_hwn(t, d), few)
  expect_warning(ck_r95p(p, d), few)
  expect_warning(ck_ehf(t + 5, t - 5, d), few)
  n <- 0L
  withCallingHandlers(ck_tx90p(t, d, bootstrap = TRUE), warning = function(w) {
    n <<- n + 1L
    invokeRestart("muffleWarning")
  })
  expect_identical(n, 1L)
  # A year whose values are all missing is not a year of data
  t[format(d, "%Y") == "1990"] <- NA
  expect_warning(ck_tx90p(t, d), "only 5 of its 30")
  expect_no_warning(ck_tx90p(t, d, ref_start = 1986, ref_end = 1990))
})

test_that("a fractional number of months is an error", {
  d <- seq(as.Date("1991-01-01"), as.Date("1996-12-31"), by = "day")
  p <- rep(c(0, 4, 9), length.out = length(d))
  expect_error(ck_spi(p, d, scale = 2.7), "whole number")
  expect_error(ck_spei(p, p / 2, d, scale = 2.7), "whole number")
  expect_error(ck_spi(p, d, scale = NA_real_), "whole number")
})

test_that("comfort indices of nothing are empty tables", {
  none <- numeric(0)
  for (x in list(ck_wind_chill(none, none), ck_heat_index(none, none),
                 ck_humidex(none, none),
                 ck_fire_danger(none, none, none, none))) {
    expect_identical(dim(x), c(0L, 3L))
  }
})

test_that("ck_apply_grid says a warning once, with the number of cells", {
  skip_if_not_installed("terra")
  d <- seq(as.Date("1985-01-01"), as.Date("1995-12-31"), by = "day")
  set.seed(1)
  r <- terra::rast(nrows = 2, ncols = 2, nlyrs = length(d))
  terra::values(r) <- matrix(rnorm(4 * length(d), 15, 5), nrow = 4)
  said <- character(0)
  withCallingHandlers(ck_apply_grid(r, ck_tx90p, d), warning = function(w) {
    said <<- c(said, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  expect_length(said, 1L)
  expect_match(said, "In 4 cells: The reference period")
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
    expect_error(ck_hwn(x, d, 1961, 1962, min_spell = bad), "whole number")
    expect_error(ck_cwa(x, d, 1961, 1962, min_spell = bad), "whole number")
    expect_error(ck_wsdi(x, d, 1961, 1962, min_spell = bad), "whole number")
    expect_error(ck_csdi(x, d, 1961, 1962, min_spell = bad), "whole number")
  }
  expect_error(ck_tx90p(x, d, 1962, 1961), "must not be after")
  expect_error(ck_r95p(x, d, NA, 1962), "single number")
  expect_error(ck_ehf(x, x, d, "1961", 1962), "single number")
})
