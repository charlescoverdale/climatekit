# Every index against its published definition, written out again in base R.
# The package gets the untidy version of a record (gaps, absent rows, rows
# out of order); the definition is worked out on the full calendar.

days <- seq(as.Date("1961-01-01"), as.Date("1972-12-31"), by = "day")
year <- as.integer(format(days, "%Y"))
month <- format(days, "%Y-%m")
doy <- as.integer(format(days, "%j"))
last_ref <- 1970L

record <- local({
  set.seed(42)
  n <- length(days)
  noise <- function(sd) {
    as.numeric(stats::arima.sim(list(ar = 0.75), n, sd = sd))
  }
  wave <- -cos(2 * pi * (doy - 20) / 365.25)
  tmax <- 14 + 12 * wave + noise(2.6)
  tmin <- tmax - 6 - stats::rexp(n, 0.4)
  rain <- ifelse(stats::runif(n) < 0.35, stats::rgamma(n, 0.7, scale = 12), 0)
  gone <- c(sample(n, 45), which(month == "1968-03"))
  tmax[gone] <- NA
  tmin[gone] <- NA
  rain[gone] <- NA
  data.frame(days, tmax, tmin, rain, gone = seq_len(n) %in% gone)
})
tmax <- record$tmax
tmin <- record$tmin
rain <- record$rain
tavg <- (tmin + tmax) / 2

# Half of the missing days become absent rows, and the rest are shuffled
messy <- local({
  set.seed(7)
  absent <- record$gone & stats::runif(nrow(record)) < 0.5
  absent[c(1, nrow(record))] <- FALSE
  sample(which(!absent))
})
dates <- days[messy]
on <- function(x) x[messy]

# A month fails with more than 3 missing days; a year with more than 15, or
# with a month that fails (Zhang et al. 2011; climdex.pcic)
fails <- function(ok, period) {
  by_month <- tapply(!ok, month, sum) > 3
  if (period == "monthly") return(as.vector(by_month))
  bad <- tapply(by_month, substr(names(by_month), 1, 4), any)
  as.vector(tapply(!ok, year, sum) > 15 | bad)
}
define <- function(x, fun, period = "annual", ok = !is.na(x)) {
  out <- as.vector(tapply(x, if (period == "annual") year else month, fun))
  out[fails(ok, period)] <- NA
  as.numeric(out)
}
agrees <- function(result, expected) {
  testthat::expect_equal(result$value, expected, tolerance = 1e-10)
  testthat::expect_false(is.unsorted(result$period))
  # Guard against a comparison of nothing with nothing
  testthat::expect_gt(sum(!is.na(expected)), length(expected) / 2)
}
total <- function(x) sum(x, na.rm = TRUE)

test_that("counts, extremes and totals follow the ETCCDI definitions", {
  for (p in c("annual", "monthly")) {
    agrees(ck_frost_days(on(tmin), dates, p), define(tmin < 0, total, p))
    agrees(ck_ice_days(on(tmax), dates, p), define(tmax < 0, total, p))
    agrees(ck_summer_days(on(tmax), dates, p), define(tmax > 25, total, p))
    agrees(ck_tropical_nights(on(tmin), dates, p),
           define(tmin > 20, total, p))
    top <- function(x) if (all(is.na(x))) NA else max(x, na.rm = TRUE)
    low <- function(x) -top(-x)
    agrees(ck_txx(on(tmax), dates, p), define(tmax, top, p))
    agrees(ck_txn(on(tmax), dates, p), define(tmax, low, p))
    agrees(ck_tnx(on(tmin), dates, p), define(tmin, top, p))
    agrees(ck_tnn(on(tmin), dates, p), define(tmin, low, p))
    agrees(ck_diurnal_range(on(tmin), on(tmax), dates, p),
           define(tmax - tmin, function(x) mean(x, na.rm = TRUE), p))
    agrees(ck_heating_degree_days(on(tavg), dates, period = p),
           define(ifelse(tavg < 18, 18 - tavg, 0), total, p))
    agrees(ck_cooling_degree_days(on(tavg), dates, base = 15, period = p),
           define(ifelse(tavg > 15, tavg - 15, 0), total, p))
    agrees(ck_growing_degree_days(on(tavg), dates, period = p),
           define(ifelse(tavg > 10, tavg - 10, 0), total, p))
    agrees(ck_max_1day_precip(on(rain), dates, p), define(rain, top, p))
    agrees(ck_heavy_precip(on(rain), dates, period = p),
           define(rain >= 10, total, p))
    agrees(ck_very_heavy_precip(on(rain), dates, period = p),
           define(rain >= 20, total, p))
    agrees(ck_total_precip(on(rain), dates, p),
           define(ifelse(rain >= 1, rain, 0), total, p))
    agrees(ck_precip_intensity(on(rain), dates, p),
           define(rain, function(x) mean(x[!is.na(x) & x >= 1]), p))
    five <- vapply(seq_along(days), function(i) {
      if (i < 5) NA_real_ else sum(rain[(i - 4):i])
    }, numeric(1))
    agrees(ck_max_5day_precip(on(rain), dates, p),
           define(five, top, p, ok = !is.na(rain)))
  }
})

test_that("very wet days follow the wet-day percentile of the reference", {
  for (q in c(0.95, 0.99)) {
    wet <- rain[!is.na(rain) & rain >= 1 & year <= last_ref]
    cut <- stats::quantile(wet, q, type = 8, names = FALSE)
    f <- if (q == 0.95) ck_r95p else ck_r99p
    agrees(f(on(rain), dates, 1961, last_ref),
           define(ifelse(rain > cut, rain, 0), total))
  }
})

# Longest run of days, counted one day at a time, for the year it ends in
runs_ending <- function(cond) {
  len <- integer(length(cond))
  for (i in seq_along(cond)) {
    if (isTRUE(cond[i])) len[i] <- 1L + if (i > 1) len[i - 1] else 0L
  }
  ends <- len > 0 & c(len[-1] == 0, TRUE)
  ifelse(ends, len, 0)
}
test_that("consecutive dry and wet days count whole spells", {
  agrees(ck_dry_days(on(rain), dates),
         define(runs_ending(rain < 1), max, ok = !is.na(rain)))
  agrees(ck_wet_days(on(rain), dates),
         define(runs_ending(rain >= 1), max, ok = !is.na(rain)))
})

# Percentile of the five (or 15) calendar days centred on each day, 29
# February taking the threshold of 28 February
calendar_threshold <- function(x, q, window = 5) {
  md <- format(days, "%m-%d")
  cal <- unique(md[year == 1961])
  thr <- vapply(seq_along(cal), function(k) {
    half <- (window - 1) / 2
    near <- cal[((k - half - 1):(k + half - 1)) %% 365 + 1]
    stats::quantile(x[year <= last_ref & md %in% near], q, type = 8,
                    na.rm = TRUE, names = FALSE)
  }, numeric(1))
  thr[match(ifelse(md == "02-29", "02-28", md), cal)]
}
in_runs <- function(cond, n) {
  cond <- cond %in% TRUE
  r <- rle(cond)
  rep(r$values & r$lengths >= n, r$lengths)
}

test_that("percentile days and spell durations follow ETCCDI", {
  hot <- tmax > calendar_threshold(tmax, 0.9)
  cool <- tmax < calendar_threshold(tmax, 0.1)
  warm <- tmin > calendar_threshold(tmin, 0.9)
  cold <- tmin < calendar_threshold(tmin, 0.1)
  share <- function(x) 100 * mean(x, na.rm = TRUE)
  ref <- list(ref_start = 1961, ref_end = last_ref)
  for (p in c("annual", "monthly")) {
    run <- function(f, x) do.call(f, c(list(on(x), dates, period = p), ref))
    agrees(run(ck_tx90p, tmax), define(hot, share, p))
    agrees(run(ck_tx10p, tmax), define(cool, share, p))
    agrees(run(ck_tn90p, tmin), define(warm, share, p))
    agrees(run(ck_tn10p, tmin), define(cold, share, p))
  }
  # RClimDex manual, Appendix C: a spell counts in the year in which it ends
  whole_spells <- function(cond) {
    len <- runs_ending(cond)
    ifelse(len >= 6, len, 0)
  }
  agrees(ck_wsdi(on(tmax), dates, 1961, last_ref),
         define(whole_spells(hot), sum, ok = !is.na(hot)))
  agrees(ck_csdi(on(tmin), dates, 1961, last_ref),
         define(whole_spells(cold), sum, ok = !is.na(cold)))
  whole <- stats::quantile(tmax, 0.9, type = 8, na.rm = TRUE)
  agrees(ck_warm_spell(on(tmax), dates),
         define(in_runs(tmax > whole, 6), sum, ok = !is.na(tmax)))
})

test_that("the bootstrap leaves each base year out in turn", {
  # Zhang et al. (2005): in the base period, a year is judged against
  # thresholds in which another year stands in for it, averaged over them
  md <- format(days, "%m-%d")
  cal <- unique(md[year == 1961])
  key <- match(ifelse(md == "02-29", "02-28", md), cal)
  base <- year <= last_ref & md != "02-29"
  y <- 1964L
  tried <- vapply(setdiff(1961:last_ref, y), function(w) {
    thr <- vapply(seq_along(cal), function(k) {
      near <- base & key %in% (((k - 3):(k + 1)) %% 365 + 1)
      stats::quantile(c(tmax[near & year != y], tmax[near & year == w]), 0.9,
                      type = 8, na.rm = TRUE, names = FALSE)
    }, numeric(1))
    mean(tmax[year == y] > thr[key[year == y]], na.rm = TRUE)
  }, numeric(1))
  r <- ck_tx90p(on(tmax), dates, 1961, last_ref, bootstrap = TRUE)
  expect_equal(r$value[r$period == as.Date("1964-01-01")], 100 * mean(tried))
})

test_that("heatwaves and cold waves follow the climpact user guide", {
  # Appendix D.1: thresholds from a 15-day window; events of three days or
  # more; the extended summer of the hemisphere; days before the season are
  # left out, and so are days more than 14 after it ends
  waves <- function(x, thr, sign, first, last, whole_year) {
    beyond <- sign * (x - thr)
    hit <- in_runs(beyond > 0, 3)
    start <- which(hit & !c(FALSE, hit[-length(hit)]))
    end <- which(hit & !c(hit[-1], FALSE))
    lapply(seq_along(first), function(s) {
      season <- days >= first[s] & days <= last[s]
      if (sum(season & !is.na(beyond)) < last[s] - first[s] + 1 - 15) {
        return(rep(NA_real_, 7))
      }
      k <- if (whole_year) {
        which(season[start])
      } else {
        which(days[start] <= last[s] & days[end] >= first[s])
      }
      if (!length(k)) return(c(0, 0, NA, NA, NA, NA, NA))
      ev <- lapply(k, function(i) {
        i <- start[i]:end[i]
        if (whole_year) i else i[days[i] >= first[s] & days[i] <= last[s] + 14]
      })
      mean_of <- vapply(ev, function(i) mean(x[i]), numeric(1))
      worst <- ev[[which.max(sign * mean_of)]]
      c(length(ev), length(unlist(ev)), max(lengths(ev)),
        mean(beyond[unlist(ev)]), max(beyond[unlist(ev)]), mean(mean_of),
        sign * max(sign * x[worst]))
    })
  }
  check <- function(x, q, sign, f, from, to, ...) {
    y <- 1960:1972
    first <- as.Date(paste0(y, from))
    last <- as.Date(paste0(y + (to < from), to))
    keep <- last >= days[1] & first <= days[length(days)]
    whole_year <- identical(list(...), list(season = "calendar"))
    want <- do.call(rbind, waves(x, calendar_threshold(x, q, 15), sign,
                                 first[keep], last[keep], whole_year))
    get <- function(g, ...) g(on(x), dates, 1961, last_ref, ...)
    expect_equal(get(f[[1]], ...)$period, first[keep])
    got <- cbind(get(f[[1]], ...)$value, get(f[[2]], ...)$value,
                 get(f[[3]], ...)$value,
                 get(f[[4]], ..., mode = "excess")$value,
                 get(f[[5]], ..., mode = "excess")$value,
                 get(f[[4]], ...)$value, get(f[[5]], ...)$value)
    expect_equal(got, want, tolerance = 1e-10)
    expect_gt(sum(want[, 1], na.rm = TRUE), 5)
  }
  hot <- list(ck_hwn, ck_hwf, ck_hwd, ck_hwm, ck_hwa)
  cold <- list(ck_cwn, ck_cwf, ck_cwd, ck_cwm, ck_cwa)
  check(tmax, 0.9, 1, hot, "-05-01", "-09-30", lat = 51)
  check(tmax, 0.9, 1, hot, "-11-01", "-03-31", lat = -35)
  check(tmin, 0.1, -1, cold, "-11-01", "-03-31", lat = 51)
  check(tmin, 0.1, -1, cold, "-05-01", "-09-30", lat = -35)
  check(tmax, 0.9, 1, hot, "-01-01", "-12-31", season = "calendar")
  check(tmin, 0.1, -1, cold, "-01-01", "-12-31", season = "calendar")
})

test_that("the Excess Heat Factor follows Nairn and Fawcett", {
  t95 <- stats::quantile(tavg[year <= last_ref], 0.95, type = 8,
                         na.rm = TRUE, names = FALSE)
  ehf <- vapply(seq_along(days), function(i) {
    if (i < 33) return(NA_real_)
    three <- mean(tavg[(i - 2):i])
    before <- mean(tavg[(i - 32):(i - 3)], na.rm = TRUE)
    (three - t95) * max(1, three - before)
  }, numeric(1))
  summarise <- function(f) {
    out <- as.vector(tapply(ehf, year, f))
    out[as.vector(tapply(is.na(ehf), year, sum)) > 15] <- NA
    out
  }
  get <- function(s) ck_ehf(on(tmax), on(tmin), dates, 1961, last_ref, stat = s)
  agrees(get("max"), summarise(function(x) max(x, na.rm = TRUE)))
  agrees(get("n_positive"), summarise(function(x) sum(x > 0, na.rm = TRUE)))
  agrees(get("sum_positive"),
         summarise(function(x) sum(x[!is.na(x) & x > 0])))
})

test_that("season indices use the right months in each hemisphere", {
  ok <- tapply(is.na(tavg), month, sum) <= 3
  season <- function(x, months, first, south) {
    vapply(1961:1972, function(y) {
      want <- sprintf("%d-%02d", if (south) y + (months < first) else y,
                      months)
      if (!all(want %in% names(ok)) || !all(ok[want])) return(NA_real_)
      sum(x[month %in% want], na.rm = TRUE)
    }, numeric(1))
  }
  over10 <- pmax(tavg - 10, 0)
  heat <- pmax((tavg - 10 + tmax - 10) / 2, 0)
  agrees(ck_winkler(on(tavg), dates), season(over10, 4:10, 4, FALSE))
  agrees(ck_winkler(on(tavg), dates, lat = -35),
         season(over10, c(10:12, 1:4), 10, TRUE))
  agrees(ck_huglin(on(tmin), on(tmax), dates, lat = 45),
         1.04 * season(heat, 4:9, 4, FALSE))
  agrees(ck_huglin(on(tmin), on(tmax), dates, lat = -35),
         season(heat, c(10:12, 1:3), 10, TRUE))
  # Branas: monthly mean temperature times monthly rain, April to August
  monthly <- tapply(tavg, month, mean, na.rm = TRUE) *
    tapply(rain, month, sum, na.rm = TRUE)
  agrees(ck_branas(on(rain), on(tavg), dates),
         season(monthly[month] / as.vector(table(month)[month]), 4:8, 4,
                FALSE))
})

test_that("frost dates are the first of autumn and the last of spring", {
  frost <- !is.na(tmin) & tmin < 0
  pick <- function(keep, f) {
    out <- vapply(1961:1972, function(y) {
      k <- doy[year == y & frost & keep]
      if (length(k)) as.numeric(f(k)) else NA_real_
    }, numeric(1))
    out[fails(!is.na(tmin), "annual")] <- NA
    out
  }
  agrees(ck_first_frost(on(tmin), dates), pick(doy >= 183, min))
  agrees(ck_last_frost(on(tmin), dates), pick(doy < 183, max))
  agrees(ck_first_frost(on(tmin), dates, lat = -35), pick(doy >= 60, min))
  agrees(ck_last_frost(on(tmin), dates, lat = -35), pick(TRUE, max))
})

test_that("growing season length follows ETCCDI", {
  run6 <- function(cond, i) isTRUE(all(cond[i:(i + 5)]))
  gsl <- vapply(1961:1972, function(y) {
    x <- tavg[year == y]
    n <- length(x)
    start <- Find(function(i) run6(x > 5, i), 1:(n - 5))
    if (is.null(start)) return(0)
    july <- which(days[year == y] == as.Date(paste0(y, "-07-01")))
    end <- Find(function(i) run6(x < 5, i), max(start, july):(n - 5))
    (if (is.null(end)) n + 1 else end) - start
  }, numeric(1))
  gsl[fails(!is.na(tavg), "annual")] <- NA
  agrees(ck_growing_season(on(tavg), dates), gsl)
})

# --- Drought ----------------------------------------------------------------

accumulate <- function(x, scale) {
  m <- as.vector(tapply(x, month, sum)) # NA if any day of the month is missing
  vapply(seq_along(m), function(i) {
    if (i < scale) NA_real_ else sum(m[(i - scale + 1):i])
  }, numeric(1))
}
# A record with five missing days, so that each calendar month can be fitted
few_gaps <- local({
  set.seed(9)
  x <- ifelse(stats::runif(length(days)) < 0.08,
              stats::rgamma(length(days), 0.7, scale = 12), 0)
  x[c(40, 700, 1500, 2900, 4000)] <- NA
  x
})
index_by_month <- function(acc, cdf) {
  cal <- rep(1:12, length.out = length(acc))
  out <- rep(NA_real_, length(acc))
  for (m in 1:12) {
    k <- which(cal == m & !is.na(acc))
    out[k] <- stats::qnorm(pmin(pmax(cdf(acc[k]), 0.001), 0.999))
  }
  out[!is.na(acc)]
}

# Sample L-moments from their definition over all pairs and triples
lmom <- function(x) {
  x <- sort(x)
  pairs <- utils::combn(length(x), 2)
  triples <- utils::combn(length(x), 3)
  c(mean(x), mean(x[pairs[2, ]] - x[pairs[1, ]]) / 2,
    mean(x[triples[3, ]] - 2 * x[triples[2, ]] + x[triples[1, ]]) / 3)
}

test_that("SPI follows McKee, with Thom's gamma or Pearson III by L-moments", {
  gamma_cdf <- function(x) {
    p <- x[x > 0]
    a <- log(mean(p)) - mean(log(p))
    shape <- (1 + sqrt(1 + 4 * a / 3)) / (4 * a)
    dry <- mean(x == 0)
    dry + (1 - dry) * stats::pgamma(x, shape, scale = mean(p) / shape)
  }
  # The shape whose L-skewness is that of the sample. The L-skewness of a
  # gamma is 6 I(1/3; a, 2a) - 3 (Hosking 1990)
  pearson_cdf <- function(x) {
    p <- x[x > 0]
    l <- lmom(p)
    t3 <- l[3] / l[2]
    shape <- stats::uniroot(function(a) {
      6 * stats::pbeta(1 / 3, a, 2 * a) - 3 - abs(t3)
    }, c(1e-3, 1e5), tol = 1e-10)$root
    scale <- l[2] * sqrt(pi) * exp(lgamma(shape) - lgamma(shape + 0.5))
    y <- shape + sign(t3) * (x - l[1]) / scale
    f <- stats::pgamma(y, shape, lower.tail = t3 > 0)
    dry <- mean(x == 0)
    ifelse(x > 0, dry + (1 - dry) * f, dry)
  }
  shuffled <- rev(seq_along(days))
  for (scale in c(1, 3)) {
    acc <- accumulate(few_gaps, scale)
    r <- ck_spi(few_gaps[shuffled], days[shuffled], scale)
    expect_equal(r$value, index_by_month(acc, gamma_cdf), tolerance = 1e-8)
    r <- suppressWarnings(ck_spi(few_gaps[shuffled], days[shuffled], scale,
                                 distribution = "pearsonIII"))
    # The package's formula for the shape is accurate to 3e-5
    expect_equal(r$value, index_by_month(acc, pearson_cdf), tolerance = 1e-4)
  }
})

test_that("SPEI follows Vicente-Serrano, and the GEV by L-moments", {
  # Hosking (1990), generalised logistic
  logistic_cdf <- function(x) {
    l <- lmom(x)
    k <- -l[3] / l[2]
    a <- l[2] * sin(k * pi) / (k * pi)
    xi <- l[1] - a * (1 / k - pi / sin(k * pi))
    1 / (1 + pmax(1 - k * (x - xi) / a, 0)^(1 / k))
  }
  # Hosking, Wallis and Wood (1985), generalised extreme value
  gev_cdf <- function(x) {
    l <- lmom(x)
    c0 <- 2 / (3 + l[3] / l[2]) - log(2) / log(3)
    k <- 7.8590 * c0 + 2.9554 * c0^2
    a <- l[2] * k / ((1 - 2^-k) * gamma(1 + k))
    xi <- l[1] - a * (1 - gamma(1 + k)) / k
    exp(-pmax(1 - k * (x - xi) / a, 0)^(1 / k))
  }
  pet <- 2 + 1.5 * sin(2 * pi * (doy - 100) / 365)
  shuffled <- rev(seq_along(days))
  acc <- accumulate(few_gaps - pet, 3)
  r <- ck_spei(few_gaps[shuffled], pet[shuffled], days[shuffled], 3)
  expect_equal(r$value, index_by_month(acc, logistic_cdf), tolerance = 1e-6)
  r <- ck_spei(few_gaps[shuffled], pet[shuffled], days[shuffled], 3,
               distribution = "gev")
  expect_equal(r$value, index_by_month(acc, gev_cdf), tolerance = 1e-3)
})

test_that("evapotranspiration reproduces the FAO-56 worked examples", {
  # Allen et al. (1998), example 18: Uccle, Brussels, 6 July. ETo 3.88 mm.
  r <- ck_pet_pm(12.3, 21.5, lat = 50.8, dates = as.Date("2015-07-06"),
                 elev = 100, wind = 2.078, rh_min = 63, rh_max = 84,
                 rs = 22.07)
  expect_equal(round(r$value, 1), 3.9)
  expect_equal(r$value, 3.88, tolerance = 0.005)
  # Example 20: Lyon, 15 July, from temperature alone with wind of 2 m/s.
  # ETo 4.56 mm, or 5.0 mm by Hargreaves.
  july <- as.Date("2015-07-15")
  r <- ck_pet_pm(14.8, 26.6, lat = 45.72, dates = july, elev = 200)
  expect_equal(r$value, 4.56, tolerance = 0.01)
  expect_equal(round(ck_pet(14.8, 26.6, lat = 45.72, dates = july)$value, 1),
               5.0)
})

test_that("evapotranspiration keeps to the limits of FAO-56 chapter 3", {
  # A range of 30 degrees at 35 N gives more radiation than a clear sky by
  # Eq. 50: 8.42 mm, and 9.61 with krs = 0.19, before the limit
  july <- as.Date("2024-07-06")
  clear <- ck_pet_pm(5, 35, lat = 35, dates = july)$value
  expect_equal(clear, 7.50, tolerance = 0.001)
  expect_equal(ck_pet_pm(5, 35, lat = 35, dates = july, krs = 0.19)$value,
               clear)
  # The same with clear-sky radiation given: Eq. 21 to 25 and Eq. 37
  j <- as.integer(format(july, "%j"))
  tilt <- 0.409 * sin(2 * pi / 365 * j - 1.39)
  phi <- 35 * pi / 180
  ws <- acos(-tan(phi) * tan(tilt))
  ra <- 24 * 60 / pi * 0.0820 * (1 + 0.033 * cos(2 * pi / 365 * j)) *
    (ws * sin(phi) * sin(tilt) + cos(phi) * cos(tilt) * sin(ws))
  expect_equal(ck_pet_pm(5, 35, lat = 35, dates = july, rs = 0.75 * ra)$value,
               clear)
  # "u2 should be limited to about u2 >= 0.5 m/s"
  calm <- ck_pet_pm(15, 30, lat = 35, dates = july, wind = 0)$value
  expect_equal(calm, ck_pet_pm(15, 30, lat = 35, dates = july,
                               wind = 0.5)$value) # was 4.39 against 4.72
  # Watts per square metre are not MJ per day
  expect_error(ck_pet_pm(15, 30, lat = 35, dates = july, rs = 255), "0.0864")
})

# --- Comfort ----------------------------------------------------------------

test_that("the heat index reproduces the whole NWS chart", {
  # weather.gov/safety/heat-index, degrees F by relative humidity
  chart <- list(
    `40` = c(80, 81, 83, 85, 88, 91, 94, 97, 101, 105, 109, 114, 119, 124,
             130, 136),
    `45` = c(80, 82, 84, 87, 89, 93, 96, 100, 104, 109, 114, 119, 124, 130,
             137),
    `50` = c(81, 83, 85, 88, 91, 95, 99, 103, 108, 113, 118, 124, 131, 137),
    `55` = c(81, 84, 86, 89, 93, 97, 101, 106, 112, 117, 124, 130, 137),
    `60` = c(82, 84, 88, 91, 95, 100, 105, 110, 116, 123, 129, 137),
    `65` = c(82, 85, 89, 93, 98, 103, 108, 114, 121, 128, 136),
    `70` = c(83, 86, 90, 95, 100, 105, 112, 119, 126, 134),
    `75` = c(84, 88, 92, 97, 103, 109, 116, 124, 132),
    `80` = c(84, 89, 94, 100, 106, 113, 121, 129),
    `85` = c(85, 90, 96, 102, 110, 117, 126, 135),
    `90` = c(86, 91, 98, 105, 113, 122, 131),
    `95` = c(86, 93, 100, 108, 117, 127),
    `100` = c(87, 95, 103, 112, 121, 132)
  )
  t <- 78 + 2 * sequence(lengths(chart))
  rh <- rep(as.numeric(names(chart)), lengths(chart))
  hi <- ck_heat_index((t - 32) * 5 / 9, rh)$value * 9 / 5 + 32
  gap <- abs(hi - unlist(chart, use.names = FALSE))
  expect_lt(max(gap[rh < 95]), 1)
  expect_gt(mean(round(hi) == unlist(chart, use.names = FALSE)), 0.9)
  # The NWS calculator adds up to 1.5 F in air above 85 per cent humidity
  # and near 80 F, which its chart leaves out
  expect_lt(max(gap), 2.3)
  # The NWS calculator's own arithmetic, at 80 F and 100 per cent
  regression <- -42.379 + 2.04901523 * 80 + 1014.333127 -
    0.22475541 * 8000 - 6.83783e-3 * 6400 - 5.481717e-2 * 1e4 +
    1.22874e-3 * 6400 * 100 + 8.5282e-4 * 80 * 1e4 - 1.99e-6 * 6400 * 1e4
  expect_equal(hi[rh == 100 & t == 80],
               regression + (100 - 85) / 10 * (87 - 80) / 5)
})

test_that("wind chill reproduces the NWS chart", {
  # weather.gov/media/safety/windchillchart3.pdf, 40 to -30 F by mph
  chart <- rbind(
    `5` = c(36, 31, 25, 19, 13, 7, 1, -5, -11, -16, -22, -28, -34, -40, -46),
    `10` = c(34, 27, 21, 15, 9, 3, -4, -10, -16, -22, -28, -35, -41, -47, -53),
    `20` = c(30, 24, 17, 11, 4, -2, -9, -15, -22, -29, -35, -42, -48, -55, -61),
    `30` = c(28, 22, 15, 8, 1, -5, -12, -19, -26, -33, -39, -46, -53, -60, -67),
    `45` = c(26, 19, 12, 5, -2, -9, -16, -23, -30, -37, -44, -51, -58, -65,
             -72),
    `60` = c(25, 17, 10, 3, -4, -11, -19, -26, -33, -40, -48, -55, -62, -69,
             -76)
  )
  t <- rep(seq(40, -30, by = -5), each = nrow(chart))
  mph <- rep(as.numeric(rownames(chart)), ncol(chart))
  wc <- ck_wind_chill((t - 32) * 5 / 9, mph * 1.609344)$value * 9 / 5 + 32
  # The chart rounds a formula in F and mph; the metric one has its own
  # rounded coefficients
  expect_lt(max(abs(wc - as.vector(chart))), 0.7)
})

test_that("humidex reproduces the values Environment Canada quotes", {
  expect_equal(round(ck_humidex(c(30, 30), c(15, 25))$value), c(34, 42))
})
