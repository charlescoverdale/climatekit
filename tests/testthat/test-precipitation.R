test_that("ck_dry_days finds max consecutive dry days", {
  local_ignore_missing()
  dates <- as.Date("2024-01-01") + 0:9
  precip <- c(0, 0, 5, 0, 0, 0, 2, 0, 0, 0)
  result <- ck_dry_days(precip, dates)
  expect_equal(result$value, 3)
  expect_equal(result$index, "dry_days")
})

test_that("ck_wet_days finds max consecutive wet days", {
  local_ignore_missing()
  dates <- as.Date("2024-01-01") + 0:9
  precip <- c(5, 3, 0, 2, 8, 1, 0, 0, 4, 6)
  result <- ck_wet_days(precip, dates)
  expect_equal(result$value, 3)
})

test_that("ck_dry_days with custom threshold", {
  local_ignore_missing()
  dates <- as.Date("2024-01-01") + 0:4
  precip <- c(0.5, 0.3, 0.8, 2, 0.1)
  result <- ck_dry_days(precip, dates, threshold = 1)
  expect_equal(result$value, 3)
})

test_that("ck_total_precip sums correctly", {
  dates <- seq(as.Date("2023-01-01"), as.Date("2023-12-31"), by = "day")
  precip <- rep(0, length(dates))
  precip[c(2, 3, 5)] <- c(5, 3, 8)
  result <- ck_total_precip(precip, dates)
  expect_equal(result$value, 16)
  expect_equal(result$unit, "mm")
})

test_that("ck_heavy_precip counts correctly", {
  local_ignore_missing()
  dates <- as.Date("2024-01-01") + 0:4
  precip <- c(0, 5, 12, 0, 15)
  result <- ck_heavy_precip(precip, dates, threshold = 10)
  expect_equal(result$value, 2)
})

test_that("ck_very_heavy_precip counts correctly", {
  local_ignore_missing()
  dates <- as.Date("2024-01-01") + 0:4
  precip <- c(0, 5, 22, 0, 25)
  result <- ck_very_heavy_precip(precip, dates, threshold = 20)
  expect_equal(result$value, 2)
})

test_that("ck_max_1day_precip returns max", {
  local_ignore_missing()
  dates <- as.Date("2024-01-01") + 0:4
  precip <- c(0, 5, 22, 0, 15)
  result <- ck_max_1day_precip(precip, dates)
  expect_equal(result$value, 22)
})

test_that("ck_max_5day_precip returns max rolling sum", {
  local_ignore_missing()
  dates <- as.Date("2024-01-01") + 0:9
  precip <- c(0, 1, 2, 3, 4, 10, 0, 0, 0, 0)
  result <- ck_max_5day_precip(precip, dates)
  # 1+2+3+4+10 = 20 or 2+3+4+10+0 = 19, max is 20
  expect_equal(result$value, 20)
})

test_that("ck_max_5day_precip with fewer than 5 days", {
  # A five-day maximum is undefined on three days. Up to v0.2.1 this
  # returned the three-day sum (16) as though it were an Rx5day value.
  dates <- as.Date("2024-01-01") + 0:2
  precip <- c(5, 3, 8)
  result <- ck_max_5day_precip(precip, dates)
  expect_true(is.na(result$value))
})

test_that("ck_precip_intensity computes mean of wet days", {
  local_ignore_missing()
  dates <- as.Date("2024-01-01") + 0:4
  precip <- c(0, 5, 0, 15, 0)
  result <- ck_precip_intensity(precip, dates)
  expect_equal(result$value, 10)
  expect_equal(result$unit, "mm/day")
})

test_that("ck_precip_intensity returns 0 when no wet days", {
  local_ignore_missing()
  dates <- as.Date("2024-01-01") + 0:4
  precip <- c(0, 0.5, 0, 0.3, 0)
  result <- ck_precip_intensity(precip, dates)
  expect_equal(result$value, 0)
})

test_that("monthly aggregation works for precipitation", {
  dates <- seq(as.Date("2024-01-01"), as.Date("2024-02-29"), by = "day")
  precip <- rep(0, length(dates))
  precip[c(2, 3, 5)] <- c(5, 3, 8)
  precip[31 + c(1, 4, 5)] <- c(10, 2, 1)
  result <- ck_total_precip(precip, dates, period = "monthly")
  expect_equal(nrow(result), 2)
  expect_equal(result$value, c(16, 13))
})

test_that("max_consecutive handles all-FALSE", {
  expect_equal(climatekit:::max_consecutive(c(FALSE, FALSE)), 0)
})

test_that("max_consecutive handles all-TRUE", {
  expect_equal(climatekit:::max_consecutive(c(TRUE, TRUE, TRUE)), 3)
})

test_that("max_consecutive handles empty", {
  expect_equal(climatekit:::max_consecutive(logical(0)), 0)
})

test_that("max_consecutive handles NA", {
  expect_equal(climatekit:::max_consecutive(c(TRUE, NA, TRUE)), 1)
})

# --- Reference value tests ---

test_that("dry days with all-zero precip returns full length", {
  local_ignore_missing()
  dates <- as.Date("2024-01-01") + 0:9
  precip <- rep(0, 10)
  result <- ck_dry_days(precip, dates)
  expect_equal(result$value, 10)
})

test_that("wet days with all precip >= 1 returns full length", {
  local_ignore_missing()
  dates <- as.Date("2024-01-01") + 0:9
  precip <- rep(5, 10)
  result <- ck_wet_days(precip, dates)
  expect_equal(result$value, 10)
})

test_that("max 5-day precip with exactly 5 days", {
  local_ignore_missing()
  dates <- as.Date("2024-01-01") + 0:4
  precip <- c(1, 2, 3, 4, 5)
  result <- ck_max_5day_precip(precip, dates)
  expect_equal(result$value, 15)
})

test_that("precip = exactly 1.0 mm counts as wet, not dry", {
  local_ignore_missing()
  dates <- as.Date("2024-01-01") + 0:4
  precip <- c(1.0, 1.0, 1.0, 1.0, 1.0)
  result_wet <- ck_wet_days(precip, dates)
  result_dry <- ck_dry_days(precip, dates)
  expect_equal(result_wet$value, 5)
  expect_equal(result_dry$value, 0)
})

# ETCCDI percentile-based precip indices (R95p / R99p) -----------------------

test_that("ck_r95p sums precip on extreme wet days, returns mm", {
  set.seed(11)
  dates <- seq(as.Date("1961-01-01"), as.Date("1962-12-31"), by = "day")
  precip <- pmax(rgamma(length(dates), shape = 0.4, scale = 8) - 1, 0)
  result <- ck_r95p(precip, dates, ref_start = 1961L, ref_end = 1962L)
  expect_s3_class(result, "data.frame")
  expect_equal(result$index[1], "r95p")
  expect_equal(result$unit[1], "mm")
  expect_true(all(result$value >= 0))
  # R95p must be <= total annual precip on wet days
  total <- ck_total_precip(precip, dates)
  expect_true(all(result$value <= total$value + 1e-6))
})

test_that("ck_r99p sums even smaller fraction than ck_r95p", {
  set.seed(12)
  dates <- seq(as.Date("1961-01-01"), as.Date("1962-12-31"), by = "day")
  precip <- pmax(rgamma(length(dates), shape = 0.4, scale = 8) - 1, 0)
  r95 <- ck_r95p(precip, dates, ref_start = 1961L, ref_end = 1962L)
  r99 <- ck_r99p(precip, dates, ref_start = 1961L, ref_end = 1962L)
  expect_equal(r99$index[1], "r99p")
  # R99p <= R95p (smaller fraction of days exceed the higher threshold)
  expect_true(all(r99$value <= r95$value + 1e-6))
})

test_that("ck_r95p errors on no reference data", {
  dates <- seq(as.Date("2000-01-01"), as.Date("2000-12-31"), by = "day")
  precip <- rep(0.1, length(dates))
  expect_error(
    ck_r95p(precip, dates, ref_start = 1961L, ref_end = 1990L),
    "reference period"
  )
})

test_that("ck_r95p errors on dry reference period", {
  dates <- seq(as.Date("1961-01-01"), as.Date("1961-12-31"), by = "day")
  precip <- rep(0, length(dates))
  expect_error(
    ck_r95p(precip, dates, ref_start = 1961L, ref_end = 1961L),
    "wet days"
  )
})

# Bug fixes ------------------------------------------------------------------

test_that("ck_total_precip applies ETCCDI wet-day filter (PRCPTOT)", {
  dates <- seq(as.Date("2023-01-01"), as.Date("2023-12-31"), by = "day")
  # Three trace days (<1mm) and three wet days; ETCCDI excludes the trace days.
  precip <- rep(0, length(dates))
  precip[1:6] <- c(0.5, 0.3, 0.7, 5, 10, 15)
  expect_equal(ck_total_precip(precip, dates)$value, 30)
})

test_that("ck_total_precip wet_day_threshold = 0 recovers raw sum", {
  dates <- seq(as.Date("2023-01-01"), as.Date("2023-12-31"), by = "day")
  precip <- rep(0, length(dates))
  precip[1:6] <- c(0.5, 0.3, 0.7, 5, 10, 15)
  expect_equal(
    ck_total_precip(precip, dates, wet_day_threshold = 0)$value,
    sum(precip)
  )
})

test_that("ck_total_precip rejects negative threshold", {
  dates <- as.Date("2024-01-01") + 0:2
  expect_error(
    ck_total_precip(c(1, 2, 3), dates, wet_day_threshold = -1),
    "non-negative"
  )
})

test_that("ck_precip_intensity returns NA for all-NA period", {
  dates <- as.Date("2024-01-01") + 0:4
  expect_true(is.na(ck_precip_intensity(rep(NA_real_, 5), dates)$value))
})

test_that("ck_precip_intensity ignores NAs in mixed period", {
  local_ignore_missing()
  dates <- as.Date("2024-01-01") + 0:4
  precip <- c(NA, 5, NA, 15, NA)
  result <- ck_precip_intensity(precip, dates)
  expect_equal(result$value, 10)
})

# Missing data: the ETCCDI completeness rule ---------------------------------

test_that("PRCPTOT does not count missing days as dry days", {
  dates <- seq(as.Date("2021-01-01"), as.Date("2022-12-31"), by = "day")
  precip <- rep(2, length(dates))
  precip[format(dates, "%Y") == "2022"] <- NA
  r <- ck_total_precip(precip, dates)
  expect_equal(r$value[1], 730)
  expect_true(is.na(r$value[2])) # was 0 mm
})

test_that("PRCPTOT allows 15 missing days a year and 3 a month", {
  dates <- seq(as.Date("2021-01-01"), as.Date("2021-12-31"), by = "day")
  precip <- rep(1, length(dates))
  day <- as.integer(format(dates, "%d"))
  mon <- as.integer(format(dates, "%m"))
  precip[day <= 3 & mon <= 5] <- NA
  expect_equal(ck_total_precip(precip, dates)$value, 350)
  precip[day == 1 & mon == 6] <- NA
  expect_true(is.na(ck_total_precip(precip, dates)$value))

  precip <- rep(1, length(dates))
  precip[32:34] <- NA # three days of February
  m <- ck_total_precip(precip, dates, period = "monthly")
  expect_equal(m$value[2], 25)
  precip[35] <- NA
  m <- ck_total_precip(precip, dates, period = "monthly")
  expect_true(is.na(m$value[2]))
  expect_equal(m$value[c(1, 3)], c(31, 31))
})

test_that("absent dates are missing days, so partial years are NA", {
  dates <- seq(as.Date("2020-07-01"), as.Date("2022-06-30"), by = "day")
  r <- ck_total_precip(rep(1, length(dates)), dates)
  expect_true(is.na(r$value[1]))
  expect_equal(r$value[2], 365)
  expect_true(is.na(r$value[3]))

  # a gap in the dates is missing data, not a dry spell
  full <- seq(as.Date("2021-01-01"), as.Date("2021-12-31"), by = "day")
  keep <- !(full >= as.Date("2021-03-01") & full <= as.Date("2021-03-31"))
  expect_true(is.na(ck_total_precip(rep(1, sum(keep)), full[keep])$value))
})

test_that("duplicated dates are refused, not counted twice", {
  dates <- seq(as.Date("2021-01-01"), as.Date("2021-12-31"), by = "day")
  keep <- seq_along(dates) > 20
  d <- c(dates[keep], dates[keep][1:20])
  expect_error(ck_total_precip(rep(1, length(d)), d), "duplicate")
})

test_that("R95p and R99p follow the same completeness rule", {
  set.seed(21)
  dates <- seq(as.Date("1961-01-01"), as.Date("1965-12-31"), by = "day")
  precip <- pmax(rgamma(length(dates), shape = 0.4, scale = 8) - 1, 0)
  complete95 <- ck_r95p(precip, dates, ref_start = 1961L, ref_end = 1965L)
  complete99 <- ck_r99p(precip, dates, ref_start = 1961L, ref_end = 1965L)

  precip[format(dates, "%Y") == "1963"] <- NA
  r95 <- ck_r95p(precip, dates, ref_start = 1961L, ref_end = 1965L)
  r99 <- ck_r99p(precip, dates, ref_start = 1961L, ref_end = 1965L)
  expect_true(is.na(r95$value[3])) # was 0 mm
  expect_true(is.na(r99$value[3]))
  expect_false(anyNA(r95$value[-3]))
  expect_true(all(complete95$value >= 0) && !anyNA(complete95$value))
  expect_true(!anyNA(complete99$value))
})

test_that("a complete record gives the same PRCPTOT as before", {
  set.seed(22)
  dates <- seq(as.Date("2001-01-01"), as.Date("2004-12-31"), by = "day")
  precip <- rgamma(length(dates), shape = 0.5, rate = 0.2)
  r <- ck_total_precip(precip, dates)
  yr <- format(dates, "%Y")
  expect_equal(r$value,
               as.numeric(tapply(ifelse(precip >= 1, precip, 0), yr, sum)))
})

test_that("Rx5day counts the five days ending in the period", {
  dates <- day_seq("2001-01-01", "2004-12-31")
  storm <- function(from, mm) ifelse(dates %in% (as.Date(from) + 0:4), mm, 0)
  # 250 mm from 28 June to 2 July and 400 mm from 29 December to 2 January
  p <- storm("2002-06-28", 50) + storm("2003-12-29", 80)
  expect_equal(ck_max_5day_precip(p, dates)$value, c(0, 250, 240, 400)) # was 160
  m <- ck_max_5day_precip(p, dates, "monthly")
  at <- function(x) m$value[m$period == as.Date(x)]
  expect_equal(at("2002-06-01"), 150)
  expect_equal(at("2002-07-01"), 250) # was 100
  expect_equal(at("2004-01-01"), 400) # was 160
})

test_that("dry and wet spells keep their length across 31 December", {
  dates <- day_seq("2001-01-01", "2004-12-31")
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
  dates <- day_seq("2001-01-01", "2004-12-31")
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
