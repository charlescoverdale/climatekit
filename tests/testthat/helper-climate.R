# Made-up records shared by several test files

day_seq <- function(from = "1961-01-01", to = "1966-12-31") {
  seq(as.Date(from), as.Date(to), by = "day")
}

# Daily temperature and rain with a northern seasonal cycle
fake_climate <- function(dates = day_seq(), seed = 1) {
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

# Daily rain whose calendar-month totals are `total`, all on the first day
monthly_rain <- function(total, from = "1981-01-01") {
  first <- seq(as.Date(from), by = "month", length.out = length(total) + 1L)
  dates <- seq(first[1], first[length(first)] - 1, by = "day")
  x <- numeric(length(dates))
  x[match(first[-length(first)], dates)] <- total
  list(dates = dates, x = x)
}

# A raster of one row, with a cell for each row of `values`
grid_of <- function(values, dates) {
  r <- terra::rast(nrows = 1, ncols = nrow(values), nlyrs = length(dates),
                   xmin = 0, xmax = nrow(values), ymin = 0, ymax = 1)
  terra::values(r) <- values
  r
}
