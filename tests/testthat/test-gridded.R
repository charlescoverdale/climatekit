# Tests for the gridded helpers (ck_apply_grid, ck_from_netcdf).
# Skip cleanly on systems without terra / ncdf4 in Suggests.

test_that("ck_apply_grid errors on non-SpatRaster input", {
  skip_if_not_installed("terra")
  expect_error(
    ck_apply_grid(matrix(1:9, 3, 3), ck_txx, as.Date("2024-01-01") + 0:8),
    "SpatRaster"
  )
})

test_that("ck_apply_grid runs ck_txx over a tiny synthetic grid", {
  skip_if_not_installed("terra")
  set.seed(1)
  dates <- seq(as.Date("1961-01-01"), as.Date("1961-12-31"), by = "day")
  n_layers <- length(dates)
  # 4-cell grid with realistic seasonal Tmax
  cells <- 4L
  vals <- matrix(
    rep(15 + 10 * sin(2 * pi * as.integer(format(dates, "%j")) / 365),
        each = cells) +
      rnorm(cells * n_layers),
    nrow = cells
  )
  r <- terra::rast(nrows = 2, ncols = 2, nlyrs = n_layers,
                   xmin = 0, xmax = 2, ymin = 0, ymax = 2)
  for (i in seq_len(n_layers)) {
    terra::values(r[[i]]) <- vals[, i]
  }

  out <- ck_apply_grid(r, ck_txx, dates = dates, period = "annual")
  expect_s4_class(out, "SpatRaster")
  expect_equal(terra::nlyr(out), 1L)
  expect_equal(terra::ncell(out), 4L)
  # Each cell's TXx should be near the seasonal max plus noise (~25 °C)
  vals_out <- as.numeric(terra::values(out))
  expect_true(all(vals_out > 20 & vals_out < 35))
})

test_that("ck_apply_grid layer names match output periods", {
  skip_if_not_installed("terra")
  dates <- seq(as.Date("1961-01-01"), as.Date("1962-12-31"), by = "day")
  n_layers <- length(dates)
  set.seed(2)
  vals <- matrix(rnorm(2 * n_layers, 15, 5), nrow = 2)
  r <- terra::rast(nrows = 1, ncols = 2, nlyrs = n_layers,
                   xmin = 0, xmax = 2, ymin = 0, ymax = 1)
  for (i in seq_len(n_layers)) {
    terra::values(r[[i]]) <- vals[, i]
  }
  out <- ck_apply_grid(r, ck_txx, dates = dates, period = "annual")
  expect_equal(terra::nlyr(out), 2L)
  expect_equal(names(out), c("1961-01-01", "1962-01-01"))
})

test_that("ck_apply_grid handles all-NA cells gracefully", {
  skip_if_not_installed("terra")
  dates <- seq(as.Date("1961-01-01"), as.Date("1961-12-31"), by = "day")
  n_layers <- length(dates)
  set.seed(3)
  vals <- matrix(rnorm(2 * n_layers, 15, 5), nrow = 2)
  vals[2, ] <- NA_real_  # second cell entirely NA
  r <- terra::rast(nrows = 1, ncols = 2, nlyrs = n_layers,
                   xmin = 0, xmax = 2, ymin = 0, ymax = 1)
  for (i in seq_len(n_layers)) {
    terra::values(r[[i]]) <- vals[, i]
  }
  out <- ck_apply_grid(r, ck_txx, dates = dates, period = "annual")
  vals_out <- as.numeric(terra::values(out))
  expect_false(is.na(vals_out[1]))
  expect_true(is.na(vals_out[2]))
})

test_that("ck_from_netcdf errors on missing file", {
  skip_if_not_installed("terra")
  expect_error(ck_from_netcdf("does_not_exist.nc"), "not found")
})

test_that("ck_from_netcdf rejects non-string path", {
  skip_if_not_installed("terra")
  expect_error(ck_from_netcdf(c("a", "b")), "single character")
})

test_that("a missing day in one cell leaves the other cells of a grid alone", {
  skip_if_not_installed("terra")
  dates <- day_seq("1961-01-01", "1966-12-31")
  x <- t(vapply(1:4, function(i) fake_climate(dates, seed = i)$precip,
                numeric(length(dates))))
  x[1, dates == as.Date("1962-06-10")] <- NA
  x[2, dates == as.Date("1965-02-10")] <- NA
  got <- terra::values(ck_apply_grid(grid_of(x, dates), ck_spi, dates, scale = 1))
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
  dates <- day_seq("1961-01-01", "1964-12-31")
  n <- length(dates)
  # Which indices work on one variable, from the index table
  tab <- as.data.frame(climatekit:::.ck_index_table())
  tab <- tab[tab$args %in% c("tmin,dates", "tmax,dates", "tavg,dates",
                             "precip,dates"), ]
  expect_gt(nrow(tab), 40)
  cells <- lapply(1:4, function(i) fake_climate(dates, seed = i))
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
    if ("lat" %in% names(formals(f))) args$lat <- 51
    g <- suppressWarnings(do.call(
      ck_apply_grid, c(list(grid_of(x, dates), f, dates), args)))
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
  dates <- day_seq("1961-01-01", "1963-12-31")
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
  dates <- day_seq("1961-01-01", "1964-12-31")
  x <- rbind(rep(NA_real_, length(dates)), fake_climate(dates, 1)$precip,
             fake_climate(dates, 2)$precip)
  x[1, 1:400] <- 5 # two Januaries only: too short to fit
  expect_warning(g <- ck_apply_grid(grid_of(x, dates), ck_spi, dates, scale = 1),
                 "failed in 1 cell")
  got <- terra::values(g)
  expect_equal(rowSums(!is.na(got)), c(0, 48, 48))
  expect_error(ck_apply_grid(grid_of(x[c(1, 1), ], dates), ck_spi, dates, scale = 1),
               "every cell")
  # One layer per period is impossible if a period repeats
  twice <- function(x, dates) data.frame(period = c(1, 1), value = 1:2)
  expect_error(ck_apply_grid(grid_of(x, dates), twice, dates), "one row per period")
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

test_that("each cell gets its own latitude", {
  skip_if_not_installed("terra")
  dates <- day_seq("1961-01-01", "1964-12-31")
  x <- fake_climate(dates)
  tavg <- (x$tmin + x$tmax) / 2
  # The same record in a cell at 40 N and one at 40 S
  grid <- function(v) {
    r <- terra::rast(nrows = 2, ncols = 1, nlyrs = length(dates),
                     xmin = 140, xmax = 150, ymin = -80, ymax = 80)
    terra::values(r) <- rbind(v, v)
    r
  }
  r <- grid(tavg)
  got <- terra::values(ck_apply_grid(r, ck_winkler, dates))
  expect_equal(unname(got[1, ]), ck_winkler(tavg, dates, lat = 40)$value)
  # was the northern season
  expect_equal(unname(got[2, ]), ck_winkler(tavg, dates, lat = -40)$value)
  one <- terra::values(ck_apply_grid(r, ck_winkler, dates, lat = -40))
  expect_equal(one[1, ], one[2, ])

  # Seasons that start on different dates get their own layers
  hw <- terra::values(ck_apply_grid(grid(x$tmax), ck_hwf, dates,
                                    ref_start = 1961, ref_end = 1964))
  for (i in 1:2) {
    own <- ck_hwf(x$tmax, dates, 1961, 1964, lat = c(40, -40)[i])
    expect_equal(unname(hw[i, as.character(own$period)]), own$value)
    expect_true(all(is.na(hw[i, !colnames(hw) %in% as.character(own$period)])))
  }

  terra::crs(r) <- "EPSG:3577" # metres
  expect_error(ck_apply_grid(r, ck_winkler, dates), "latitude")
  expect_s4_class(ck_apply_grid(r, ck_winkler, dates, lat = -40), "SpatRaster")
  expect_s4_class(ck_apply_grid(r, ck_growing_degree_days, dates), "SpatRaster")
})
