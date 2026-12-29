# Gridded / netCDF support.
#
# climatekit's core functions take vectors and return tidy data frames.
# These helpers let users apply any ck_* function over a SpatRaster
# (one time series per grid cell) or read a netCDF file as a
# SpatRaster. The hard work is delegated to terra and ncdf4, both in
# Suggests, so loading climatekit alone does not pull them in.

#' Read a netCDF File as a SpatRaster
#'
#' Convenience wrapper that delegates to [terra::rast()]. Reads the
#' file at `path` and returns a SpatRaster, optionally restricted to a
#' single variable. terra and ncdf4 must be installed (both are listed
#' in `Suggests:`).
#'
#' @param path Character. Path to a netCDF file.
#' @param var Character or `NULL`. Variable to extract. If `NULL`, the
#'   default behaviour of [terra::rast()] applies.
#'
#' @return A SpatRaster (one layer per time step in the netCDF file).
#'
#' @export
#' @examples
#' \dontrun{
#'   r <- ck_from_netcdf("tas_day.nc", var = "tas")
#'   terra::nlyr(r)  # number of daily layers
#' }
ck_from_netcdf <- function(path, var = NULL) {
  if (!requireNamespace("terra", quietly = TRUE)) {
    cli::cli_abort(c(
      "Package {.pkg terra} is required for {.fn ck_from_netcdf}.",
      "i" = "Install it with {.code install.packages(\"terra\")}."
    ))
  }
  if (!requireNamespace("ncdf4", quietly = TRUE)) {
    cli::cli_warn(c(
      "Package {.pkg ncdf4} is recommended for reading 'netCDF' files.",
      "i" = "{.pkg terra}'s GDAL bindings can read .nc on many systems, but",
      "i" = "if {.fn terra::rast} fails on your file, install it with",
      "i" = "{.code install.packages(\"ncdf4\")}."
    ))
  }
  if (!is.character(path) || length(path) != 1L) {
    cli::cli_abort("{.arg path} must be a single character string.")
  }
  if (!file.exists(path)) {
    cli::cli_abort("File not found: {.path {path}}.")
  }
  if (is.null(var)) {
    terra::rast(path)
  } else {
    terra::rast(path, subds = var)
  }
}

#' Apply a climatekit Index Function Over a SpatRaster
#'
#' Compute a daily climatekit index function for every cell in a
#' SpatRaster `x` whose layers represent successive days, and return
#' the per-period results as a SpatRaster. The supplied function `fun`
#' must accept a numeric vector and a Date vector and return a data
#' frame with `period` and `value` columns (the standard climatekit
#' shape).
#'
#' Many indices depend on latitude, which sets the season or the day length.
#' Where `fun` has a `lat` argument and you give none, each cell gets the
#' latitude of its centre. That needs a raster in longitude and latitude; on
#' any other grid give `lat` yourself. A grid that crosses the equator can
#' then have two sets of layers, because the seasons of the two hemispheres
#' start on different dates: a heatwave summer is labelled 1 May in the north
#' and 1 November in the south, and each layer is `NA` in the other half.
#'
#' All cells must share the same `dates`. Cells that are entirely `NA`
#' are returned as `NA`. Run-time scales linearly with the number of
#' cells; for very large grids consider sub-setting first.
#'
#' Results are placed by period. Where missing data leaves a cell without
#' some periods, as with [ck_spi()], those layers are `NA` for that cell and
#' the others are unaffected. A cell where `fun` stops with an error, for
#' example because its record is too short, is `NA` with one warning for the
#' whole grid; if it stops in every cell, so does this function.
#'
#' @param x A SpatRaster. Layers correspond one-to-one with `dates`.
#' @param fun A `ck_*` function (or any function with the same
#'   signature: numeric vector + Date vector + optional named
#'   arguments, returning a data frame with `period` and `value`).
#' @param dates Date vector of length `terra::nlyr(x)`.
#' @param ... Additional named arguments forwarded to `fun` (for
#'   example `period = "annual"`, `ref_start`, `ref_end`). A `lat` given
#'   here is used for every cell.
#'
#' @return A SpatRaster with one layer for each period returned for any
#'   cell (layer names are the period labels).
#'
#' @export
#' @examples
#' \donttest{
#'   if (requireNamespace("terra", quietly = TRUE)) {
#'     dates <- seq(as.Date("2024-01-01"), as.Date("2024-12-31"), by = "day")
#'     n <- length(dates)
#'     # Tiny 2x2 SpatRaster of synthetic daily Tmax
#'     r <- terra::rast(nrows = 2, ncols = 2, nlyrs = n,
#'                      xmin = 0, xmax = 2, ymin = 0, ymax = 2)
#'     set.seed(1)
#'     terra::values(r) <- matrix(rnorm(4 * n, 15, 5), nrow = 4)
#'     txx_r <- ck_apply_grid(r, ck_txx, dates = dates, period = "annual")
#'     terra::nlyr(txx_r)
#'   }
#' }
ck_apply_grid <- function(x, fun, dates, ...) {
  if (!requireNamespace("terra", quietly = TRUE)) {
    cli::cli_abort(c(
      "Package {.pkg terra} is required for {.fn ck_apply_grid}.",
      "i" = "Install it with {.code install.packages(\"terra\")}."
    ))
  }
  if (!inherits(x, "SpatRaster")) {
    cli::cli_abort("{.arg x} must be a {.cls SpatRaster}.")
  }
  fun <- match.fun(fun)
  validate_dates(dates, terra::nlyr(x))

  # The latitude of each cell, for a function that asks for one
  cell_lat <- NULL
  if ("lat" %in% names(formals(args(fun))) && !"lat" %in% names(list(...))) {
    if (!isTRUE(terra::is.lonlat(x, perhaps = TRUE, warn = FALSE))) {
      cli::cli_abort(c(
        "{.arg fun} needs a latitude and {.arg x} is not in longitude and latitude.",
        "i" = "Give {.arg lat}, or project {.arg x} first with {.fn terra::project}."
      ))
    }
    cell_lat <- terra::yFromCell(x, seq_len(terra::ncell(x)))
  }

  run <- function(vals, cell) {
    res <- if (is.null(cell_lat)) {
      fun(vals, dates, ...)
    } else {
      fun(vals, dates, ..., lat = cell_lat[cell])
    }
    if (!is.data.frame(res) || !all(c("period", "value") %in% names(res))) {
      cli::cli_abort(
        "{.arg fun} must return a data frame with {.field period} and {.field value} columns."
      )
    }
    if (anyDuplicated(res$period)) {
      cli::cli_abort(
        "{.arg fun} must return one row per period, so that each period can be a layer."
      )
    }
    res
  }

  # Cells can return different periods, so values are placed by period, not
  # by row number, and a layer is added when a new period turns up. The loop
  # is written out because terra::app() mixes up the cells of a raster with
  # one column when the function returns several values.
  n_cells <- terra::ncell(x)
  periods <- NULL
  values <- NULL
  has_data <- logical(n_cells)
  failed <- logical(n_cells)
  first_error <- NULL
  warned <- integer(0)

  blocks <- terra::blocks(x)
  terra::readStart(x)
  on.exit(terra::readStop(x), add = TRUE)
  cell <- 0L
  for (b in seq_len(blocks$n)) {
    block <- terra::readValues(x, row = blocks$row[b], nrows = blocks$nrows[b],
                               mat = TRUE)
    for (i in seq_len(nrow(block))) {
      cell <- cell + 1L
      vals <- as.numeric(block[i, ])
      if (all(is.na(vals))) next
      has_data[cell] <- TRUE
      res <- tryCatch(
        withCallingHandlers(run(vals, cell), warning = function(w) {
          msg <- conditionMessage(w)
          warned[msg] <<- 1L + if (is.na(warned[msg])) 0L else warned[[msg]]
          invokeRestart("muffleWarning")
        }),
        error = identity
      )
      if (inherits(res, "error")) {
        failed[cell] <- TRUE
        if (is.null(first_error)) first_error <- res
        next
      }
      if (is.null(periods)) {
        periods <- res$period
        values <- matrix(NA_real_, n_cells, length(periods))
      }
      unseen <- !res$period %in% periods
      if (any(unseen)) {
        periods <- c(periods, res$period[unseen])
        ord <- order(periods)
        values <- cbind(values, matrix(NA_real_, n_cells, sum(unseen)))
        values <- values[, ord, drop = FALSE]
        periods <- periods[ord]
      }
      values[cell, match(res$period, periods)] <- res$value
    }
  }

  if (!any(has_data)) {
    cli::cli_abort("All cells in {.arg x} are NA.")
  }
  if (all(failed[has_data])) {
    cli::cli_abort("{.arg fun} failed in every cell.", parent = first_error)
  }
  if (length(periods) == 0L) {
    cli::cli_abort("{.arg fun} returned no periods for any cell.")
  }
  for (msg in names(warned)) {
    cli::cli_warn(c("In {warned[[msg]]} cell{?s}: {msg}"))
  }
  if (any(failed)) {
    cli::cli_warn(c(
      "{.arg fun} failed in {sum(failed)} cell{?s}, returned as {.val {NA}}.",
      "i" = "First error: {conditionMessage(first_error)}"
    ))
  }

  out <- terra::rast(x, nlyrs = length(periods))
  terra::values(out) <- values
  names(out) <- as.character(periods)
  out
}
