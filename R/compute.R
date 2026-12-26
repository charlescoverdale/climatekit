#' Compute a Climate Index by Name
#'
#' A generic dispatcher that calls the appropriate `ck_*` function based on
#' a string index name. Useful for programmatic workflows where the index
#' is selected at runtime.
#'
#' @param data A named list or data frame containing the required input
#'   vectors. Names should match function argument names (e.g. `tmin`,
#'   `tmax`, `precip`, `dates`). Any other element that matches an argument
#'   of the index function is passed on too, such as `lat`, `wind` or
#'   `rh_min`; the rest are ignored. In a data frame, a column for an
#'   argument that takes one value, such as `lat`, must be constant.
#' @param index Character. Name of the index to compute (e.g.
#'   `"frost_days"`). Use [ck_available()] to see valid names.
#'
#'   Where ETCCDI and ET-SCI share an acronym, `climatekit` follows the
#'   meaning its own `ck_*` function carries: `"cwd"` is ET-SCI cold-wave
#'   duration ([ck_cwd()]), not ETCCDI consecutive wet days, and `"cdd"`
#'   is ETCCDI consecutive dry days ([ck_dry_days()]), not cooling degree
#'   days. The unambiguous aliases `"consecutive_wet_days"`,
#'   `"consecutive_dry_days"` and `"cold_wave_duration"` are also accepted.
#' @param ... Additional arguments passed to the underlying function (e.g.
#'   `period`, `threshold`, `base`). These take precedence over elements of
#'   `data` with the same name.
#'
#' @return A data frame as returned by the underlying `ck_*` function.
#'
#' @export
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
#' d <- data.frame(
#'   dates = dates,
#'   tmin = 4 - 7 * cos(2 * pi * (as.integer(format(dates, "%j")) - 15) / 365) +
#'     rnorm(length(dates), sd = 3)
#' )
#' ck_compute(d, "frost_days")
ck_compute <- function(data, index, ...) {
  if (!is.character(index) || length(index) != 1) {
    cli::cli_abort("{.arg index} must be a single character string.")
  }

  index <- .ck_resolve_index(index)
  tbl <- .ck_index_table()
  pos <- match(index, tbl[, "index"])
  if (is.na(pos)) {
    cli::cli_abort(
      c("Unknown index {.val {index}}.",
        "i" = "Run {.fn ck_available} to see valid index names.")
    )
  }

  fn <- get(tbl[pos, "ck_function"], envir = asNamespace("climatekit"))
  required <- .ck_index_args(index)

  # Extract columns from data
  if (is.data.frame(data)) {
    data <- as.list(data)
  }

  dots <- list(...)
  missing_cols <- setdiff(required, c(names(data), names(dots)))
  if (length(missing_cols) > 0) {
    cli::cli_abort(
      "Missing required column{?s}: {.field {missing_cols}}."
    )
  }

  # Required columns first, then anything else the function has an argument for
  use <- union(required, intersect(names(formals(fn)), names(data)))
  use <- setdiff(use, names(dots))
  call_args <- stats::setNames(lapply(use, function(arg) {
    .ck_argument_value(data[[arg]], arg)
  }), use)
  do.call(fn, c(call_args, dots))
}

#' Reduce a constant column to one value where the argument takes one
#'
#' A data frame can only hold `lat` as a column, but the index functions
#' take a single latitude. A column that varies cannot be passed on, and
#' ignoring it would silently use the default.
#' @noRd
.ck_argument_value <- function(value, arg) {
  daily <- c("dates", "tmin", "tmax", "tavg", "precip", "pet", "humidity",
             "wind_speed", "dewpoint", "wind", "rh_min", "rh_max", "rs")
  if (arg %in% daily || length(value) <= 1L) {
    return(value)
  }
  if (length(unique(value)) > 1L) {
    cli::cli_abort(c(
      "{.arg {arg}} takes one value, but {.field {arg}} in {.arg data} has several.",
      "i" = "Pass {.arg {arg}} to {.fn ck_compute} directly, or drop it from {.arg data}. Run each station separately."
    ))
  }
  value[[1L]]
}
