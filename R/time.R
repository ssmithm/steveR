#' Time an expression
#'
#' Runs an expression and reports the start time, end time, and elapsed time.
#' Usefl for timing longer-running tasks, such as API calls, data processing
#' pipelines, or model fitting.
#'
#' @param expr An expression to evaluate.
#' @param label Optional label to include in printed output.
#' @param units Units for elapsed time. One of `"auto"`, `"secs"`, `"mins"`,
#'    `"hours"`, or `"days"`.
#' @param quiet Logical. If `TRUE`, suppresses printed timing output.
#' @param details Logical. If `TRUE`, returns a list containing the result and
#'    timing details. If `FALSE` (default), returns only the evaluated result,
#'    while printing the timing output (assuming `quiet` is not `TRUE`).
#'
#' @return If `details = FALSE`, the result of evaluating `expr`. If
#'    `details = TRUE`, a list with `result`, `start_time`, `end_time`, and
#'    `elapsed`.
#'
#' @examples
#' out <- time_it({
#'   Sys.sleep(1)
#'   1 + 1
#'  }, details = TRUE)
#'
#' out$elapsed
#'
#' time_it(Sys.sleep(1), label = "Pause")
#'
#' @export
time_it <- function(expr,
                    label = NULL,
                    units = c("auto", "secs", "mins", "hours", "days"),
                    quiet = FALSE,
                    details = FALSE) {
  units <- match.arg(units)
  expr_sub <- substitute(expr)
  start_time <- Sys.time()
  if (!quiet) {
    if (!is.null(label)) {
      message(label)
    }

    message ("Started: ", format(start_time))
  }

  result <- eval(expr_sub, envir = parent.frame())

  end_time <- Sys.time()
  elapsed <- end_time - start_time

  elapsed_out <- switch(
    units,
    auto = elapsed,
    secs = as.numeric(elapsed, units = "secs"),
    mins = as.numeric(elapsed, units = "mins"),
    hours = as.numeric(elapsed, units = "hours"),
    days = as.numeric(elapsed, units = "days")
  )

  if (!quiet) {
    message("Finished: ", format(end_time))

    if (units == "auto") {
      message("Elapsed: ", format(elapsed_out))
    } else {
      message("Elapsed: ", round(elapsed_out, 2), " ", units)
    }
  }

  if (isTRUE(details)) {
    return(list(
      result = result,
      start_time = start_time,
      end_time = end_time,
      elapsed = elapsed,
      elapsed_numeric = if (units == "auto") {
        as.numeric(elapsed, units = "secs")
      } else {
        elapsed_out
      },
      elapsed_units = if (units == "auto") "secs" else units
    ))
  }

  result
}
