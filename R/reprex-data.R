#' Copy a small reproducible version of a data frame
#'
#' `copy_reprex_data()` creates a small, reproducible version of a data frame
#' and copies R code to the clipboard. This is useful when preparing examples
#' for GitHub issues, Stack Overflow, ChatGPT, package development, or emails
#' where you want to share a minimal dataset.
#'
#' By default, the function uses `dput()` because it is reliable and preserves
#' object structure better than prettier table-based formats. Optionally, if the
#' `datapasta` package is installed, you can use `method = "tribble"` to create
#' more readable `tibble::tribble()` code.
#'
#' @param data A data frame or tibble.
#' @param n Number of rows to include. If `NULL`, all rows are included.
#' @param cols Optional columns to include. Can be a character vector of column
#'   names, numeric column positions, or a logical vector. If `NULL`, all columns
#'   are included.
#' @param name Name of the object to create in the copied code. Defaults to
#'   `"dat"`.
#' @param sample Logical. If `FALSE`, the first `n` rows are used. If `TRUE`, a
#'   random sample of `n` rows is used.
#' @param seed Random seed used when `sample = TRUE`. Defaults to `123`.
#' @param method Output format. One of `"dput"` or `"tribble"`. Defaults to
#'   `"dput"`.
#' @param copy Logical. If `TRUE`, the generated code is copied to the clipboard.
#'   If `FALSE`, the code is returned but not copied.
#'
#' @return Invisibly returns a list with two elements:
#' \describe{
#'   \item{data}{The reduced data frame.}
#'   \item{code}{The generated R code as a character string.}
#' }
#'
#' @examples
#' # Create code for the first 10 rows of mtcars
#' out <- copy_reprex_data(mtcars, n = 10, copy = FALSE)
#' cat(out$code)
#'
#' # Create code for a random reproducible sample
#' out <- copy_reprex_data(mtcars, n = 5, sample = TRUE, seed = 2024, copy = FALSE)
#'
#' # Include selected columns only
#' out <- copy_reprex_data(
#'   mtcars,
#'   n = 10,
#'   cols = c("mpg", "cyl", "hp"),
#'   copy = FALSE
#' )
#'
#' @export
copy_reprex_data <- function(
    data,
    n = 20,
    cols = NULL,
    name = "dat",
    sample = FALSE,
    seed = 123,
    method = c("dput", "tribble"),
    copy = TRUE
) {
  method <- match.arg(method)

  if (!is.data.frame(data)) {
    stop("`data` must be a data frame or tibble.", call. = FALSE)
  }

  if (!is.null(n)) {
    if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 0) {
      stop("`n` must be a single non-negative number or `NULL`.", call. = FALSE)
    }

    n <- as.integer(n)
  }

  if (!is.character(name) || length(name) != 1 || is.na(name) || !nzchar(name)) {
    stop("`name` must be a single non-empty character string.", call. = FALSE)
  }

  if (!is.logical(sample) || length(sample) != 1 || is.na(sample)) {
    stop("`sample` must be `TRUE` or `FALSE`.", call. = FALSE)
  }

  if (!is.logical(copy) || length(copy) != 1 || is.na(copy)) {
    stop("`copy` must be `TRUE` or `FALSE`.", call. = FALSE)
  }

  out <- data

  if (!is.null(cols)) {
    out <- select_reprex_cols(out, cols)
  }

  if (!is.null(n) && nrow(out) > n) {
    if (isTRUE(sample)) {
      has_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)

      if (has_seed) {
        old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
      }

      on.exit({
        if (has_seed) {
          assign(".Random.seed", old_seed, envir = .GlobalEnv)
        } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
          rm(".Random.seed", envir = .GlobalEnv)
        }
      }, add = TRUE)

      set.seed(seed)
      out <- out[base::sample(seq_len(nrow(out)), size = n), , drop = FALSE]
    } else {
      out <- out[seq_len(n), , drop = FALSE]
    }
  }

  code <- switch(
    method,
    dput = make_dput_code(out, name = name),
    tribble = make_tribble_code(out, name = name)
  )

  if (isTRUE(copy)) {
    copy_reprex_code(code)
  }

  invisible(list(data = out, code = code))
}


#' @keywords internal
#' @noRd
select_reprex_cols <- function(data, cols) {
  if (is.character(cols)) {
    missing_cols <- setdiff(cols, names(data))

    if (length(missing_cols) > 0) {
      stop(
        "`cols` contains columns not found in `data`: ",
        paste(missing_cols, collapse = ", "),
        call. = FALSE
      )
    }

    return(data[, cols, drop = FALSE])
  }

  if (is.numeric(cols)) {
    if (any(is.na(cols)) || any(cols < 1) || any(cols > ncol(data))) {
      stop("Numeric `cols` values must be valid column positions.", call. = FALSE)
    }

    return(data[, cols, drop = FALSE])
  }

  if (is.logical(cols)) {
    if (length(cols) != ncol(data)) {
      stop("Logical `cols` must have length equal to `ncol(data)`.", call. = FALSE)
    }

    return(data[, cols, drop = FALSE])
  }

  stop(
    "`cols` must be `NULL`, a character vector, numeric vector, or logical vector.",
    call. = FALSE
  )
}


#' @keywords internal
#' @noRd
make_dput_code <- function(data, name) {
  dput_code <- utils::capture.output(base::dput(data))

  paste(
    c(paste0(name, " <- "), dput_code),
    collapse = "\n"
  )
}


#' @keywords internal
#' @noRd
make_tribble_code <- function(data, name) {
  if (!requireNamespace("datapasta", quietly = TRUE)) {
    stop(
      "Package `datapasta` is required for `method = \"tribble\"`.",
      call. = FALSE
    )
  }

  if (!requireNamespace("tibble", quietly = TRUE)) {
    stop(
      "Package `tibble` is required for `method = \"tribble\"`.",
      call. = FALSE
    )
  }

  tribble_code <- datapasta::tribble_format(data, output_context = "console")

  paste0(name, " <- ", tribble_code)
}


#' @keywords internal
#' @noRd
copy_reprex_code <- function(code) {
  if (!requireNamespace("clipr", quietly = TRUE)) {
    stop(
      "Package `clipr` is required to copy code to the clipboard. ",
      "Use `copy = FALSE` to return the code without copying.",
      call. = FALSE
    )
  }

  clipr::write_clip(
    code,
    allow_non_interactive = TRUE
  )

  invisible(code)
}
