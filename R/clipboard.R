#' Copy text to the system clipboard
#'
#' `copy_clip()` copies text to the system clipboard and invisibly returns the
#' original object. It is a small convenience wrapper around [clipr::write_clip()]
#' that can be used by other clipboard helper functions.
#'
#' @param x A character vector or object that can be converted to character.
#' @param collapse Optional string used to collapse `x` into a single character
#'   value before copying. If `NULL`, `x` is passed as a character vector.
#'
#' @return Invisibly returns `x`.
#'
#' @examples
#' \dontrun{
#' copy_clip("hello")
#' copy_clip(c("one", "two", "three"), collapse = "\n")
#' }
#'
#' @export
copy_clip <- function(x, collapse = NULL) {
  out <- as.character(x)

  if (!is.null(collapse)) {
    out <- paste(out, collapse = collapse)
  }

  clipr::write_clip(out)

  invisible(x)
}

#' Copy column names to the clipboard
#'
#' `copy_names()` copies the column names of a data frame to the system
#' clipboard. Names can be copied as a comma-separated list, one per line, or as
#' a quoted character vector.
#'
#' @param data A data frame or object with names.
#' @param format Output format. One of `"comma"`, `"line"`, `"quoted"`, or
#'   `"vector"`.
#'
#' @return Invisibly returns the column names.
#'
#' @examples
#' \dontrun{
#' copy_names(mtcars)
#' copy_names(mtcars, format = "line")
#' copy_names(mtcars, format = "quoted")
#' copy_names(mtcars, format = "vector")
#' }
#'
#' @export
copy_names <- function(
    data,
    format = c("comma", "line", "quoted", "vector")
) {
  format <- match.arg(format)

  nms <- names(data)

  if (is.null(nms)) {
    stop("`data` does not have names.", call. = FALSE)
  }

  out <- switch(
    format,
    comma = paste(nms, collapse = ", "),
    line = paste(nms, collapse = "\n"),
    quoted = paste0('"', nms, '"', collapse = ", "),
    vector = paste0("c(", paste0('"', nms, '"', collapse = ", "), ")")
  )

  clipr::write_clip(out)

  invisible(nms)
}

#' Copy dput output to the clipboard
#'
#' `copy_dput()` captures the output of [dput()] and copies it to the system
#' clipboard. This is useful for creating small reproducible examples.
#'
#' @param x An R object.
#'
#' @return Invisibly returns `x`.
#'
#' @examples
#' \dontrun{
#' copy_dput(head(mtcars, 3))
#' }
#'
#' @export
copy_dput <- function(x) {
  out <- paste(utils::capture.output(dput(x)), collapse = "\n")

  clipr::write_clip(out)

  invisible(x)
}

#' Copy a data frame as a tibble tribble
#'
#' `copy_tibble()` copies a data frame to the clipboard as code that recreates
#' the data using [tibble::tribble()]. This is useful for examples, tests, and
#' reproducible snippets.
#'
#' @param data A data frame.
#' @param ... Additional arguments passed to [datapasta::tribble_paste()].
#'
#' @return Invisibly returns `data`.
#'
#' @examples
#' \dontrun{
#' copy_tibble(head(mtcars, 3))
#' }
#'
#' @export
copy_tibble <- function(data, ...) {
  if (!requireNamespace("datapasta", quietly = TRUE)) {
    stop(
      "Package `datapasta` is required for `copy_tibble()`.",
      call. = FALSE
    )
  }

  out <- datapasta::tribble_paste(data, output_context = "character", ...)

  clipr::write_clip(out)

  invisible(data)
}

#' Copy data as CSV text
#'
#' `copy_csv()` copies a data frame to the clipboard as comma-separated text.
#' This is useful for pasting data into spreadsheets, emails, or plain-text
#' documents.
#'
#' @param data A data frame.
#' @param na String to use for missing values. Defaults to `""`.
#'
#' @return Invisibly returns `data`.
#'
#' @examples
#' \dontrun{
#' copy_csv(head(mtcars, 5))
#' }
#'
#' @export
copy_csv <- function(data, na = "") {
  out <- character()

  con <- textConnection("out", open = "w", local = TRUE)
  on.exit(close(con), add = TRUE)

  utils::write.csv(data, con, row.names = FALSE, na = na)

  clipr::write_clip(out)

  invisible(data)
}

#' Copy data as tab-separated text
#'
#' `copy_tsv()` copies a data frame to the clipboard as tab-separated text.
#' This is often convenient for pasting directly into Excel or Google Sheets.
#'
#' @param data A data frame.
#' @param na String to use for missing values. Defaults to `""`.
#'
#' @return Invisibly returns `data`.
#'
#' @examples
#' \dontrun{
#' copy_tsv(head(mtcars, 5))
#' }
#'
#' @export
copy_tsv <- function(data, na = "") {
  out <- character()

  con <- textConnection("out", open = "w", local = TRUE)
  on.exit(close(con), add = TRUE)

  utils::write.table(
    data,
    con,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE,
    na = na
  )

  clipr::write_clip(out)

  invisible(data)
}

#' Copy a file path to the clipboard
#'
#' `copy_path()` copies a file path to the system clipboard. Optionally, it can
#' normalize the path before copying.
#'
#' @param path A file path.
#' @param normalize Logical. If `TRUE`, normalizes the path using
#'   [normalizePath()]. Defaults to `TRUE`.
#' @param winslash Slash to use on Windows when normalizing paths. Defaults to
#'   `"/"`.
#' @param must_work Logical passed to [normalizePath()]. Defaults to `FALSE`.
#'
#' @return Invisibly returns the copied path.
#'
#' @examples
#' \dontrun{
#' copy_path("data/source.csv")
#' copy_path("~/Dropbox")
#' }
#'
#' @export
copy_path <- function(
    path,
    normalize = TRUE,
    winslash = "/",
    must_work = FALSE
) {
  stopifnot(is.character(path), length(path) == 1)

  out <- path

  if (isTRUE(normalize)) {
    out <- normalizePath(path, winslash = winslash, mustWork = must_work)
  }

  clipr::write_clip(out)

  invisible(out)
}

#' Copy a project-relative path
#'
#' `copy_here()` builds a path using [here::here()] and copies it to the
#' clipboard.
#'
#' @param ... Path components passed to [here::here()].
#' @param normalize Logical. If `TRUE`, normalizes the resulting path. Defaults
#'   to `FALSE`.
#'
#' @return Invisibly returns the path.
#'
#' @examples
#' \dontrun{
#' copy_here("data", "source.csv")
#' copy_here("output", "table1.docx")
#' }
#'
#' @export
copy_here <- function(..., normalize = FALSE) {
  if (!requireNamespace("here", quietly = TRUE)) {
    stop("Package `here` is required for `copy_here()`.", call. = FALSE)
  }

  path <- here::here(...)

  if (isTRUE(normalize)) {
    path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  }

  clipr::write_clip(path)

  invisible(path)
}

#' Copy a vector as R code
#'
#' `copy_vector()` copies a vector to the clipboard as an R vector expression.
#'
#' @param x A vector.
#' @param quote Logical. If `TRUE`, character values are quoted. Defaults to
#'   `TRUE` for character vectors and `FALSE` otherwise.
#'
#' @return Invisibly returns `x`.
#'
#' @examples
#' \dontrun{
#' copy_vector(c("age", "sex", "sbp"))
#' copy_vector(c(1, 2, 3))
#' }
#'
#' @export
copy_vector <- function(x, quote = is.character(x)) {
  if (isTRUE(quote)) {
    vals <- paste0('"', as.character(x), '"')
  } else {
    vals <- as.character(x)
  }

  out <- paste0("c(", paste(vals, collapse = ", "), ")")

  clipr::write_clip(out)

  invisible(x)
}

#' Copy an R expression to the clipboard
#'
#' `copy_call()` captures an unevaluated R expression and copies it to the
#' clipboard as text.
#'
#' @param expr An expression.
#'
#' @return Invisibly returns the captured expression.
#'
#' @examples
#' \dontrun{
#' copy_call(
#'   dplyr::select(df, age, sex, sbp)
#' )
#' }
#'
#' @export
copy_call <- function(expr) {
  expr <- substitute(expr)
  out <- paste(deparse(expr), collapse = "\n")

  clipr::write_clip(out)

  invisible(expr)
}
