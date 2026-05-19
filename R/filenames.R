#' Make a cleaned file name
#'
#' `make_filename()` creates a cleaned file name with optional date, timestamp,
#' version number, and file extension.
#'
#' @param name Base file name.
#' @param ext Optional file extension, with or without a leading period.
#' @param date Logical. If `TRUE`, adds the current date.
#' @param timestamp Logical. If `TRUE`, adds the current date and time.
#' @param version Optional version number.
#' @param position Where to place date or timestamp. Either `"prefix"` or
#'   `"suffix"`.
#' @param sep Separator used between components. Defaults to `"_"`.
#'
#' @return A character string.
#'
#' @examples
#' make_filename("Table 1", ext = "docx")
#' make_filename("Table 1", ext = "docx", date = TRUE)
#' make_filename("Table 1", ext = "docx", version = 2)
#' make_filename("Table 1", ext = "docx", timestamp = TRUE)
#'
#' @export
make_filename <- function(
    name,
    ext = NULL,
    date = FALSE,
    timestamp = FALSE,
    version = NULL,
    position = c("prefix", "suffix"),
    sep = "_"
) {
  stopifnot(is.character(name), length(name) == 1)

  position <- match.arg(position)

  if (isTRUE(date) && isTRUE(timestamp)) {
    stop("Use either `date = TRUE` or `timestamp = TRUE`, not both.", call. = FALSE)
  }

  components <- clean_filename(name, sep = sep)

  if (isTRUE(date)) {
    date_stamp <- format(Sys.Date(), "%Y-%m-%d")

    components <- switch(
      position,
      prefix = c(date_stamp, components),
      suffix = c(components, date_stamp)
    )
  }

  if (isTRUE(timestamp)) {
    time_stamp <- format(Sys.time(), "%Y-%m-%d_%H%M%S")

    components <- switch(
      position,
      prefix = c(time_stamp, components),
      suffix = c(components, time_stamp)
    )
  }

  if (!is.null(version)) {
    version_stamp <- paste0("v", sprintf("%02d", version))
    components <- c(components, version_stamp)
  }

  out <- paste(components, collapse = sep)

  if (!is.null(ext)) {
    out <- add_file_ext(out, ext)
  }

  out
}

#' Clean a string for use as a file name
#'
#' `clean_filename()` converts a character string into a lower-case,
#' file-system-friendly name. It replaces spaces and punctuation with a
#' separator, removes repeated separators, and trims separators from the
#' beginning and end of the string.
#'
#' @param x A character vector.
#' @param sep Separator to use between words. Defaults to `"_"`.
#' @param lower Logical. If `TRUE`, converts names to lower case. Defaults to
#'   `TRUE`.
#'
#' @return A character vector of cleaned file-name-safe strings.
#'
#' @examples
#' clean_filename("BP Control Table - Final Draft!")
#' clean_filename("Fōmcore Contract Pricing 2026")
#' clean_filename("Table 1: Baseline Characteristics", sep = "-")
#'
#' @export
clean_filename <- function(x, sep = "_", lower = TRUE) {
  stopifnot(is.character(x))
  stopifnot(is.character(sep), length(sep) == 1)

  out <- x

  # Transliterate accented characters when possible
  out <- iconv(out, from = "", to = "ASCII//TRANSLIT")

  if (lower) {
    out <- tolower(out)
  }

  # Replace non-alphanumeric characters with separator
  out <- gsub("[^A-Za-z0-9]+", sep, out)

  # Collapse repeated separators
  repeated_sep <- paste0("\\", sep, "+")
  out <- gsub(repeated_sep, sep, out)

  # Trim separator from beginning/end
  trim_sep <- paste0("^\\", sep, "|\\", sep, "$")
  out <- gsub(trim_sep, "", out)

  out
}

#' Add a file extension if missing
#'
#' `add_file_ext()` adds a file extension to a file name if the extension is
#' not already present.
#'
#' @param path A character vector of file names or paths.
#' @param ext File extension to add, with or without a leading period.
#'
#' @return A character vector of file names or paths with the requested
#'   extension.
#'
#' @examples
#' add_file_ext("results", "csv")
#' add_file_ext("results.csv", "csv")
#' add_file_ext("output/table1", ".docx")
#'
#' @export
add_file_ext <- function(path, ext) {
  stopifnot(is.character(path))
  stopifnot(is.character(ext), length(ext) == 1)

  ext <- sub("^\\.", "", ext)
  pattern <- paste0("\\.", ext, "$")

  ifelse(
    grepl(pattern, path, ignore.case = TRUE),
    path,
    paste0(path, ".", ext)
  )
}

#' Create a dated file name
#'
#' `dated_filename()` creates a cleaned file name with an attached date.
#'
#' @param name Base file name.
#' @param ext Optional file extension, with or without a leading period.
#' @param date Date to include in the file name. Defaults to [Sys.Date()].
#' @param position Where to place the date. Either `"prefix"` or `"suffix"`.
#' @param sep Separator used between file name components. Defaults to `"_"`.
#'
#' @return A character string.
#'
#' @examples
#' dated_filename("Table 1 Baseline Characteristics", ext = "docx")
#' dated_filename("analysis results", ext = "csv", position = "suffix")
#'
#' @export
dated_filename <- function(
    name,
    ext = NULL,
    date = Sys.Date(),
    position = c("prefix", "suffix"),
    sep = "_"
) {
  stopifnot(is.character(name), length(name) == 1)

  position <- match.arg(position)

  clean_name <- clean_filename(name, sep = sep)
  date_stamp <- format(as.Date(date), "%Y-%m-%d")

  out <- switch(
    position,
    prefix = paste(date_stamp, clean_name, sep = sep),
    suffix = paste(clean_name, date_stamp, sep = sep)
  )

  if (!is.null(ext)) {
    out <- add_file_ext(out, ext)
  }

  out
}

#' Create a timestamped file name
#'
#' `timestamp_filename()` creates a cleaned file name with a date-time stamp.
#' This is useful when exporting multiple versions of a file on the same day.
#'
#' @param name Base file name.
#' @param ext Optional file extension, with or without a leading period.
#' @param time Date-time to include in the file name. Defaults to [Sys.time()].
#' @param position Where to place the timestamp. Either `"prefix"` or
#'   `"suffix"`.
#' @param sep Separator used between file name components. Defaults to `"_"`.
#'
#' @return A character string.
#'
#' @examples
#' timestamp_filename("model results", ext = "csv")
#' timestamp_filename("export", ext = "xlsx", position = "suffix")
#'
#' @export
timestamp_filename <- function(
    name,
    ext = NULL,
    time = Sys.time(),
    position = c("prefix", "suffix"),
    sep = "_"
) {
  stopifnot(is.character(name), length(name) == 1)

  position <- match.arg(position)

  clean_name <- clean_filename(name, sep = sep)
  time_stamp <- format(as.POSIXct(time), "%Y-%m-%d_%H%M%S")

  out <- switch(
    position,
    prefix = paste(time_stamp, clean_name, sep = sep),
    suffix = paste(clean_name, time_stamp, sep = sep)
  )

  if (!is.null(ext)) {
    out <- add_file_ext(out, ext)
  }

  out
}

#' Create a versioned file name
#'
#' `versioned_filename()` creates a cleaned file name with a version number.
#'
#' @param name Base file name.
#' @param version Version number. Defaults to `1`.
#' @param ext Optional file extension, with or without a leading period.
#' @param width Minimum width for the version number. Defaults to `2`, producing
#'   versions like `"v01"` and `"v02"`.
#' @param sep Separator used between file name components. Defaults to `"_"`.
#'
#' @return A character string.
#'
#' @examples
#' versioned_filename("Table 1", version = 1, ext = "docx")
#' versioned_filename("Table 1", version = 12, ext = "docx")
#'
#' @export
versioned_filename <- function(
    name,
    version = 1,
    ext = NULL,
    width = 2,
    sep = "_"
) {
  stopifnot(is.character(name), length(name) == 1)
  stopifnot(length(version) == 1, is.numeric(version))

  clean_name <- clean_filename(name, sep = sep)
  version_stamp <- paste0("v", sprintf(paste0("%0", width, "d"), version))

  out <- paste(clean_name, version_stamp, sep = sep)

  if (!is.null(ext)) {
    out <- add_file_ext(out, ext)
  }

  out
}

#' Find the next available file name
#'
#' `next_available_filename()` returns a file name that does not already exist.
#' If the requested file name is available, it is returned unchanged. If it
#' already exists, a numeric suffix is added before the file extension.
#'
#' @param path Desired file path.
#' @param width Minimum width for the numeric suffix. Defaults to `2`.
#' @param sep Separator to place before the numeric suffix. Defaults to `"_"`.
#'
#' @return A character string giving an available file path.
#'
#' @examples
#' \dontrun{
#' next_available_filename("results.csv")
#' next_available_filename("output/table1.docx")
#' }
#'
#' @export
next_available_filename <- function(path, width = 2, sep = "_") {
  stopifnot(is.character(path), length(path) == 1)

  if (!file.exists(path)) {
    return(path)
  }

  dir <- dirname(path)
  base <- basename(path)

  ext <- tools::file_ext(base)
  stem <- if (nzchar(ext)) {
    sub(paste0("\\.", ext, "$"), "", base)
  } else {
    base
  }

  i <- 2

  repeat {
    suffix <- sprintf(paste0("%0", width, "d"), i)

    candidate_base <- if (nzchar(ext)) {
      paste0(stem, sep, suffix, ".", ext)
    } else {
      paste0(stem, sep, suffix)
    }

    candidate <- file.path(dir, candidate_base)

    if (!file.exists(candidate)) {
      return(candidate)
    }

    i <- i + 1
  }
}

#' Create a safe output path
#'
#' `safe_output_path()` creates a cleaned output file path and optionally avoids
#' overwriting an existing file.
#'
#' @param dir Output directory.
#' @param name Base file name.
#' @param ext File extension, with or without a leading period.
#' @param date Logical. If `TRUE`, adds the current date.
#' @param timestamp Logical. If `TRUE`, adds the current date and time.
#' @param version Optional version number.
#' @param overwrite Logical. If `FALSE`, returns the next available file name
#'   when the requested file already exists. Defaults to `FALSE`.
#' @param create_dir Logical. If `TRUE`, creates `dir` if it does not already
#'   exist. Defaults to `TRUE`.
#' @param ... Additional arguments passed to [make_filename()].
#'
#' @return A character string giving a file path.
#'
#' @examples
#' \dontrun{
#' safe_output_path("output", "Table 1", "docx")
#' safe_output_path("output", "Model Results", "csv", date = TRUE)
#' }
#'
#' @export
safe_output_path <- function(
    dir,
    name,
    ext,
    date = FALSE,
    timestamp = FALSE,
    version = NULL,
    overwrite = FALSE,
    create_dir = TRUE,
    ...
) {
  stopifnot(is.character(dir), length(dir) == 1)

  if (isTRUE(create_dir) && !dir.exists(dir)) {
    dir.create(dir, recursive = TRUE)
  }

  filename <- make_filename(
    name = name,
    ext = ext,
    date = date,
    timestamp = timestamp,
    version = version,
    ...
  )

  path <- file.path(dir, filename)

  if (!isTRUE(overwrite)) {
    path <- next_available_filename(path)
  }

  path
}
