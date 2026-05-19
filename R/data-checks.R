#' Count missing values by variable
#'
#' `count_missing()` summarizes the number and percentage of missing values
#' in each column of a data frame.
#'
#' @param data A data frame.
#' @param sort Logical. If `TRUE`, sorts variables from most to least missing.
#'   Defaults to `TRUE`.
#'
#' @return A data frame with one row per variable and columns for the number
#'   and percentage of missing values.
#'
#' @examples
#' count_missing(mtcars)
#'
#' @export
count_missing <- function(data, sort = TRUE) {
  stopifnot(is.data.frame(data))

  out <- data.frame(
    variable = names(data),
    n_missing = vapply(data, function(x) sum(is.na(x)), integer(1)),
    pct_missing = vapply(data, function(x) mean(is.na(x)) * 100, numeric(1)),
    stringsAsFactors = FALSE
  )

  if (isTRUE(sort)) {
    out <- out[order(out$n_missing, decreasing = TRUE), ]
  }

  rownames(out) <- NULL
  out
}

#' Find duplicated IDs
#'
#' `dup_ids()` returns IDs that appear more than once in a data frame.
#'
#' @param data A data frame.
#' @param id A string giving the ID column name.
#'
#' @return A data frame with duplicated ID values and their counts.
#'
#' @examples
#' dup_ids(data.frame(id = c(1, 1, 2, 3, 3, 3)), "id")
#'
#' @export
dup_ids <- function(data, id) {
  stopifnot(is.data.frame(data))
  stopifnot(is.character(id), length(id) == 1)

  if (!id %in% names(data)) {
    stop("Column `", id, "` was not found in `data`.", call. = FALSE)
  }

  tab <- table(data[[id]], useNA = "ifany")
  tab <- tab[tab > 1]

  out <- data.frame(
    id = names(tab),
    n = as.integer(tab),
    stringsAsFactors = FALSE
  )

  names(out)[1] <- id
  rownames(out) <- NULL

  out
}

#' Check that data are one row per ID
#'
#' `check_one_row_per_id()` checks whether each ID appears only once in a data
#' frame. If duplicate IDs are found, the function throws an error.
#'
#' @param data A data frame.
#' @param id A string giving the ID column name.
#'
#' @return Invisibly returns `data` if the check passes.
#'
#' @examples
#' check_one_row_per_id(data.frame(id = 1:3), "id")
#' \dontrun{
#' check_one_row_per_id(data.frame(id = c(1, 1, 2)), "id")
#' }
#'
#' @export
check_one_row_per_id <- function(data, id) {
  stopifnot(is.data.frame(data))
  stopifnot(is.character(id), length(id) == 1)

  duplicates <- dup_ids(data, id)

  if (nrow(duplicates) > 0) {
    stop(
      "`data` is not one row per `", id, "`. ",
      "Found ", nrow(duplicates), " duplicated ID value(s).",
      call. = FALSE
    )
  }

  invisible(data)
}

#' Check that required variables are present
#'
#' `check_required_vars()` checks whether a data frame contains a required set
#' of variables. If any are missing, the function throws an error.
#'
#' @param data A data frame.
#' @param vars Character vector of required variable names.
#'
#' @return Invisibly returns `data` if all required variables are present.
#'
#' @examples
#' check_required_vars(mtcars, c("mpg", "cyl"))
#' \dontrun{
#' check_required_vars(mtcars, c("mpg", "missing_var"))
#' }
#'
#' @export
check_required_vars <- function(data, vars) {
  stopifnot(is.data.frame(data))
  stopifnot(is.character(vars))

  missing_vars <- setdiff(vars, names(data))

  if (length(missing_vars) > 0) {
    stop(
      "Missing required variable(s): ",
      paste(missing_vars, collapse = ", "),
      call. = FALSE
    )
  }

  invisible(data)
}

#' Check that selected variables have no missing values
#'
#' `check_no_missing()` checks whether selected variables contain missing values.
#' If missing values are found, the function throws an error.
#'
#' @param data A data frame.
#' @param vars Character vector of variable names to check.
#'
#' @return Invisibly returns `data` if the check passes.
#'
#' @examples
#' check_no_missing(mtcars, c("mpg", "cyl"))
#' \dontrun{
#' check_no_missing(data.frame(x = c(1, NA)), "x")
#' }
#'
#' @export
check_no_missing <- function(data, vars) {
  stopifnot(is.data.frame(data))
  stopifnot(is.character(vars))

  check_required_vars(data, vars)

  n_missing <- vapply(data[vars], function(x) sum(is.na(x)), integer(1))
  n_missing <- n_missing[n_missing > 0]

  if (length(n_missing) > 0) {
    msg <- paste(
      paste0(names(n_missing), " = ", n_missing),
      collapse = "; "
    )

    stop(
      "Missing values found in required variable(s): ",
      msg,
      call. = FALSE
    )
  }

  invisible(data)
}

#' Check that a variable contains only allowed values
#'
#' `check_values()` checks whether a variable contains only a specified set of
#' allowed values.
#'
#' @param data A data frame.
#' @param var A string giving the variable name.
#' @param allowed Vector of allowed values.
#' @param allow_na Logical. If `TRUE`, missing values are allowed. Defaults to
#'   `TRUE`.
#'
#' @return Invisibly returns `data` if the check passes.
#'
#' @examples
#' check_values(data.frame(sex = c("Female", "Male")), "sex", c("Female", "Male"))
#' \dontrun{
#' check_values(data.frame(x = c("A", "B", "C")), "x", c("A", "B"))
#' }
#'
#' @export
check_values <- function(data, var, allowed, allow_na = TRUE) {
  stopifnot(is.data.frame(data))
  stopifnot(is.character(var), length(var) == 1)

  check_required_vars(data, var)

  values <- unique(data[[var]])

  if (isTRUE(allow_na)) {
    values <- values[!is.na(values)]
  }

  bad_values <- setdiff(values, allowed)

  if (length(bad_values) > 0) {
    stop(
      "Unexpected value(s) found in `", var, "`: ",
      paste(bad_values, collapse = ", "),
      call. = FALSE
    )
  }

  invisible(data)
}

#' Summarize variables in a data frame
#'
#' `skim_vars()` returns a compact summary of variables in a data frame,
#' including class, number of distinct values, and missingness.
#'
#' @param data A data frame.
#'
#' @return A data frame with one row per variable.
#'
#' @examples
#' skim_vars(mtcars)
#'
#' @export
skim_vars <- function(data) {
  stopifnot(is.data.frame(data))

  out <- data.frame(
    variable = names(data),
    class = vapply(data, function(x) paste(class(x), collapse = "/"), character(1)),
    n = nrow(data),
    n_distinct = vapply(data, function(x) length(unique(x)), integer(1)),
    n_missing = vapply(data, function(x) sum(is.na(x)), integer(1)),
    pct_missing = vapply(data, function(x) mean(is.na(x)) * 100, numeric(1)),
    stringsAsFactors = FALSE
  )

  rownames(out) <- NULL
  out
}

#' Check that one date variable occurs before another
#'
#' `check_date_order()` checks whether values in one date variable are less than
#' or equal to values in another date variable.
#'
#' @param data A data frame.
#' @param start A string giving the start date variable.
#' @param end A string giving the end date variable.
#' @param allow_equal Logical. If `TRUE`, start and end dates may be equal.
#'   Defaults to `TRUE`.
#' @param allow_na Logical. If `TRUE`, rows with missing start or end dates are
#'   ignored. Defaults to `TRUE`.
#'
#' @return Invisibly returns `data` if the check passes.
#'
#' @examples
#' df <- data.frame(start = as.Date("2026-01-01"), end = as.Date("2026-01-02"))
#' check_date_order(df, "start", "end")
#'
#' @export
check_date_order <- function(
    data,
    start,
    end,
    allow_equal = TRUE,
    allow_na = TRUE
) {
  stopifnot(is.data.frame(data))
  check_required_vars(data, c(start, end))

  start_date <- data[[start]]
  end_date <- data[[end]]

  if (isTRUE(allow_na)) {
    keep <- !is.na(start_date) & !is.na(end_date)
    start_date <- start_date[keep]
    end_date <- end_date[keep]
  }

  bad <- if (isTRUE(allow_equal)) {
    start_date > end_date
  } else {
    start_date >= end_date
  }

  if (any(bad, na.rm = TRUE)) {
    stop(
      "Date order check failed: `", start, "` must be ",
      if (isTRUE(allow_equal)) "<= " else "< ",
      "`", end, "`. Found ", sum(bad, na.rm = TRUE), " invalid row(s).",
      call. = FALSE
    )
  }

  invisible(data)
}

#' Flag values outside an expected range
#'
#' `flag_out_of_range()` returns rows where a numeric variable falls outside
#' a specified range.
#'
#' @param data A data frame.
#' @param var A string giving the variable name.
#' @param min Minimum allowed value. Defaults to `-Inf`.
#' @param max Maximum allowed value. Defaults to `Inf`.
#' @param allow_na Logical. If `TRUE`, missing values are not flagged. Defaults
#'   to `TRUE`.
#'
#' @return A data frame containing rows with out-of-range values.
#'
#' @examples
#' flag_out_of_range(data.frame(age = c(25, 200, NA)), "age", min = 0, max = 120)
#'
#' @export
flag_out_of_range <- function(
    data,
    var,
    min = -Inf,
    max = Inf,
    allow_na = TRUE
) {
  stopifnot(is.data.frame(data))
  check_required_vars(data, var)

  x <- data[[var]]

  bad <- x < min | x > max

  if (!isTRUE(allow_na)) {
    bad <- bad | is.na(x)
  } else {
    bad[is.na(bad)] <- FALSE
  }

  data[bad, , drop = FALSE]
}

#' Compare Values of a Variable Across Two Data Frames
#'
#' Compare the unique values of selected variables across two data frames and
#' identify which values appear in both data frames, only in the first data frame,
#' or only in the second data frame.
#'
#' @param df1 A data frame.
#' @param df2 A data frame.
#' @param var1 Character string giving the name of the variable to compare in
#'   `df1`.
#' @param var2 Optional character string giving the name of the variable to
#'   compare in `df2`. If omitted, `var1` is used.
#' @param df1_label Optional character string used to label `df1` in the output.
#'   If omitted, the object name passed to `df1` is used.
#' @param df2_label Optional character string used to label `df2` in the output.
#'   If omitted, the object name passed to `df2` is used.
#'
#' @return A tibble with one row per unique value found in either data frame and
#'   the following columns:
#'   \describe{
#'     \item{value}{The unique value found in one or both data frames.}
#'     \item{in_df1}{Logical indicator for whether the value appears in `df1`.}
#'     \item{in_df2}{Logical indicator for whether the value appears in `df2`.}
#'     \item{status}{Character label describing whether the value appears in
#'       both data frames, only in `df1`, or only in `df2`.}
#'   }
#'
#' @details
#' This function is useful for checking overlap between two datasets based on
#' identifiers, names, codes, categories, or other variables. It compares unique
#' values only, so duplicate values within either data frame do not affect the
#' result.
#'
#' By default, `compare_values()` uses the object names supplied to `df1` and
#' `df2` to label dataset-specific values in the `status` column. For example,
#' `compare_values(old_ndcs, new_ndcs, "ndc")` will return labels such as
#' `"Only in old_ndcs"` and `"Only in new_ndcs"`.
#'
#' If either data frame is passed as a more complex expression, such as a
#' filtered or transformed data frame, the automatically generated label may be
#' long or difficult to read. In those cases, use `df1_label` and `df2_label` to
#' provide shorter custom labels.
#'
#' @examples
#' antihtn_ndcs <- tibble::tibble(
#'   ndc = c("0001", "0002", "0003", "0004")
#' )
#'
#' antihtn_rxcui_ndcs <- tibble::tibble(
#'   ndc = c("0003", "0004", "0005", "0006")
#' )
#'
#' compare_values(antihtn_ndcs, antihtn_rxcui_ndcs, "ndc")
#'
#' @importFrom rlang .data
#'
#' @export
compare_values <- function(
    df1,
    df2,
    var1,
    var2 = var1,
    df1_label = deparse(substitute(df1)),
    df2_label = deparse(substitute(df2))
) {
  stopifnot(is.data.frame(df1))
  stopifnot(is.data.frame(df2))
  stopifnot(is.character(var1), length(var1) == 1)
  stopifnot(is.character(var2), length(var2) == 1)
  stopifnot(is.character(df1_label), length(df1_label) == 1)
  stopifnot(is.character(df2_label), length(df2_label) == 1)

  if (!var1 %in% names(df1)) {
    stop("`var1` must be a column in `df1`.", call. = FALSE)
  }

  if (!var2 %in% names(df2)) {
    stop("`var2` must be a column in `df2`.", call. = FALSE)
  }

  x <- df1 |>
    dplyr::distinct(.data[[var1]]) |>
    dplyr::pull(.data[[var1]])

  y <- df2 |>
    dplyr::distinct(.data[[var2]]) |>
    dplyr::pull(.data[[var2]])

  values <- union(x, y)

  tibble::tibble(
    value = values,
    in_df1 = values %in% x,
    in_df2 = values %in% y
  ) |>
    dplyr::mutate(
      status = dplyr::case_when(
        in_df1 & in_df2 ~ "In both",
        in_df1 & !in_df2 ~ paste("Only in", df1_label),
        !in_df1 & in_df2 ~ paste("Only in", df2_label)
      )
    )
}

#' Value Matching: Negated Match
#'
#' `%nin%` returns the negation of `%in%`. It is useful for filtering values
#' that are not present in a comparison vector.
#'
#' @param x A vector of values to match.
#' @param table A vector or list of values to compare against.
#'
#' @return A logical vector indicating whether each value of `x` is not present
#'   in `table`.
#'
#' @examples
#' c("a", "b", "c") %nin% c("a", "c")
#'
#' df <- data.frame(x = c("a", "b", "c"))
#' df[df$x %nin% c("a", "c"), ]
#'
#' @export
`%nin%` <- function(x, table) {
  !(x %in% table)
}

# Internal helpers
get_col_name <- function(x) {
  if (is.character(x)) {
    x[[1]]
  } else {
    deparse(substitute(x))
  }
}
