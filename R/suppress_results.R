# suppress_results() ----
#' Suppress small numbers and flag unreliable estimates
#'
#' @description
#' Applies primary suppression (small numerators or denominators), optional
#' secondary suppression (so that suppressed values cannot be found by
#' subtraction), and flags estimates with low reliability.
#'
#' Suppressed rows are marked `suppression = '^'` and unreliable rows are marked
#' `caution = '!'`.
#'
#' @param ph.data A data.table or data.frame of summary results, with one row
#' per estimate.
#' @param columns_to_suppress Character vector. The column(s) set to `NA` in
#' suppressed rows. Include every column that could reveal the numerator (e.g.,
#' the numerator itself, the rate, and its confidence interval). Required unless
#' `flag_only = TRUE`.
#' @param suppress_range Integer vector of length 2. The minimum and maximum
#' numerator (or denominator) to suppress.
#'
#' The default is `suppress_range = c(1, 9)`.
#' @param secondary Logical vector of length 1. Should secondary suppression be
#' applied?
#'
#' The default is `secondary = TRUE`.
#' @param secondary_ids The column(s) that define the sets of rows that add up to a
#' total, for secondary suppression. Rows with the same values in these columns are one
#' set. Do **not** include the column whose values add up (e.g., to protect
#' race/ethnicity within each region and year, use `c("region", "year")`, not
#' `c("region", "year", "race")`). Either:
#'  - a character vector, when rows add up in one direction; or
#'  - a list of character vectors, when rows add up in more than one direction. For
#'    example, for a region x sex table for each year, use
#'    `list(c("year", "region"), c("year", "sex"))`.
#'
#' Required when `secondary = TRUE`.
#' @param secondary_rows Optional logical vector with one value per row of
#' `ph.data`. Only `TRUE` rows are used for secondary suppression. Use it to leave
#' out categories that overlap (e.g., race alone or in combination), because they do
#' not add up to a total. Primary suppression still applies to every row.
#'
#' The default is `secondary_rows = NULL`, which uses all rows.
#' @param flag_only Logical vector of length 1. When `TRUE`, rows are flagged in the
#' `suppression` column, but no values are set to `NA`.
#'
#' The default is `flag_only = FALSE`.
#' @param numerator_col Character vector of length 1. The name of the numerator column.
#'
#' The default is `numerator_col = "numerator"`.
#' @param denominator_col Character vector of length 1, or `NULL` to only use the
#' numerator for primary suppression.
#'
#' The default is `denominator_col = "denominator"`.
#' @param rse_col Character vector of length 1, or `NULL` to skip the `caution`
#' column. The name of the relative standard error column, as a percent (e.g., `30`,
#' not `0.3`).
#'
#' The default is `rse_col = "rse"`.
#'
#' @details
#' **Why secondary suppression?** If a table shows 105 deaths in total and 100 among
#' females, hiding the 5 deaths among males does not help, because 105 - 100 = 5.
#' A second value must also be hidden.
#'
#' **Rule:** A set may not have exactly one suppressed row. When it does, the row
#' with the smallest numerator, other than zero, is also suppressed. When `secondary_ids`
#' is a list, this can leave exactly one suppressed row in a different set (e.g., the
#' same sex in the other regions), so the check is repeated until no more rows need
#' to be suppressed.
#'
#' **Include rows with totals when they will be published.** The total row should
#' be in the same set as the rows that add up to it. For example, code sex as
#' `"Female"`, `"Male"`, and `"Total"`. A total is then treated like any other row
#' in the set. This matters because a hidden total can be found by adding up
#' its parts. If there is no total row, the total is assumed to be known.
#'
#' **Zeros are never used for secondary suppression.** Zeros are normally
#' published, so hiding one protects nothing. If a set has no other value to
#' hide, it is left alone and a message gives the number of such sets. (If the total
#' row is included, this can't happen in a table that adds up: when every
#' other part is zero, the total equals the suppressed value, so it is suppressed too.)
#'
#' **Missing numerators** (`NA`) are never suppressed, and are not counted as hidden
#' values.
#'
#' **Limitations**
#'  - It only protects against subtraction within the sets defined by `secondary_ids`.
#'    In a region x sex table, `secondary_ids = "region"` protects each region, but a
#'    suppressed value might still be found by subtracting within a sex. Use a list to
#'    protect both. It does not know about other tables.
#'  - If a set has exactly two suppressed values and both are 1, they can be found,
#'    because they sum to 2 and a zero would have been shown.
#'  - Suppress estimates *before* calculating ratios, differences, etc. Otherwise, a
#'    published ratio and its reference rate can reveal a suppressed rate.
#'
#' **Caution flag:** rows with a relative standard error of 30% or more, or a numerator of zero.
#'
#' @return A data.table with the rows and columns of `ph.data`, in the same order, plus
#' `suppression` (`'^'` or `NA`) and, unless `rse_col = NULL`, `caution` (`'!'` or `NA`).
#'
#' @export
#'
#' @examples
#' library(data.table)
#'
#' # Deaths by region and sex, including totals
#' dt <- data.table(region = rep(c('East', 'North', 'Total'), each = 3),
#'                  sex = rep(c('Female', 'Male', 'Total'), 3),
#'                  deaths = c(5, 40, 45, 30, 35, 65, 35, 75, 110))
#'
#' # Primary suppression only: 45 - 40 reveals the 5 deaths among females in East
#' res1 <- suppress_results(ph.data = dt,
#'                          columns_to_suppress = 'deaths',
#'                          numerator_col = 'deaths',
#'                          denominator_col = NULL,
#'                          rse_col = NULL)
#' dcast(res1, region ~ sex, value.var = 'deaths')
#'
#' # Secondary suppression within regions only: 35 - 30 still reveals the 5 deaths
#' res2 <- suppress_results(ph.data = dt,
#'                          columns_to_suppress = 'deaths',
#'                          secondary = TRUE,
#'                          secondary_ids = 'region',
#'                          numerator_col = 'deaths',
#'                          denominator_col = NULL,
#'                          rse_col = NULL)
#' dcast(res2, region ~ sex, value.var = 'deaths')
#'
#' # Secondary suppression within regions and within sexes
#' res3 <- suppress_results(ph.data = dt,
#'                          columns_to_suppress = 'deaths',
#'                          secondary = TRUE,
#'                          secondary_ids = list('region', 'sex'),
#'                          numerator_col = 'deaths',
#'                          denominator_col = NULL,
#'                          rse_col = NULL)
#' dcast(res3, region ~ sex, value.var = 'deaths')
#'
suppress_results <- function(ph.data,
                             columns_to_suppress = NULL,
                             suppress_range = c(1, 9),
                             secondary = TRUE,
                             secondary_ids = NULL,
                             secondary_rows = NULL,
                             flag_only = FALSE,
                             numerator_col = 'numerator',
                             denominator_col = 'denominator',
                             rse_col = 'rse') {
  # Validate arguments ----
  ## ph.data ----
  if (missing(ph.data) || !is.data.frame(ph.data)) {
    stop("\n\U1F6D1 `ph.data` must be a data.frame or a data.table.")
  }

  ## secondary & flag_only ----
  if (!is.logical(secondary) || length(secondary) != 1 || is.na(secondary)) {
    stop("\n\U1F6D1 `secondary` must be TRUE or FALSE.")
  }
  if (!is.logical(flag_only) || length(flag_only) != 1 || is.na(flag_only)) {
    stop("\n\U1F6D1 `flag_only` must be TRUE or FALSE.")
  }

  ## suppress_range ----
  if (!is.numeric(suppress_range) || length(suppress_range) != 2 || anyNA(suppress_range) ||
      any(suppress_range %% 1 != 0) || suppress_range[1] < 0 || suppress_range[1] > suppress_range[2]) {
    stop("\n\U1F6D1 `suppress_range` must be two non-negative integers, smallest first, e.g., c(1, 9).")
  }

  ## numerator_col, denominator_col, & rse_col ----
  check_numeric_col <- function(col, arg) {
    if (!is.character(col) || length(col) != 1 || is.na(col)) {
      stop("\n\U1F6D1 `", arg, "` must be the name of a single column.", call. = FALSE)
    }
    if (!col %in% names(ph.data)) {
      stop("\n\U1F6D1 `", arg, "` ('", col, "') is not a column in `ph.data`.", call. = FALSE)
    }
    if (!is.numeric(ph.data[[col]])) {
      stop("\n\U1F6D1 `", arg, "` ('", col, "') must be a numeric column.", call. = FALSE)
    }
  }
  check_numeric_col(numerator_col, 'numerator_col')
  if (!is.null(denominator_col)) check_numeric_col(denominator_col, 'denominator_col')
  if (!is.null(rse_col)) check_numeric_col(rse_col, 'rse_col')

  ## columns_to_suppress ----
  if (isFALSE(flag_only)) {
    if (!is.character(columns_to_suppress) || length(columns_to_suppress) == 0) {
      stop("\n\U1F6D1 `columns_to_suppress` must be a character vector of column names, unless `flag_only = TRUE`.")
    }
    # This is an error, not a warning, because a typo could cause a small number to be published
    missing_cols <- setdiff(columns_to_suppress, names(ph.data))
    if (length(missing_cols) > 0) {
      stop("\n\U1F6D1 The following `columns_to_suppress` are not in `ph.data`: ",
           paste(missing_cols, collapse = ', '), '.')
    }
    if (!numerator_col %in% columns_to_suppress) {
      warning("\n\u26A0\ufe0f The numerator ('", numerator_col, "') is not in `columns_to_suppress`, ",
              "so small numbers will still be visible.", call. = FALSE)
    }
  }

  ## secondary_ids & secondary_rows ----
  if (isTRUE(secondary)) {
    # Treat one set of columns as a list with one element, so both can use the same code
    id_sets <- if (is.list(secondary_ids)) secondary_ids else list(secondary_ids)
    valid_sets <- vapply(id_sets, function(ids) is.character(ids) && length(ids) > 0, logical(1))
    if (length(id_sets) == 0 || !all(valid_sets)) {
      stop("\n\U1F6D1 When `secondary = TRUE`, `secondary_ids` must be a character vector of column names, ",
           "or a list of them.")
    }
    missing_ids <- setdiff(unlist(id_sets), names(ph.data))
    if (length(missing_ids) > 0) {
      stop("\n\U1F6D1 The following `secondary_ids` are not in `ph.data`: ",
           paste(missing_ids, collapse = ', '), '.')
    }
    if (is.null(secondary_rows)) secondary_rows <- rep(TRUE, nrow(ph.data))
    if (!is.logical(secondary_rows) || length(secondary_rows) != nrow(ph.data)) {
      stop("\n\U1F6D1 `secondary_rows` must be a logical vector with one value per row of `ph.data`.")
    }
  }

  # Copy ph.data so the original isn't modified by reference ----
  results <- data.table::setDT(data.table::copy(ph.data))

  overwritten <- intersect(c('suppression', if (!is.null(rse_col)) 'caution'), names(results))
  if (length(overwritten) > 0) {
    warning("\n\u26A0\ufe0f Existing column(s) will be overwritten: ", paste(overwritten, collapse = ', '), '.',
            call. = FALSE)
    results[, (overwritten) := NULL]
  }

  # Primary suppression ----
  results[, suppression := NA_character_]
  for (col in c(numerator_col, denominator_col)) {
    results[data.table::between(get(col), suppress_range[1], suppress_range[2]), suppression := '^']
  }

  # Secondary suppression ----
  if (isTRUE(secondary)) {
    results[, .use_row := secondary_rows %in% TRUE] # %in% so that NA becomes FALSE

    # Hiding a row to protect one set can expose another set (e.g., the same sex in other
    # regions), so repeat until a full pass through `id_sets` does not hide any more rows.
    # This always ends because each pass must hide at least one more row to continue.
    repeat {
      n_newly_hidden <- 0
      n_unprotected <- 0

      for (ids in id_sets) {
        # A set is exposed when it has exactly one suppressed row, because that value can be
        # found by subtracting the other rows from the total. (A set with only one row has
        # nothing to subtract.)
        results[.use_row == TRUE,
                .exposed := sum(!is.na(suppression)) == 1 & .N > 1,
                by = ids]

        # Rows that could be hidden to protect an exposed set. Zeros are never hidden because
        # they are normally published, so hiding one protects nothing.
        results[, .candidate := .exposed %in% TRUE & is.na(suppression) & get(numerator_col) > 0]

        # Hide the candidate with the smallest numerator. which.min() returns the first when
        # there are ties, so only one row is hidden per set.
        rows_to_hide <- results[.candidate == TRUE,
                                list(row_id = .I[which.min(get(numerator_col))]),
                                by = ids]$row_id
        results[rows_to_hide, suppression := '^']

        n_newly_hidden <- n_newly_hidden + length(rows_to_hide)
        n_exposed <- data.table::uniqueN(results[.exposed == TRUE], by = ids)
        n_unprotected <- n_unprotected + n_exposed - length(rows_to_hide)
      }

      if (n_newly_hidden == 0) break
    }

    # Tell the user about sets that could not be protected
    if (n_unprotected > 0) {
      message("\u2139\ufe0f ", format(n_unprotected, big.mark = ','), " set(s) have one suppressed row, but no other row ",
              "to suppress because the rest are zero or missing.\n",
              "If their totals will be published, add rows with the totals to `ph.data`.")
    }

    results[, c('.use_row', '.exposed', '.candidate') := NULL]
  }

  # Apply suppression ----
  if (isFALSE(flag_only)) {
    results[suppression == '^', (columns_to_suppress) := NA]
  }

  # Caution flag for low reliability ----
  # After suppression, so suppressed rows are not flagged when their RSE was also set to NA
  if (!is.null(rse_col)) {
    results[, caution := NA_character_]
    results[get(rse_col) >= 30 | get(numerator_col) == 0, caution := '!']
  }

  # Return object ----
  return(results[])
}

