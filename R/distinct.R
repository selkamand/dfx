#' Keep distinct rows
#'
#' Keep only unique rows from a data frame.
#' This is similar to dplyr::distinct but considerably slower ;)
#'
#' @param data A data frame.
#' @param columns Names of columns to base uniqueness on. By default all columns
#' will be used. Zero-length vectors are explicitly rejected.
#'
#' @param keep_all Keep all columns?
#'
#' @return
#' A subset of the original data frame containing the first of each duplicated
#' row. Explicit row names are preserved and automatic row names are reset.
#'
#' @examples
#' distinct(iris, "Species")
#'
#' @details
#' Differences from dplyr version include:
#'  - dfx ignores names of `columns` vector instead of renaming those columns
#'    in the ouptut data frame.
#'
#' @md
#' @export
distinct <- function(data, columns = NULL, keep_all = FALSE) {
  # We need to answer two separate questions: which rows are duplicated,
  # and which columns should appear in the result (based on keep_all).

  # Save the public call so errors and warnings point to `distinct()`.
  call <- sys.call()

  # Assert data is a dataframe
  assert_dataframe(data, call = call)
  data <- ungroup_with_warning(
    data,
    call,
    message_template = paste0(
      "dfx removes groups added by %s before selecting distinct rows. ",
      "To silence this warning, call `dfx::ungroup()` on your input data frame ",
      "to explicitly remove any tidyverse groups before passing it to dfx functions."
    )
  )

  # keep_all must be either TRUE / FALSE. No exceptions.
  if (!is.logical(keep_all)) {
    stop(
      "`keep_all` must be either TRUE or FALSE, not an object of class: [",
      toString(class(keep_all)),
      "]"
    )
  }
  if (length(keep_all) != 1L) {
    stop(
      "`keep_all` must be either TRUE or FALSE, not an object of length: [",
      length(keep_all),
      "]"
    )
  }
  if (is.na(keep_all)) {
    stop("`keep_all` must be either TRUE or FALSE, not a missing value (NA)")
  }

  # Setting `columns` to NULL tells distinct to base uniqueness on all columns
  if (is.null(columns)) {
    # Grab 'all' columns (by making a vector that for a 3 column data.frame would be 1:3)
    columns <- seq_len(ncol(data))
  } else {
    assert_columns_sensible(columns, data, call = call)

    # An explicitly empty (e.g. `character(0)`) selection of columns
    # can come from calling code that found no matching column names.
    # Report it here to avoid silently making every row look like a duplicate.
    #
    # I considered other behavour for when `columns` has length of zero, but
    # we already have NULL defining 'all columns' and the intention of
    # setting `columns=character(0)` is ambiguous so we throw error to force
    # an explicit decision
    if (length(columns) == 0L) {
      stop(simpleError(
        "`columns` must contain at least one column name. Use `columns = NULL` to use all columns.",
        call = call
      ))
    }
  }

  # `duplicated` powers the distinct function - but it has limitations
  # we need to resolve. E.g. it can behave strangely on nested data-frame cols
  # and multidimensional arrays. Distinct_key_columns and distict_key_rows
  # helps
  n_rows <- nrow(data)
  rows <- if (n_rows < 2L) {
    # If theres only 0 or 1 rows just return all. By definition they are unique.
    seq_len(n_rows)
  } else {
    distinct_key_rows(distinct_key_columns(data[columns]))
  }

  # keep_all changes what columns we return but not which rows survive.
  output_columns <- if (keep_all) seq_len(ncol(data)) else columns

  result <- slice_rows(data, rows, output_columns)

  # Base R reports a negative row-name count for automatically numbered
  # rows. Reset those labels so retaining rows 1 and 3 gives output labels
  # 1 and 2. Explicit row names may carry meaning, so preserve them.
  if (.row_names_info(data) < 0L) {
    rownames(result) <- NULL
  }
  restore_df_attributes(result, data)
}

# Takes a list of columns and return an integer of row positions that
# identify the first row of for each distinct combination of comparison fields.
#
# `columns` should usually be calculated by `distinct_key_columns()`
# and fed into this function.
#
distinct_key_rows <- function(columns) {
  if (length(columns) == 0L) {
    # A row with no comparison fields is equal to every other row.
    return(1L)
  }

  # A value's first position is a shared integer code for all equal values.
  can_match <- vapply(columns, distinct_can_match, logical(1))
  columns[can_match] <- lapply(columns[can_match], function(x) match(x, x))
  if (!all(can_match)) {
    # Matching list or expression values can conflate different R types.
    # Compare those fields structurally alongside the integer codes.
    row_keys <- do.call(
      Map,
      c(list(list), columns[!can_match], columns[can_match])
    )
    return(which(!duplicated(row_keys)))
  }

  if (length(columns) == 1L) {
    codes <- columns[[1L]]
    return(which(codes == seq_along(codes)))
  }

  # Stable radix ordering puts each key's first input row at the start of its
  # run. Compare neighboring codes, then return positions in input order.
  ordered <- do.call(order, c(columns, list(method = "radix")))
  changed <- Reduce(`|`, lapply(columns, function(x) diff(x[ordered]) != 0L))
  sort.int(ordered[c(TRUE, changed)], method = "radix")
}

distinct_can_match <- function(column) {
  if (!is.object(column)) {
    return(is.atomic(column))
  }

  # A class-specific mtfrm() method supplies the values used by match().
  # The default method formats objects as text and can lose distinctions.
  if (!exists("mtfrm", envir = baseenv(), inherits = FALSE)) {
    return(FALSE)
  }
  any(vapply(
    class(column),
    function(class_name) {
      !is.null(utils::getS3method("mtfrm", class_name, optional = TRUE))
    },
    logical(1)
  ))
}

# Iteratively expand each of the columns distinctness will be based on.
#
# Input:
#   - `columms` is a data frame with the set of columns to base.
#      uniqueness on. Some of these may be list-columns or nested data-frame
#      cols.
#
# What it does
#   - go through each data.frame column.
#   - If that column is a  multidimensional datastructure (3d array / nested df
#   / etc.) then recursively split it into a multiple columns.
#
# Output:
#   - an unnamed list with 1 element for every column we'll compute uniqueness
#   based on. Any nested data.frame cols or other multidimensional cols in the
#   input dataframe will be split into multiple different entries on this list
#   (1 per col).
distinct_key_columns <- function(columns) {
  parts <- lapply(columns, function(column) {
    if (is.data.frame(column)) {
      # Compare the fields of a packed frame without the frame's row names.
      return(distinct_key_columns(column))
    }

    if (is.array(column)) {
      # Reshape without coercion so an explicit NA factor level stays
      # distinguishable from a missing factor code.
      shape <- dim(column)
      dim(column) <- c(shape[1L], prod(shape[-1L]))
      fields <- lapply(seq_len(ncol(column)), function(i) column[, i])
      return(distinct_key_columns(fields))
    }

    # Version ranks ignore trailing zero components. POSIXlt calendar fields
    # can differ even when two values represent the same instant.
    if (inherits(column, "numeric_version")) {
      return(list(xtfrm(column)))
    }
    if (inherits(column, "POSIXlt")) {
      return(list(as.double(as.POSIXct(column))))
    }

    if (
      inherits(column, c("factor", "Date", "POSIXct", "difftime")) ||
        identical(class(column), "AsIs")
    ) {
      column <- unclass(column)
    }

    if (is.complex(column) && !is.object(column)) {
      # match() can collapse complex values with different missing components.
      return(list(Re(column), Im(column)))
    }

    list(column)
  })

  # Keep each list column intact when joining the comparison fields.
  unlist(parts, recursive = FALSE, use.names = FALSE)
}
