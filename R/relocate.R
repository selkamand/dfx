#' Change the order of columns in a data frame.
#'
#' Move columns to the front of a data frame, or before / after a specific
#' column.
#'
#' @param data A data frame.
#' @param columns A character vector describing which columns to relocate.
#' @param before,after Name of column to place `columns` before or after.
#'   By default columns will be placed at the front of the data frame.
#'   Only one of these arguments (`before` or `after`) should be supplied.
#'
#' @details
#' Differences from dplyr relocate include:
#'  - `data.table` objects are rejected.
#'
#' @return A data frame with columns repositioned.
#'
#' @examples
#' names(dfx::relocate(iris, "Species"))
#' names(dfx::relocate(iris, "Species", before = "Sepal.Width"))
#' names(dfx::relocate(iris, "Species", after = "Sepal.Width"))
#' names(dfx::relocate(iris, c("Species", "Sepal.Width"), after = "Sepal.Width"))
#'
#' @export
relocate <- function(data, columns, before = NULL, after = NULL) {
  call <- sys.call()
  assert_dataframe(data, call = call)
  assert_columns_sensible(columns, data, call = call)

  if (!is.null(before) && !is.null(after)) {
    stop(simpleError("Supply only one of `before` or `after`", call = call))
  }

  column_names <- colnames(data)
  # The anchor column (passed to before/after) may also be in set of columns to
  # relocate. In this case, its original position determines which stationary
  # columns go on either side of the moving block.
  #
  # We do this to match dplyr::relocate behaviour
  split <- 0L
  if (!is.null(before)) {
    split <- relocate_anchor_position(before, "before", column_names, call) - 1L
  } else if (!is.null(after)) {
    split <- relocate_anchor_position(after, "after", column_names, call)
  }

  if (length(columns) == 0L) {
    return(data)
  }

  positions <- seq_along(column_names)
  moving <- match(columns, column_names)
  stationary <- setdiff(positions, moving)
  column_order <- c(
    stationary[stationary <= split],
    moving,
    stationary[stationary > split]
  )

  if (identical(column_order, positions)) {
    return(data)
  }

  restore_df_attributes(data[column_order], data)
}

relocate_anchor_position <- function(anchor, argument, column_names, call) {
  if (!is.vector(anchor, mode = "character") || length(anchor) != 1L) {
    stop(simpleError(
      paste0(
        "`",
        argument,
        "` must be a length-one character vector with no attributes other than names"
      ),
      call = call
    ))
  }

  if (is.na(anchor) || !nzchar(anchor)) {
    stop(simpleError(
      paste0("`", argument, "` must be a nonempty, nonmissing column name"),
      call = call
    ))
  }

  position <- match(anchor, column_names)
  if (is.na(position)) {
    stop(simpleError(
      paste0(
        "Could not find the column named by `",
        argument,
        "` in `data`: ",
        encodeString(anchor, quote = '"')
      ),
      call = call
    ))
  }

  position
}
