#' Remove tidyverse grouping from a data frame
#'
#' dfx does not support stateful grouping. Grouped operations (e.g.
#' [summarise()] or [filter()] all use a `by` argument.
#' To prevent users incorrectly assuming tidyverse groups
#' produced by `group_by()` or `rowwise()` will be respected,
#' dfx functions warn that grouping attributes will be ignored and removed
#' from the output data frame.
#' `dfx::ungroup()` makes it possible to explicitly strip tidyverse
#' attributes describing grouping and therefore avoid the warning without
#' taking an additional dependency on dplyr.
#'
#' @param data A data frame or tibble.
#' @return A data frame with attributes used for tidyverse grouping removed.
#'
#' @details
#' This function removes the tidyverse `groups` attribute when the
#' input has a `grouped_df` or `rowwise_df` class. Other classes are retained.
#'
#' @examples
#' dfx::ungroup(data.frame(value = 1:3))
#'
#' @export
ungroup <- function(data) {
  if (!is.data.frame(data)) {
    stop(simpleError("`data` must be a data.frame", call = sys.call()))
  }
  strip_df_grouping(data)
}

df_grouping_classes <- function(data) {
  intersect(c("grouped_df", "rowwise_df"), class(data))
}

# Remove stateful dplyr grouping from a data.frame without issuing a warning.
# Only remove the `groups` attribute when a grouping class is present, since
# an ungrouped data.frame can use that attribute for its own metadata.
strip_df_grouping <- function(data, grouping = df_grouping_classes(data)) {
  if (!length(grouping)) {
    return(data)
  }
  attr(data, "groups") <- NULL
  class(data) <- class(data)[!class(data) %in% grouping]
  data
}


# Remove any stateful grouping attached to a data.frame by
# dplyr::group_by or dplyr::rowwise() before a dfx verb (e.g. arrange /
# summarise) runs and warn these groups are being ignored.
ungroup_with_warning <- function(data, call, by, message_template = NULL) {
  grouping <- df_grouping_classes(data)
  if (!length(grouping)) {
    return(data)
  }
  modes <- c(
    grouped_df = "`dplyr::group_by()`",
    rowwise_df = "`dplyr::rowwise()`"
  )
  mode <- paste(modes[grouping], collapse = " and ")
  advice <- if (missing(by)) {
    "Call `dfx::ungroup()` explicitly to remove it before calling this function."
  } else if (is.null(by)) {
    "Use `by` to specify the grouping columns for this call."
  } else {
    "This operation uses the supplied `by` argument."
  }
  message <- if (!is.null(message_template)) {
    sprintf(message_template, mode)
  } else {
    paste0(
      "dfx removes grouping added by ",
      mode,
      " before this operation. ",
      advice
    )
  }
  warning(simpleWarning(message, call = call))
  strip_df_grouping(data, grouping)
}
