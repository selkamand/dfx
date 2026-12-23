test_that("covered verbs warn once and operate on ungrouped frames", {
  data <- structure(
    data.frame(
      id = c("r1", "r2", "r3"),
      key = c("a", "a", "b"),
      value = c(2L, 1L, 3L)
    ),
    class = c("grouped_df", "rowwise_df", "data.frame"),
    groups = list(1:3)
  )
  rownames(data) <- NULL
  plain <- dfx::ungroup(data)
  check_callback <- function(frame) {
    expect_false(inherits(frame, c("grouped_df", "rowwise_df")))
    expect_null(attr(frame, "groups", exact = TRUE))
    TRUE
  }
  summary_callback <- function(frame) {
    check_callback(frame)
    list(n = nrow(frame))
  }
  operations <- alist(
    dfx::arrange(data, character()),
    dfx::filter(data, check_callback, by = "key"),
    dfx::distinct(data, "key"),
    dfx::column_to_rownames(data, "id"),
    dfx::count(data, "key"),
    dfx::summarise(data, summary_callback, by = "key")
  )

  for (operation in operations) {
    grouping_warnings <- list()
    result <- withCallingHandlers(eval(operation), warning = function(warning) {
      if (startsWith(conditionMessage(warning), "dfx removes group")) {
        grouping_warnings[[length(grouping_warnings) + 1L]] <<- warning
      } else {
        expect_match(
          conditionMessage(warning),
          "upcoming release",
          fixed = TRUE
        )
      }
      invokeRestart("muffleWarning")
    })
    expect_length(grouping_warnings, 1L)
    expect_identical(conditionCall(grouping_warnings[[1L]]), operation)
    expect_match(
      conditionMessage(grouping_warnings[[1L]]),
      "`dplyr::group_by()` and `dplyr::rowwise()`",
      fixed = TRUE
    )
    if (identical(operation[[1L]], quote(dfx::filter))) {
      expect_match(
        conditionMessage(grouping_warnings[[1L]]),
        "Filtering instead uses the grouping columns you supplied in `by`.",
        fixed = TRUE
      )
    } else if ("by" %in% names(operation)) {
      expect_match(
        conditionMessage(grouping_warnings[[1L]]),
        "Summarisation instead uses the grouping columns you supplied in `by`.",
        fixed = TRUE
      )
    } else {
      expect_match(
        conditionMessage(grouping_warnings[[1L]]),
        "`dfx::ungroup()`",
        fixed = TRUE
      )
    }
    check_callback(result)

    operation[[2L]] <- quote(plain)
    expected <- withCallingHandlers(
      eval(operation),
      warning = function(warning) {
        expect_match(
          conditionMessage(warning),
          "upcoming release",
          fixed = TRUE
        )
        invokeRestart("muffleWarning")
      }
    )
    expect_identical(result, expected)
  }
  expect_identical(
    dfx::summarise(plain, summary_callback, by = "key")$n,
    c(2L, 1L)
  )
  expect_identical(class(data), c("grouped_df", "rowwise_df", "data.frame"))
})

test_that("arrange explains how to silence its grouping warning", {
  data <- structure(data.frame(key = 1L), class = c("grouped_df", "data.frame"))
  condition <- tryCatch(dfx::arrange(data, "key"), warning = identity)
  expect_identical(
    conditionMessage(condition),
    paste0(
      "dfx removes groups added by `dplyr::group_by()` before sorting. ",
      "To silence this warning, call `dfx::ungroup()` on your input data frame ",
      "to explicitly remove any tidyverse groups before passing it to dfx functions."
    )
  )
})

test_that("rename checks its name map before forcing data", {
  expect_error(
    dfx::rename(stop("data was forced"), "value"),
    "must be a named vector",
    fixed = TRUE
  )
  expect_error(
    dfx::rename(stop("data was forced"), setNames("value", "")),
    "must be named",
    fixed = TRUE
  )
  data <- matrix(1:2, ncol = 1, dimnames = list(NULL, "value"))
  expected <- matrix(1:2, ncol = 1, dimnames = list(NULL, "new"))
  expect_identical(dfx::rename(data, c(new = "value")), expected)
})

test_that("rename leaves grouping state to the frame's name replacement method", {
  data <- data.frame(key = "a", value = 1L)
  class(data) <- c("grouped_df", "data.frame")
  attr(data, "groups") <- list(1L)
  expected <- data
  colnames(expected)[2L] <- "new"

  expect_warning(result <- dfx::rename(data, c(new = "value")), NA)
  expect_identical(result, expected)
})

test_that("keep_rows leaves grouping state to the frame's subset method", {
  data <- data.frame(key = c("a", "b"), value = 1:2)
  class(data) <- c("grouped_df", "data.frame")
  keep <- c(FALSE, TRUE)

  expect_warning(result <- dfx::keep_rows(data, keep), NA)
  expect_identical(result, slice_rows(data, keep))
})

test_that("named selection respects grouping returned by the frame's subset method", {
  register_frame_test_method("[", "dfx_regroup_probe", function(x, ...) {
    result <- NextMethod("[")
    structure(result, class = c("grouped_df", "data.frame"), groups = list(1L))
  })
  data <- structure(
    data.frame(value = 1L),
    class = c("grouped_df", "dfx_regroup_probe", "data.frame")
  )
  expected <- data["value"]
  colnames(expected) <- "new"
  expect_warning(result <- dfx::select(data, c(new = "value")), NA)
  expect_identical(result, expected)
})
