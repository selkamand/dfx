test_that("ungroup removes only tidyverse grouping state", {
  plain <- structure(
    data.frame(value = 1:2, row.names = c("r2", "r1")),
    source = list(label = "fixture")
  )
  tibble <- structure(plain, class = c("tbl_df", "tbl", "data.frame"))

  for (mode in c("grouped_df", "rowwise_df")) {
    data <- structure(
      tibble,
      class = c(mode, class(tibble)),
      groups = list(1:2)
    )
    expect_warning(result <- dfx::ungroup(data), NA)
    expect_identical(result, tibble)
    expect_identical(dfx::ungroup(result), result)
    expect_identical(attr(data, "groups"), list(1:2))
  }

  custom <- structure(plain, class = c("my_frame", "grouped_df", "data.frame"))
  expect_identical(
    dfx::ungroup(custom),
    structure(plain, class = c("my_frame", "data.frame"))
  )
  empty <- data.frame(value = integer())
  expect_identical(
    dfx::ungroup(structure(empty, class = c("rowwise_df", "data.frame"))),
    empty
  )
})

test_that("ungroup leaves an unrelated groups attribute on an ungrouped frame", {
  data <- structure(data.frame(value = 1L), groups = "custom metadata")
  expect_warning(result <- dfx::ungroup(data), NA)
  expect_identical(result, data)
})

test_that("ungroup rejects non-frame inputs at the public call", {
  expect_snapshot(error = TRUE, cran = TRUE, {
    dfx::ungroup(1L)
  })
})

test_that("ungroup_with_warning supplies its default warning without a template", {
  plain <- data.frame(value = 1L)
  grouped <- structure(
    plain,
    class = c("grouped_df", "data.frame"),
    groups = list(1L)
  )
  call <- quote(ungroup_with_warning(grouped))
  warnings <- list()
  result <- withCallingHandlers(
    ungroup_with_warning(grouped, call = call),
    warning = function(condition) {
      warnings[[length(warnings) + 1L]] <<- condition
      invokeRestart("muffleWarning")
    }
  )

  expect_length(warnings, 1L)
  expect_identical(conditionCall(warnings[[1L]]), call)
  expect_identical(
    conditionMessage(warnings[[1L]]),
    paste0(
      "dfx removes grouping added by `dplyr::group_by()` before this operation. ",
      "Call `dfx::ungroup()` explicitly to remove it before calling this function."
    )
  )
  expect_identical(result, plain)
})
