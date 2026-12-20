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
