test_that("count counts single column", {
  df <- data.frame(x = c(2, 1, 1, 2, 1))
  out <- count(df, "x")
  expect_equal(out, data.frame(x = c(1, 2), n = c(3, 2)), ignore_attr = TRUE)
})

test_that("count counts multi columns", {
  df <- data.frame(x = c(2, 1, 1, 2, 1), y = c("A", "A", "A", "B", "B"))
  out <- count(df, c("x", "y"))

  expected <- data.frame(
    x = c(1, 1, 2, 2),
    y = c("A", "B", "A", "B"),
    n = c(2, 1, 1, 1)
  )

  expect_equal(out, expected, ignore_attr = TRUE)
})

test_that("count outputs keys in same type input original data.frame", {
  # Test Factors
  df <- data.frame(x = as.factor(c(2, 1, 1, 2, 1)))
  out <- count(df, "x")
  expect_true(is.factor(out$x))
  expect_equal(levels(out$x), c("1", "2"))

  # Test Characters
  df <- data.frame(x = as.character(c(2, 1, 1, 2, 1)))
  out <- count(df, "x")
  expect_true(is.character(out$x))

  # Test Date
  df <- data.frame(x = as.Date(c(2, 1, 1, 2, 1)))
  out <- count(df, "x")
  expect_s3_class(out$x, "Date")
})

test_that("count includes NA values", {
  df <- data.frame(x = c(2, 1, 1, 2, NA))
  out <- count(df, "x")
  expected <- data.frame(x = c(1, 2, NA), n = c(2, 2, 1))

  expect_equal(out, expected, ignore_attr = TRUE)
})

test_that("output includes empty levels with drop = FALSE", {
  df <- data.frame(x = factor("b", levels = c("a", "b", "c")))
  out <- count(df, "x", drop = FALSE)

  expect_equal(out$n, c(0, 1, 0))
  expect_equal(out$x, as.factor(c("a", "b", "c")))
})

test_that("output excludes empty levels with drop = TRUE", {
  df <- data.frame(x = factor("b", levels = c("a", "b", "c")))
  out <- count(df, "x", drop = TRUE)

  expect_equal(out$n, c(1))
  expect_equal(out$x, factor("b", levels = c("a", "b", "c")))
})


test_that("count adds 'n' attribute describing column name", {
  df <- data.frame(x = c(2, 1, 1, 2, 1))
  out <- count(df, "x")
  expected <- data.frame(x = c(1, 2), n = c(3, 2))

  attr(expected, "n") <- "n"
  expect_equal(out, expected, ignore_attr = FALSE)

  # When name argument is supplied the n attribute changes
  out2 <- count(df, "x", name = "bob")
  expected2 <- data.frame(x = c(1, 2), bob = c(3, 2))
  attr(expected2, "n") <- "bob"
  expect_equal(out2, expected2, ignore_attr = FALSE)
})

test_that("count sorts numeric keys numerically, not lexicographically", {
  df <- data.frame(x = c(10, 2, 1, 10))

  out <- count(df, "x")

  expected <- data.frame(
    x = c(1, 2, 10),
    n = c(1, 1, 2)
  )

  expect_equal(out, expected, ignore_attr = TRUE)
})


test_that("count works when counted column is named like an order argument", {
  df <- data.frame(decreasing = c("b", "a", "b"))

  out <- count(df, "decreasing")

  expected <- data.frame(
    decreasing = c("a", "b"),
    n = c(1, 2)
  )

  expect_equal(out, expected, ignore_attr = TRUE)
})

test_that("count validates drop", {
  df <- data.frame(x = 1)

  expect_error(count(df, "x", drop = NA), "`drop`")
  expect_error(count(df, "x", drop = c(TRUE, FALSE)), "`drop`")
  expect_error(count(df, "x", drop = "TRUE"), "`drop`")
})


test_that("count counts logical columns including missing values", {
  df <- data.frame(flag = c(TRUE, FALSE, TRUE, NA, FALSE, FALSE))

  out <- count(df, "flag")

  expected <- data.frame(
    flag = c(FALSE, TRUE, NA),
    n = c(3, 2, 1)
  )

  expect_type(out$flag, "logical")
  expect_equal(out, expected, ignore_attr = TRUE)
})

test_that("count preserves integer columns as integer", {
  df <- data.frame(x = c(-1L, 0L, -1L, 2L, 0L, 2L, 2L))

  out <- count(df, "x")

  expected <- data.frame(
    x = c(-1L, 0L, 2L),
    n = c(2, 2, 3)
  )

  expect_type(out$x, "integer")
  expect_equal(out, expected, ignore_attr = TRUE)
})

test_that("count preserves ordered factor columns", {
  df <- data.frame(
    priority = ordered(
      c("medium", "low", "medium", "high"),
      levels = c("low", "medium", "high")
    )
  )

  out <- count(df, "priority")

  expected <- data.frame(
    priority = ordered(
      c("low", "medium", "high"),
      levels = c("low", "medium", "high")
    ),
    n = c(1, 2, 1)
  )

  expect_true(is.ordered(out$priority))
  expect_equal(levels(out$priority), levels(df$priority))
  expect_equal(out, expected, ignore_attr = TRUE)
})

test_that("count preserves POSIXct columns and counts missing timestamps", {
  times <- as.POSIXct(
    c(
      "2020-01-01 01:00:00",
      "2020-01-01 01:00:00",
      "2020-06-01 12:30:00",
      NA,
      "2020-06-01 12:30:00"
    ),
    tz = "UTC"
  )

  df <- data.frame(when = times)

  out <- count(df, "when")

  expected <- data.frame(
    when = as.POSIXct(
      c(
        "2020-01-01 01:00:00",
        "2020-06-01 12:30:00",
        NA
      ),
      tz = "UTC"
    ),
    n = c(2, 2, 1)
  )

  expect_s3_class(out$when, "POSIXct")
  expect_equal(attr(out$when, "tzone"), "UTC")
  expect_equal(out, expected, ignore_attr = TRUE)
})

test_that("count distinguishes character NA from literal NA string", {
  df <- data.frame(
    x = c("", "NA", NA, "", "NA"),
    stringsAsFactors = FALSE
  )

  out <- count(df, "x")

  expected <- data.frame(
    x = c("", "NA", NA),
    n = c(2, 2, 1),
    stringsAsFactors = FALSE
  )

  expect_type(out$x, "character")
  expect_equal(out, expected, ignore_attr = TRUE)
})

test_that("count counts mixed non-character column types together", {
  df <- data.frame(
    day = as.Date(c(
      "2020-01-02",
      "2020-01-01",
      "2020-01-01",
      "2020-01-02",
      "2020-01-01"
    )),
    flag = c(TRUE, FALSE, TRUE, TRUE, TRUE)
  )

  out <- count(df, c("day", "flag"))

  expected <- data.frame(
    day = as.Date(c(
      "2020-01-01",
      "2020-01-01",
      "2020-01-02"
    )),
    flag = c(FALSE, TRUE, TRUE),
    n = c(1, 2, 2)
  )

  expect_s3_class(out$day, "Date")
  expect_type(out$flag, "logical")
  expect_equal(out, expected, ignore_attr = TRUE)
})

# test_that("count respects factor level order", {
#   df <- data.frame(
#     x = factor(
#       c("medium", "low", "medium"),
#       levels = c("medium", "low", "high")
#     )
#   )
#
#   out <- count(df, "x", drop = FALSE)
#
#   expected <- data.frame(
#     x = factor(
#       c("medium", "low", "high"),
#       levels = c("medium", "low", "high")
#     ),
#     n = c(2, 1, 0)
#   )
#
#   expect_equal(out, expected, ignore_attr = TRUE)
# })

test_that("count warns about row-wise evaluation and counts by columns", {
  data <- structure(
    data.frame(team = c("a", "a", "b"), id = c(1L, 1L, 1L)),
    class = c("rowwise_df", "data.frame")
  )

  expect_warning(
    result <- count(data, columns = "id"),
    paste0(
      "dfx removes groups added by `dplyr::rowwise()` before counting. ",
      "To silence this warning, call `dfx::ungroup()` on your input data frame ",
      "to explicitly remove any tidyverse groups before passing it to dfx functions."
    ),
    fixed = TRUE
  )
  expect_identical(result$id, 1L)
  expect_equal(result$n, 3)
})
