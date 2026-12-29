test_that("relocate moves columns to the front or beside one anchor", {
  data <- data.frame(a = 1L, b = 2L, c = 3L, d = 4L)

  expect_identical(
    dfx::relocate(data, "d"),
    data[c("d", "a", "b", "c")]
  )
  expect_identical(
    dfx::relocate(data, "d", before = NULL, after = NULL),
    data[c("d", "a", "b", "c")]
  )
  expect_identical(
    dfx::relocate(data, "d", "b"),
    data[c("a", "d", "b", "c")]
  )
  expect_identical(
    dfx::relocate(data, "d", before = "b", after = NULL),
    data[c("a", "d", "b", "c")]
  )
  expect_identical(
    dfx::relocate(data, "d", before = NULL, after = "b"),
    data[c("a", "b", "d", "c")]
  )
  expect_identical(
    dfx::relocate(data, "d", before = "a"),
    data[c("d", "a", "b", "c")]
  )
  expect_identical(
    dfx::relocate(data, "a", after = "d"),
    data[c("b", "c", "d", "a")]
  )
  expect_identical(
    dfx::relocate(data, c("a", "b"), after = "c"),
    data[c("c", "a", "b", "d")]
  )
  expect_identical(
    dfx::relocate(data, c("d", "c"), before = "b"),
    data[c("a", "d", "c", "b")]
  )
})

test_that("relocate uses the original split when the anchor is moving", {
  data <- data.frame(a = 1L, b = 2L, c = 3L, d = 4L, e = 5L)

  expect_identical(
    dfx::relocate(data, c("e", "b"), after = "b"),
    data[c("a", "e", "b", "c", "d")]
  )
  expect_identical(
    dfx::relocate(data, c("e", "b"), before = "b"),
    data[c("a", "e", "b", "c", "d")]
  )
  expect_identical(
    dfx::relocate(data, c("b", "e"), before = "b"),
    data[c("a", "b", "e", "c", "d")]
  )
  expect_identical(
    dfx::relocate(data, c("a", "d", "e"), after = "d"),
    data[c("b", "c", "a", "d", "e")]
  )
  expect_identical(
    dfx::relocate(data, rev(names(data)), before = "c"),
    data[c("e", "d", "c", "b", "a")]
  )
})

test_that("relocate keeps column values, row names, and untouched labels", {
  data <- data.frame(
    a = 1:2,
    b = factor(c("x", "y")),
    c = c(TRUE, FALSE),
    d = 3:4,
    row.names = c("r2", "r1")
  )
  expected <- data.frame(
    b = data$b,
    a = data$a,
    c = data$c,
    d = data$d,
    row.names = rownames(data)
  )
  names(data) <- c("", "b", NA_character_, "d")
  names(expected) <- c("b", "", NA_character_, "d")

  expect_identical(dfx::relocate(data, c(alias = "b")), expected)
  expect_identical(
    dfx::relocate(data, "b", before = "d"),
    data[c(1L, 3L, 2L, 4L)]
  )
})

test_that("relocate ignores the name attached to an anchor", {
  data <- data.frame(a = 1L, b = 2L)

  expect_identical(
    dfx::relocate(data, "a", after = c(alias = "b")),
    data[c("b", "a")]
  )
})

test_that("relocate handles zero-row, one-column, and zero-column frames", {
  empty_rows <- data.frame(a = integer(), b = integer())
  one_column <- data.frame(a = 1L)
  empty_columns <- data.frame()

  expect_identical(dfx::relocate(empty_rows, "b"), empty_rows[c("b", "a")])
  expect_identical(dfx::relocate(one_column, "a"), one_column)
  expect_identical(dfx::relocate(empty_columns, character()), empty_columns)
  expect_identical(
    dfx::relocate(one_column, character(), before = "a"),
    one_column
  )
})

test_that("relocate dispatches one integer column subset for a changed order", {
  methods <- asNamespace("base")[[".__S3MethodsTable__."]]
  method_name <- "[.dfx_relocate_probe"
  previous <- get0(method_name, envir = methods, inherits = FALSE)
  withr::defer({
    if (is.null(previous)) {
      rm(list = method_name, envir = methods)
    } else {
      assign(method_name, previous, envir = methods)
    }
  })

  calls <- list()
  registerS3method(
    "[",
    "dfx_relocate_probe",
    function(x, i) {
      calls[[length(calls) + 1L]] <<- i
      result <- NextMethod("[")
      attr(result, "obsolete") <- NULL
      result
    },
    envir = asNamespace("base")
  )

  data <- structure(
    data.frame(a = 1L, b = 2L),
    class = c("dfx_relocate_probe", "data.frame"),
    obsolete = TRUE
  )
  expect_identical(dfx::relocate(data, "a"), data)
  expect_identical(dfx::relocate(data, character(), after = "b"), data)
  expect_length(calls, 0L)
  result <- dfx::relocate(data, "b")
  expect_s3_class(result, "dfx_relocate_probe")
  expect_identical(names(result), c("b", "a"))
  expect_null(attr(result, "obsolete", exact = TRUE))
  expect_identical(calls, list(c(2L, 1L)))
})

test_that("relocate rejects two supplied anchors, even for an empty move", {
  data <- data.frame(x = 1L, anchor = 2L, other = 3L)

  expect_snapshot(error = TRUE, cran = TRUE, {
    dfx::relocate(
      data,
      "x",
      before = "anchor",
      after = "other"
    )
  })
  expect_snapshot(error = TRUE, cran = TRUE, {
    dfx::relocate(
      data,
      character(),
      before = "anchor",
      after = "anchor"
    )
  })
})

test_that("relocate identifies an invalid anchor argument", {
  data <- data.frame(x = 1L, anchor = 2L, other = 3L)

  expect_snapshot(error = TRUE, cran = TRUE, {
    dfx::relocate(data, "x", before = character())
  })
  expect_snapshot(error = TRUE, cran = TRUE, {
    dfx::relocate(data, "x", after = c("anchor", "other"))
  })
  expect_snapshot(error = TRUE, cran = TRUE, {
    dfx::relocate(data, "x", before = 1L)
  })
  expect_snapshot(error = TRUE, cran = TRUE, {
    dfx::relocate(data, "x", after = matrix("anchor"))
  })
  expect_snapshot(error = TRUE, cran = TRUE, {
    dfx::relocate(data, "x", before = NA_character_)
  })
  expect_snapshot(error = TRUE, cran = TRUE, {
    dfx::relocate(data, "x", after = "")
  })
  expect_snapshot(error = TRUE, cran = TRUE, {
    dfx::relocate(data, character(), before = "unknown")
  })
  expect_snapshot(error = TRUE, cran = TRUE, {
    dfx::relocate(data, "x", after = "anch")
  })
})

test_that("relocate applies shared validation before checking anchors", {
  data <- data.frame(x = 1L)

  expect_snapshot(error = TRUE, cran = TRUE, {
    dfx::relocate(1L, 2L)
  })
  duplicate <- data.frame(x = 1L, x = 2L, check.names = FALSE)
  expect_snapshot(error = TRUE, cran = TRUE, {
    dfx::relocate(duplicate, "x")
  })
  table <- structure(data, class = c("data.table", "data.frame"))
  expect_snapshot(error = TRUE, cran = TRUE, {
    dfx::relocate(table, "x")
  })
  expect_snapshot(error = TRUE, cran = TRUE, {
    dfx::relocate(
      data,
      "unknown",
      before = "x",
      after = "x"
    )
  })
  expect_snapshot(error = TRUE, cran = TRUE, {
    dfx::relocate(data, c("x", "x"))
  })
  expect_error(
    dfx::relocate(data, matrix("x"), before = "x", after = "x"),
    "^`columns` must be a character vector",
    class = "simpleError"
  )
})

test_that("relocate validation reports the caller's call", {
  data <- data.frame(x = 1L)

  call <- quote(dfx::relocate(data, character(), after = "unknown"))
  error <- tryCatch(eval(call), error = identity)
  expect_identical(conditionCall(error), call)
})

test_that("relocate preserves custom frame attributes for moves and no-ops", {
  data <- data.frame(a = 1:2, b = 3:4, row.names = c("r2", "r1"))
  attr(data, "source") <- "fixture"
  attr(data, "metadata") <- list(version = 1L)

  expected <- data.frame(b = 3:4, a = 1:2, row.names = c("r2", "r1"))
  attr(expected, "source") <- "fixture"
  attr(expected, "metadata") <- list(version = 1L)

  expect_identical(dfx::relocate(data, "b"), expected)
  expect_identical(dfx::relocate(data, "a", after = "b"), expected)
  expect_identical(dfx::relocate(data, "a"), data)
  expect_identical(dfx::relocate(data, character()), data)
})
