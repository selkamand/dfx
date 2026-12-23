test_that("distinct uses all columns by default and preserves row order", {
  data <- data.frame(
    id = c(2L, 1L, 2L, 2L),
    value = c("b", "a", "b", "c")
  )

  expected <- data.frame(
    id = c(2L, 1L, 2L),
    value = c("b", "a", "c")
  )

  expect_identical(distinct(data), expected)
})

test_that("distinct returns only the selected column by default", {
  data <- data.frame(
    id = c(2L, 1L, 2L),
    value = c("b", "a", "c")
  )

  expected <- data.frame(id = c(2L, 1L))

  expect_identical(distinct(data, columns = "id"), expected)
})

test_that("distinct preserves the original column name for a named selection", {
  data <- data.frame(
    id = c(2L, 2L, 1L),
    value = c("first", "duplicate", "last")
  )
  expected <- data.frame(id = c(2L, 1L))

  expect_identical(distinct(data, columns = c(new_id = "id")), expected)
})

test_that("distinct preserves non-syntactic column names", {
  data <- data.frame(
    `sample id` = c(2L, 2L, 1L),
    value = c("first", "duplicate", "last"),
    check.names = FALSE
  )
  expected <- data.frame(`sample id` = c(2L, 1L), check.names = FALSE)

  expect_identical(distinct(data, columns = "sample id"), expected)
})

test_that("distinct keeps the first row for each key with keep_all = TRUE", {
  data <- data.frame(
    id = c(2L, 1L, 2L),
    value = c("b", "a", "c")
  )

  expected <- data.frame(
    id = c(2L, 1L),
    value = c("b", "a")
  )

  expect_identical(distinct(data, columns = "id", keep_all = TRUE), expected)
})

test_that("distinct treats matrix(TRUE) as TRUE for keep_all", {
  data <- data.frame(id = c(2L, 1L, 2L), value = c("b", "a", "c"))

  expect_identical(
    distinct(data, columns = "id", keep_all = matrix(TRUE)),
    distinct(data, columns = "id", keep_all = TRUE)
  )
})

test_that("distinct deduplicates by the selected pair and returns columns in selection order", {
  data <- data.frame(
    id = c(2L, 2L, 1L, 2L),
    site = c("b", "a", "b", "b"),
    value = 11:14
  )

  # The first and last rows share a site and ID but differ in the unselected value.
  expected <- data.frame(
    site = c("b", "a", "b"),
    id = c(2L, 2L, 1L)
  )

  expect_identical(distinct(data, columns = c("site", "id")), expected)
})

test_that("distinct returns a single row unchanged", {
  data <- data.frame(id = 2L, value = "x")

  expect_identical(distinct(data), data)
})

test_that("distinct preserves the selected column type for zero rows", {
  data <- data.frame(id = integer(), group = factor(character(), levels = "a"))
  expected <- data.frame(group = factor(character(), levels = "a"))

  expect_identical(distinct(data, columns = "group"), expected)
})

test_that("distinct retains one row per missing key and distinguishes NA from NaN", {
  data <- data.frame(key = c(NA_real_, NaN, NA_real_, 1, NaN, 1), value = 1:6)
  expected <- data.frame(key = c(NA_real_, NaN, 1), value = c(1L, 2L, 4L))

  expect_identical(distinct(data, columns = "key", keep_all = TRUE), expected)
})

test_that("distinct treats signed zeros as equal and keeps infinities distinct", {
  data <- data.frame(key = c(-0, 0, Inf, -Inf, Inf, -Inf), row = 1:6)

  result <- distinct(data, columns = "key", keep_all = TRUE)

  expect_identical(result$row, c(1L, 3L, 4L))
  expect_identical(1 / result$key[1L], -Inf)
})

test_that("distinct separates doubles one machine epsilon apart", {
  data <- data.frame(
    row = 1:7,
    constant = 1L,
    key = c(1, 1 + .Machine$double.eps, 1, NA_real_, NaN, NA_real_, NaN)
  )
  rows <- c(1L, 2L, 4L, 5L)

  for (columns in list("key", c("key", "constant"))) {
    result <- distinct(data, columns = columns, keep_all = TRUE)
    expect_identical(result$row, rows, info = toString(columns))
    expect_identical(result$key, data$key[rows], info = toString(columns))
  }
})

test_that("distinct matches equivalent Latin-1 and UTF-8 keys", {
  latin1 <- rawToChar(as.raw(233L))
  Encoding(latin1) <- "latin1"
  utf8 <- intToUtf8(233L)
  data <- data.frame(
    key = c(latin1, utf8, utf8),
    group = c("a", "a", "b"),
    row = 1:3
  )

  single <- distinct(data, columns = "key", keep_all = TRUE)
  expect_identical(single$row, 1L)
  expect_identical(Encoding(single$key), "latin1")

  composite <- distinct(data, columns = c("key", "group"), keep_all = TRUE)
  expect_identical(composite$row, c(1L, 3L))
  expect_identical(Encoding(composite$key), c("latin1", "UTF-8"))
})

test_that("distinct preserves dates and unused factor levels", {
  data <- data.frame(
    day = as.Date(c("2024-01-02", "2024-01-01", "2024-01-02")),
    group = factor(c("b", "a", "b"), levels = c("a", "b", "c"))
  )
  expected <- data[1:2, , drop = FALSE]

  expect_identical(distinct(data), expected)
})

test_that("distinct compares versions by value with or without a constant key", {
  data <- data.frame(row = 1:5, constant = 1L)
  data$version <- package_version(c("1.0.0", "1.0", "2.0", NA, NA))
  expected <- data[c(1L, 3L, 4L), , drop = FALSE]
  rownames(expected) <- NULL

  for (columns in list("version", c("version", "constant"))) {
    expect_identical(
      distinct(data, columns = columns, keep_all = TRUE),
      expected,
      info = toString(columns)
    )
  }
})

test_that("distinct compares complex components with or without a constant key", {
  data <- data.frame(
    row = 1:5,
    constant = 1L,
    key = complex(
      real = c(NA, NA, 2, NA, 2),
      imaginary = c(1, 2, NA, 1, 3)
    )
  )
  expected <- data[c(1L, 2L, 3L, 5L), , drop = FALSE]
  rownames(expected) <- NULL

  for (columns in list("key", c("key", "constant"))) {
    expect_identical(
      distinct(data, columns = columns, keep_all = TRUE),
      expected,
      info = toString(columns)
    )
  }
})

test_that("distinct compares POSIXlt instants with or without a constant key", {
  data <- data.frame(row = 1:3, constant = 1L)
  time <- as.POSIXct("2024-01-01 00:00:00", tz = "UTC") + c(0, 0, 3600)
  data$key <- as.POSIXlt(time, tz = "UTC")
  data$key$yday[1L] <- 1L
  expected <- data[c(1L, 3L), , drop = FALSE]
  rownames(expected) <- NULL

  for (columns in list("key", c("key", "constant"))) {
    expect_identical(
      distinct(data, columns = columns, keep_all = TRUE),
      expected,
      info = toString(columns)
    )
  }
})

test_that("distinct uses varying keys alongside versions in either key order", {
  data <- data.frame(row = 1:5, group = c("b", "a", "b", "a", "b"))
  data$version <- package_version(c("1.0.0", "1.0", "1.0", "1.0.0", "2.0"))
  expected <- data[c(1L, 2L, 5L), , drop = FALSE]
  rownames(expected) <- NULL

  for (columns in list(c("version", "group"), c("group", "version"))) {
    expect_identical(
      distinct(data, columns = columns, keep_all = TRUE),
      expected,
      info = toString(columns)
    )
  }
})

test_that("distinct matches packed complex keys with or without a constant field", {
  data <- data.frame(row = 1:5)
  data$packed <- data.frame(
    key = complex(
      real = c(NA, NA, 2, NA, 2),
      imaginary = c(1, 2, NA, 1, 3)
    )
  )
  data$packed_with_constant <- data$packed
  data$packed_with_constant$constant <- 1L
  expected <- data[c(1L, 2L, 3L, 5L), , drop = FALSE]
  rownames(expected) <- NULL

  for (columns in c("packed", "packed_with_constant")) {
    expect_identical(
      distinct(data, columns = columns, keep_all = TRUE),
      expected,
      info = columns
    )
  }
})

test_that("distinct matches list column keys by their contents", {
  data <- data.frame(
    id = 1:4,
    key = I(list(c(1L, 2L), 1L, c(1L, 2L), integer()))
  )
  expected <- data.frame(key = I(list(c(1L, 2L), 1L, integer())))

  expect_identical(distinct(data, columns = "key"), expected)
})

test_that("distinct distinguishes typed missing and empty list entries", {
  keys <- list(NA, NA_integer_, NA_real_, NULL, integer())
  data <- data.frame(row = seq_len(10L))
  data$key <- rep(keys, 2L)

  result <- distinct(data, columns = "key", keep_all = TRUE)

  expect_identical(result$row, seq_len(5L))
  expect_identical(result$key, keys)
})

test_that("distinct uses a class-specific mtfrm method to compare keys", {
  # A class can define which values are equivalent in a comparison by supplying
  # an mtfrm() method. This test checks that a custom class that has two
  # different stored values, 1 and 3, produce the same comparison key
  # when a custom mtfrm method says they're the same - and therefore distinct
  # keeps only one of the rows.
  #
  # Checking the retained row positions verifies that distinct() honors the
  # method and keeps the first input row for each key in input order.

  # We only run this test on versions of R that have mtfrm, otherwise
  # we skip since our implementations should fallback to structural comparison
  skip_if_not(exists("mtfrm", envir = baseenv(), inherits = FALSE))

  key_class <- "dfx_test_parity_key"
  methods <- get(".__S3MethodsTable__.", envir = baseenv())
  registerS3method("mtfrm", key_class, function(x) unclass(x) %% 2, baseenv())
  withr::defer(rm(list = paste0("mtfrm.", key_class), envir = methods))

  data <- data.frame(row = 1:4)
  data$key <- structure(c(1, 3, 2, 1), class = key_class)

  # The method maps 1 and 3 to the same key because both are odd.
  # Distinct keeps the first row for each parity.
  expect_identical(distinct(data, "key", keep_all = TRUE)$row, c(1L, 3L))
})

test_that("distinct compares classed keys structurally without an mtfrm method", {
  # A class with no mtfrm() method falls back to structural comparison.
  # Using the same values as in the above mtfrm test makes the difference
  data <- data.frame(row = 1:4)
  data$key <- structure(c(1, 3, 2, 1), class = "dfx_test_structural_key")

  expect_identical(distinct(data, "key", keep_all = TRUE)$row, 1:3)
})

test_that("distinct keeps input column order with multiple keys and keep_all = TRUE", {
  data <- data.frame(
    id = c(2L, 2L, 1L, 2L),
    site = c("b", "a", "b", "b"),
    value = 11:14
  )
  expected <- data[1:3, , drop = FALSE]

  expect_identical(
    distinct(data, columns = c("site", "id"), keep_all = TRUE),
    expected
  )
})

test_that("distinct rejects inputs that are not data frames", {
  expect_snapshot(error = TRUE, cran = TRUE, {
    distinct(1:3)
  })
})

test_that("distinct rejects data.table inputs", {
  data <- structure(
    data.frame(id = 1L),
    class = c("data.table", "data.frame")
  )

  expect_snapshot(error = TRUE, cran = TRUE, {
    distinct(data, columns = "id")
  })
})

test_that("distinct rejects integer column selections", {
  data <- data.frame(id = 1L)

  expect_snapshot(error = TRUE, cran = TRUE, {
    distinct(data, columns = 1L)
  })
})

test_that("distinct rejects character matrix column selections", {
  data <- data.frame(id = 1L)

  expect_snapshot(error = TRUE, cran = TRUE, {
    distinct(data, columns = matrix("id"))
  })
})

test_that("distinct rejects missing column names", {
  data <- data.frame(id = 1L)

  expect_snapshot(error = TRUE, cran = TRUE, {
    distinct(data, columns = c("id", NA_character_))
  })
})

test_that("distinct rejects empty column names", {
  data <- data.frame(id = 1L)

  expect_snapshot(error = TRUE, cran = TRUE, {
    distinct(data, columns = c("id", ""))
  })
})

test_that("distinct rejects an unknown column", {
  data <- data.frame(id = 1L)

  expect_snapshot(error = TRUE, cran = TRUE, {
    distinct(data, columns = "unknown")
  })
})

test_that("distinct reports multiple unknown column names", {
  data <- data.frame(id = 1L)

  expect_snapshot(error = TRUE, cran = TRUE, {
    distinct(data, columns = c("id", "missing, one", "missing two"))
  })
})

test_that("distinct preserves custom row names on retained rows", {
  data <- data.frame(
    id = c(2L, 2L, 1L),
    value = c("b", "b", "a"),
    row.names = c("first", "duplicate", "last")
  )
  expected <- data[c(1L, 3L), , drop = FALSE]

  expect_identical(distinct(data), expected)
})

test_that("distinct preserves explicitly assigned numeric row names", {
  data <- data.frame(id = c(2L, 2L, 1L), row.names = c("1", "2", "3"))

  expect_identical(rownames(distinct(data)), c("1", "3"))
})

test_that("distinct preserves a data frame with no rows or columns", {
  data <- data.frame()

  expect_identical(distinct(data, keep_all = FALSE), data)
  expect_identical(distinct(data, keep_all = TRUE), data)
})

test_that("distinct keeps the first row of a zero-column data frame", {
  data <- data.frame(row.names = c("first", "second", "third"))
  expected <- data[1L, , drop = FALSE]

  expect_identical(distinct(data), expected)
  expect_identical(distinct(data, keep_all = TRUE), expected)
})

test_that("distinct rejects an empty column selection", {
  data <- data.frame(id = c(2L, 2L, 1L))

  expect_snapshot(error = TRUE, cran = TRUE, {
    distinct(data, columns = character(0))
  })
})

test_that("distinct rejects duplicate input column names", {
  data <- setNames(data.frame(a = 1L, b = 10L), c("id", "id"))

  expect_snapshot(error = TRUE, cran = TRUE, {
    distinct(data)
  })
})

test_that("distinct rejects duplicate entries in columns", {
  data <- data.frame(id = c(2L, 2L, 1L))

  expect_snapshot(error = TRUE, cran = TRUE, {
    distinct(data, columns = c("id", "id"))
  })
})

test_that("distinct warns and removes dplyr grouping", {
  data <- structure(
    data.frame(team = c("a", "b"), id = c(1L, 1L)),
    class = c("grouped_df", "data.frame")
  )

  expect_warning(
    result <- distinct(data, columns = "id"),
    paste0(
      "dfx removes groups added by `dplyr::group_by()` before selecting distinct rows. ",
      "To silence this warning, call `dfx::ungroup()` on your input data frame ",
      "to explicitly remove any tidyverse groups before passing it to dfx functions."
    ),
    fixed = TRUE
  )
  expect_identical(names(result), "id")
  expect_identical(result$id, 1L)
})

test_that("distinct compares whole matrix rows and preserves the matrix column", {
  data <- data.frame(
    key = I(cbind(c(1L, 1L, 1L, 2L), c(3L, 3L, 4L, 3L)))
  )
  expected <- data[c(1L, 3L, 4L), , drop = FALSE]
  rownames(expected) <- NULL

  expect_identical(distinct(data), expected)
})

test_that("distinct compares a matrix key and an ordinary key together", {
  key <- rbind(first = c(1L, 3L), duplicate = c(1L, 3L), other = c(1L, 3L))
  data <- data.frame(group = c("a", "a", "b"), key = I(key))
  expected <- data[c(1L, 3L), , drop = FALSE]

  expect_identical(distinct(data, columns = c("group", "key")), expected)
})

test_that("distinct warns and removes dplyr row-wise evaluation", {
  data <- structure(
    data.frame(team = c("a", "b"), id = c(1L, 1L)),
    class = c("rowwise_df", "data.frame")
  )

  expect_warning(
    result <- distinct(data, columns = "id"),
    "dfx removes groups added by `dplyr::rowwise()` before selecting distinct rows.",
    fixed = TRUE
  )
  expect_identical(names(result), "id")
  expect_identical(result$id, 1L)
})

test_that("distinct compares packed data frame keys by values regardless of row names", {
  data <- data.frame(site = c("a", "a", "a"))
  data$key <- data.frame(
    id = c(1L, 1L, 2L),
    batch = c("b", "b", "b"),
    row.names = c("r1", "r2", "r3")
  )
  expected <- data[c(1L, 3L), , drop = FALSE]
  rownames(expected) <- NULL

  expect_identical(distinct(data, columns = c("site", "key")), expected)
})

test_that("distinct preserves zero-column packed data frame keys", {
  data <- data.frame(
    id = c(2L, 2L, 1L),
    value = c("first", "duplicate", "last")
  )
  data$key <- data.frame(row.names = c("nested-a", "nested-b", "nested-c"))

  sole_key <- distinct(data, columns = "key", keep_all = TRUE)
  expect_identical(sole_key$value, "first")
  expect_s3_class(sole_key$key, "data.frame")
  expect_identical(dim(sole_key$key), c(1L, 0L))
  expect_identical(rownames(sole_key$key), "nested-a")

  combined_keys <- distinct(data, columns = c("key", "id"), keep_all = TRUE)
  expect_identical(combined_keys$value, c("first", "last"))
  expect_s3_class(combined_keys$key, "data.frame")
  expect_identical(dim(combined_keys$key), c(2L, 0L))
  expect_identical(rownames(combined_keys$key), c("nested-a", "nested-c"))
})

test_that("distinct preserves arrays inside two packed data frames", {
  data <- data.frame(value = c("first", "duplicate", "last"))
  packed <- data.frame(row.names = c("outer-a", "outer-b", "outer-c"))
  packed$inner <- data.frame(row.names = c("inner-a", "inner-b", "inner-c"))
  key <- array(
    c(1L, 1L, 1L, 4L, 4L, 5L),
    dim = c(3L, 1L, 2L),
    dimnames = list(c("a", "b", "c"), "column", c("x", "y"))
  )
  packed$inner$key <- key
  data$packed <- packed

  result <- distinct(data, columns = "packed", keep_all = TRUE)

  expect_identical(result$value, c("first", "last"))
  expect_identical(result$packed$inner$key, key[c(1L, 3L), , , drop = FALSE])
  expect_identical(rownames(result$packed), c("outer-a", "outer-c"))
  expect_identical(rownames(result$packed$inner), c("inner-a", "inner-c"))
})

test_that("distinct compares whole first-dimension slices of array keys", {
  key <- array(
    c(1L, 1L, 1L, 2L, 2L, 2L, 3L, 3L, 3L, 4L, 4L, 5L),
    dim = c(3L, 2L, 2L),
    dimnames = list(
      c("first", "duplicate", "different"),
      c("a", "b"),
      c("x", "y")
    )
  )
  data <- data.frame(site = c("a", "a", "a"))
  data$key <- key
  expected <- data.frame(site = c("a", "a"))
  expected$key <- key[c(1L, 3L), , , drop = FALSE]

  expect_identical(distinct(data, columns = c("site", "key")), expected)
})

test_that("distinct separates a factor array's NA level from a missing code", {
  data <- data.frame(row = 1:5, constant = 1L)
  data$key <- structure(
    c(1L, 2L, NA_integer_, 2L, NA_integer_),
    levels = c("ok", NA_character_),
    class = "factor",
    dim = c(5L, 1L, 1L)
  )
  rows <- 1:3

  for (columns in list("key", c("key", "constant"))) {
    result <- distinct(data, columns = columns, keep_all = TRUE)
    expect_identical(result$row, rows, info = toString(columns))
    expect_identical(
      result$key,
      data$key[rows, , , drop = FALSE],
      info = toString(columns)
    )
  }
})

test_that("distinct preserves zero-column matrix keys", {
  data <- data.frame(
    id = c(2L, 2L, 1L),
    value = c("first", "duplicate", "last")
  )
  data$key <- matrix(integer(), nrow = 3L, ncol = 0L)

  sole_key <- distinct(data, columns = "key", keep_all = TRUE)
  expect_identical(sole_key$value, "first")
  expect_identical(dim(sole_key$key), c(1L, 0L))

  combined_keys <- distinct(data, columns = c("key", "id"), keep_all = TRUE)
  expect_identical(combined_keys$value, c("first", "last"))
  expect_identical(dim(combined_keys$key), c(2L, 0L))
})

test_that("distinct preserves array keys with an empty trailing dimension", {
  data <- data.frame(
    id = c(2L, 2L, 1L),
    value = c("first", "duplicate", "last")
  )
  data$key <- array(integer(), dim = c(3L, 2L, 0L))

  sole_key <- distinct(data, columns = "key", keep_all = TRUE)
  expect_identical(sole_key$value, "first")
  expect_identical(dim(sole_key$key), c(1L, 2L, 0L))

  combined_keys <- distinct(data, columns = c("key", "id"), keep_all = TRUE)
  expect_identical(combined_keys$value, c("first", "last"))
  expect_identical(dim(combined_keys$key), c(2L, 2L, 0L))
})

test_that("distinct preserves the shape of a zero-row array key", {
  data <- data.frame(id = integer())
  data$key <- array(integer(), dim = c(0L, 2L, 2L))

  expect_identical(
    distinct(data, columns = "key", keep_all = FALSE),
    data["key"]
  )
  expect_identical(distinct(data, columns = "key", keep_all = TRUE), data)
})

test_that("distinct preserves array columns outside the keys with keep_all", {
  payload <- array(seq_len(6L), dim = c(3L, 1L, 2L))
  data <- data.frame(id = c(1L, 1L, 2L))
  data$payload <- payload
  expected <- data.frame(id = c(1L, 2L))
  expected$payload <- payload[c(1L, 3L), , , drop = FALSE]

  expect_identical(distinct(data, columns = "id", keep_all = TRUE), expected)
})

test_that("distinct rejects a numeric keep_all flag", {
  data <- data.frame(id = 1L)

  expect_snapshot(error = TRUE, cran = TRUE, {
    distinct(data, keep_all = 1)
  })
})

test_that("distinct rejects a zero-length keep_all flag", {
  data <- data.frame(id = 1L)

  expect_snapshot(error = TRUE, cran = TRUE, {
    distinct(data, keep_all = logical(0))
  })
})

test_that("distinct rejects a keep_all flag with multiple values", {
  data <- data.frame(id = 1L)

  expect_snapshot(error = TRUE, cran = TRUE, {
    distinct(data, keep_all = c(TRUE, FALSE))
  })
})

test_that("distinct rejects a missing keep_all flag", {
  data <- data.frame(id = 1L)

  expect_snapshot(error = TRUE, cran = TRUE, {
    distinct(data, keep_all = NA)
  })
})
