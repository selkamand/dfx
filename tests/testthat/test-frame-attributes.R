test_that("modifying verbs preserve custom metadata on ordinary frames", {
  source <- data.frame(
    id = c("r1", "r2", "r3"),
    key = c("a", "a", "b"),
    value = c(2L, 1L, 3L)
  )
  data <- structure(
    source,
    label = "fixture",
    tags = letters[1:3],
    groups = "ordinary metadata"
  )
  rownames(data) <- NULL
  operations <- alist(
    dfx::select(data, c(new = "value")),
    dfx::rename(data, c(new = "value")),
    dfx::arrange(data, "value"),
    dfx::filter(data, function(frame) frame$value > 1),
    dfx::keep_rows(data, rep(FALSE, 3)),
    dfx::distinct(data, "key"),
    dfx::rownames_to_column(data, "row"),
    dfx::column_to_rownames(data, "id")
  )

  for (operation in operations) {
    result <- eval(operation)
    operation[[2L]] <- quote(source)
    expected <- eval(operation)
    attr(expected, "label") <- "fixture"
    attr(expected, "tags") <- letters[1:3]
    attr(expected, "groups") <- "ordinary metadata"
    expect_identical(result, expected)
  }
})

test_that("restoration respects the final structure and existing attribute values", {
  source <- structure(data.frame(x = 1:2), label = "input", extra = "keep")
  result <- structure(data.frame(y = 4L, row.names = "one"), label = "output")
  expect_identical(
    restore_df_attributes(result, source),
    structure(result, extra = "keep")
  )

  tibble <- structure(source, class = c("tbl_df", "tbl", "data.frame"))
  expect_warning(output <- dfx::select(tibble, "x"), NA)
  expect_identical(output, tibble)
})

test_that("attribute restoration respects decisions made by subclass subsetting", {
  register_frame_test_method("[", "dfx_metadata_probe", function(x, ...) {
    result <- NextMethod("[")
    attr(result, "key_name") <- NULL
    attr(result, "label") <- "changed by method"
    result
  })
  data <- structure(
    data.frame(key = 1L, value = 2L),
    class = c("dfx_metadata_probe", "data.frame"),
    key_name = "key",
    label = "input"
  )
  result <- dfx::select(data, "value")
  expect_s3_class(result, "dfx_metadata_probe")
  expect_null(attr(result, "key_name"))
  expect_identical(attr(result, "label"), "changed by method")
})

test_that("new frame operations drop source metadata and count owns its n attribute", {
  data <- structure(
    data.frame(n = c("a", "a", "b")),
    source = "discard",
    n = "input"
  )
  result <- dfx::count(data, "n")
  expect_null(attr(result, "source"))
  expect_identical(attr(result, "n"), ".n")
  expect_equal(result$.n, c(2L, 1L))
  expect_null(attr(
    dfx::summarise(data, function(frame) list(size = nrow(frame))),
    "source"
  ))
})
