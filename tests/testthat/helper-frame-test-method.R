register_frame_test_method <- function(generic, class, method) {
  namespace <- asNamespace("base")
  table <- namespace[[".__S3MethodsTable__."]]
  key <- paste(generic, class, sep = ".")
  previous <- get0(key, envir = table, inherits = FALSE)
  registerS3method(generic, class, method, envir = namespace)
  withr::defer(
    {
      if (is.null(previous)) {
        rm(list = key, envir = table)
      } else {
        assign(key, previous, envir = table)
      }
    },
    envir = parent.frame()
  )
}
