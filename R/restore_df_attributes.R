# Restore data.frame attributes
restore_df_attributes <- function(result, source) {
  if (!is_standard_df(result) || !is_standard_df(source)) {
    return(result)
  }

  missing_attributes <- setdiff(
    names(attributes(source)),
    c(names(attributes(result)), "names", "row.names", "class")
  )
  for (attribute in missing_attributes) {
    attr(result, attribute) <- attr(source, attribute, exact = TRUE)
  }
  result
}

is_standard_df <- function(data) {
  identical(class(data), "data.frame") ||
    identical(class(data), c("tbl_df", "tbl", "data.frame"))
}
