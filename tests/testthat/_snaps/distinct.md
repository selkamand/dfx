# distinct rejects inputs that are not data frames

    Code
      distinct(1:3)
    Condition
      Error in `distinct()`:
      ! `data` must be a data.frame, not an object of class [integer]

# distinct rejects data.table inputs

    Code
      distinct(data, columns = "id")
    Condition
      Error in `distinct()`:
      ! `data` must not be a data.table

# distinct rejects integer column selections

    Code
      distinct(data, columns = 1L)
    Condition
      Error in `distinct()`:
      ! `columns` must be a character vector, not an object of class [integer]

# distinct rejects character matrix column selections

    Code
      distinct(data, columns = matrix("id"))
    Condition
      Error in `distinct()`:
      ! `columns` must be a character vector with no attributes other than names

# distinct rejects missing column names

    Code
      distinct(data, columns = c("id", NA_character_))
    Condition
      Error in `distinct()`:
      ! `columns` must not contain missing values

# distinct rejects empty column names

    Code
      distinct(data, columns = c("id", ""))
    Condition
      Error in `distinct()`:
      ! `columns` must not contain empty strings

# distinct rejects an unknown column

    Code
      distinct(data, columns = "unknown")
    Condition
      Error in `distinct()`:
      ! Could not find column in `data`: ["unknown"]

# distinct reports multiple unknown column names

    Code
      distinct(data, columns = c("id", "missing, one", "missing two"))
    Condition
      Error in `distinct()`:
      ! Could not find columns in `data`: ["missing, one", "missing two"]

# distinct rejects an empty column selection

    Code
      distinct(data, columns = character(0))
    Condition
      Error in `distinct()`:
      ! `columns` must contain at least one column name. Use `columns = NULL` to use all columns.

# distinct rejects duplicate input column names

    Code
      distinct(data)
    Condition
      Error in `distinct()`:
      ! `data` must not have duplicate column names

# distinct rejects duplicate entries in columns

    Code
      distinct(data, columns = c("id", "id"))
    Condition
      Error in `distinct()`:
      ! `columns` must not contain duplicates

# distinct rejects a numeric keep_all flag

    Code
      distinct(data, keep_all = 1)
    Condition
      Error in `distinct()`:
      ! `keep_all` must be either TRUE or FALSE, not an object of class: [numeric]

# distinct rejects a zero-length keep_all flag

    Code
      distinct(data, keep_all = logical(0))
    Condition
      Error in `distinct()`:
      ! `keep_all` must be either TRUE or FALSE, not an object of length: [0]

# distinct rejects a keep_all flag with multiple values

    Code
      distinct(data, keep_all = c(TRUE, FALSE))
    Condition
      Error in `distinct()`:
      ! `keep_all` must be either TRUE or FALSE, not an object of length: [2]

# distinct rejects a missing keep_all flag

    Code
      distinct(data, keep_all = NA)
    Condition
      Error in `distinct()`:
      ! `keep_all` must be either TRUE or FALSE, not a missing value (NA)

