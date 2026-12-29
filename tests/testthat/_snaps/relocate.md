# relocate rejects two supplied anchors, even for an empty move

    Code
      dfx::relocate(data, "x", before = "anchor", after = "other")
    Condition
      Error in `dfx::relocate()`:
      ! Supply only one of `before` or `after`

---

    Code
      dfx::relocate(data, character(), before = "anchor", after = "anchor")
    Condition
      Error in `dfx::relocate()`:
      ! Supply only one of `before` or `after`

# relocate identifies an invalid anchor argument

    Code
      dfx::relocate(data, "x", before = character())
    Condition
      Error in `dfx::relocate()`:
      ! `before` must be a length-one character vector with no attributes other than names

---

    Code
      dfx::relocate(data, "x", after = c("anchor", "other"))
    Condition
      Error in `dfx::relocate()`:
      ! `after` must be a length-one character vector with no attributes other than names

---

    Code
      dfx::relocate(data, "x", before = 1L)
    Condition
      Error in `dfx::relocate()`:
      ! `before` must be a length-one character vector with no attributes other than names

---

    Code
      dfx::relocate(data, "x", after = matrix("anchor"))
    Condition
      Error in `dfx::relocate()`:
      ! `after` must be a length-one character vector with no attributes other than names

---

    Code
      dfx::relocate(data, "x", before = NA_character_)
    Condition
      Error in `dfx::relocate()`:
      ! `before` must be a nonempty, nonmissing column name

---

    Code
      dfx::relocate(data, "x", after = "")
    Condition
      Error in `dfx::relocate()`:
      ! `after` must be a nonempty, nonmissing column name

---

    Code
      dfx::relocate(data, character(), before = "unknown")
    Condition
      Error in `dfx::relocate()`:
      ! Could not find the column named by `before` in `data`: "unknown"

---

    Code
      dfx::relocate(data, "x", after = "anch")
    Condition
      Error in `dfx::relocate()`:
      ! Could not find the column named by `after` in `data`: "anch"

# relocate applies shared validation before checking anchors

    Code
      dfx::relocate(1L, 2L)
    Condition
      Error in `dfx::relocate()`:
      ! `data` must be a data.frame, not an object of class [integer]

---

    Code
      dfx::relocate(duplicate, "x")
    Condition
      Error in `dfx::relocate()`:
      ! `data` must not have duplicate column names

---

    Code
      dfx::relocate(table, "x")
    Condition
      Error in `dfx::relocate()`:
      ! `data` must not be a data.table

---

    Code
      dfx::relocate(data, "unknown", before = "x", after = "x")
    Condition
      Error in `dfx::relocate()`:
      ! Could not find column in `data`: ["unknown"]

---

    Code
      dfx::relocate(data, c("x", "x"))
    Condition
      Error in `dfx::relocate()`:
      ! `columns` must not contain duplicates

