test_that("integer pandas indexes retain integer R row names", {
  skip_if_no_pandas()
  pd <- import("pandas", convert = FALSE)
  np <- import("numpy", convert = FALSE)
  convert <- function(labels, dtype) {
    index <- pd$Index(np$array(labels, dtype = dtype))
    frame <- pd$DataFrame(dict(x = 10 * seq_along(labels)), index = index)
    expect_no_warning(actual <- py_to_r(frame))
    actual
  }
  row_names <- function(...) as.vector(attr(convert(...), "row.names"))
  expect_identical(row_names(integer(), "int64"), integer())
  expect_identical(row_names(c(1L, 2L, 4L), "int32"), c(1L, 2L, 4L))
  expect_identical(row_names(c(3, 7), "uint64"), c(3L, 7L))

  actual <- convert(c(99999, 100000, 100002), "int64")
  expect_identical(attr(actual, "row.names"), c(99999L, 100000L, 100002L))
  expect_identical(actual["100000", "x"], 20)
  index <- r_to_py(actual)$index$tolist()
  expect_identical(py_to_r(index), c(99999L, 100000L, 100002L))

  # Float labels and labels that don't fit in an R integer stay text.
  expect_identical(row_names(c(1, 2), "float64"), c("1", "2"))
  expect_identical(row_names(c(-2^31, 1), "int64"), c("-2147483648", "1"))
  expect_type(row_names(c(3e9, 1), "int64"), "character")
})

test_that("shifted RangeIndex labels format as whole numbers", {
  skip_if_no_pandas()
  pd <- import("pandas", convert = FALSE)
  frame <- pd$DataFrame(dict(x = c(10, 20)), index = pd$RangeIndex(99999L, 100001L))
  expect_identical(attr(py_to_r(frame), "row.names"), c("100000", "100001"))
})

test_that("integer R row names convert to exact int64 pandas Index and round-trip", {
  skip_if_no_pandas()
  pd <- import("pandas", convert = FALSE)
  builtins <- import_builtins(convert = FALSE)
  expected_class <- py_to_r(builtins$type(pd$Index(list(1L, 2L)))$`__name__`)

  large_explicit <- c(-2147483647L, 2147483647L, -5L, 0L, rev(seq_len(2000L)))
  cases <- list(
    large_explicit = list(raw = large_explicit, expected = large_explicit),
    large_compact = list(raw = c(NA_integer_, 2005L), expected = seq_len(2005L)),
    small = list(raw = c(100L, -5L, 0L), expected = c(100L, -5L, 0L)),
    one_row = list(raw = 4L, expected = 4L)
  )

  for (case in cases) {
    df <- data.frame(x = seq_along(case$expected))
    attr(df, "row.names") <- case$raw
    pdf <- r_to_py(df)
    idx <- pdf$index

    expect_identical(py_to_r(builtins$type(idx)$`__name__`), expected_class)
    expect_identical(py_to_r(idx$dtype$name), "int64")
    expect_identical(py_to_r(idx$tolist()), case$expected)
    expect_identical(.row_names_info(df, type = 0L), case$raw)
    expect_identical(attr(py_to_r(pdf), "row.names"), case$expected)
  }

  # NA_integer_ in raw integer row names preserves existing sentinel behavior.
  df_na <- data.frame(x = seq_len(2001L))
  attr(df_na, "row.names") <- c(1L, NA_integer_, seq_len(1999L) + 2L)
  idx_na <- r_to_py(df_na)$index
  expect_identical(py_to_r(idx_na$dtype$name), "int64")
  expect_identical(
    py_to_r(builtins$repr(py_get_item(idx_na$tolist(), builtins$slice(0L, 3L)))),
    "[1, -2147483648, 3]"
  )

  # Automatic and character row names stay unchanged.
  expect_identical(.row_names_info(py_to_r(r_to_py(data.frame(x = 1:3))), type = 1L), -3L)
  expect_identical(rownames(py_to_r(r_to_py(data.frame(x = 1:3, row.names = c("b", "a", "c"))))), c("b", "a", "c"))
})

test_that("integer row names survive when NumPy loads after initialization", {
  skip_if_no_pandas()
  labels <- in_fresh_r({
    library(reticulate)
    df <- data.frame(x = 1:2000, row.names = 2000:1)
    py_to_r(r_to_py(df)$index$tolist())
  }, python = py_exe(), delay_numpy = TRUE)
  expect_identical(labels, 2000:1)
})

test_that("plain integer pandas Series indexes preserve exact names", {
  skip_if_no_pandas()
  skip_if_not(py_numpy_available())
  pd <- import("pandas", convert = FALSE)
  np <- import("numpy", convert = FALSE)
  series_names <- function(index) {
    names(py_to_r(pd$Series(seq_len(py_len(index)), index = index)))
  }

  # Large plain NumPy-backed integer indexes and empty index.
  n <- 5000L
  for (dt in c("int64", "int32", "uint64")) {
    arr <- np$arange(0L, n, dtype = dt) * np$array(2L, dtype = dt)
    expect_identical(series_names(pd$Index(arr)), as.character(seq.int(0L, by = 2L, length.out = n)))
  }
  expect_null(series_names(pd$Index(np$array(integer(), dtype = "int64"))))

  # Exact R integer bounds pass; INT_MIN, uint64 extremes, and >2^53 stay exact.
  bounds <- c(-2147483647L, 0L, 2147483647L)
  expect_identical(series_names(pd$Index(np$array(bounds, dtype = "int64"))), as.character(bounds))
  expect_identical(series_names(pd$Index(np$array(c(-2147483648, 1), dtype = "int32"))), c("-2147483648", "1"))
  expect_identical(series_names(pd$Index(np$array(c(-2147483648, 1), dtype = "int64"))), c("-2147483648", "1"))
  ns <- py_run_string(paste(
    "def _make():",
    "  import pandas as pd, numpy as np",
    "  u64 = np.array([0, 2**31, 2**64 - 1], dtype='uint64')",
    "  big = np.array([2**53 + 1, 2**53 + 3], dtype='int64')",
    "  class _SubIdx(pd.Index):",
    "    def __new__(cls, data):",
    "      obj = object.__new__(cls)",
    "      obj._data = np.asarray(data, dtype='int64')",
    "      obj._id = object(); obj._name = None",
    "      return obj",
    "    def map(self, mapper, na_action=None):",
    "      return pd.Index(['sub_' + str(v) for v in self._data])",
    "  return u64, big, _SubIdx([1, 2])",
    "u64, big, sub = _make()",
    sep = "\n"
  ), local = TRUE, convert = FALSE)
  expect_identical(series_names(pd$Index(ns$u64)), c("0", "2147483648", "18446744073709551615"))
  expect_identical(series_names(pd$Index(ns$big)), c("9007199254740993", "9007199254740995"))

  # Controls: RangeIndex, MultiIndex, nullable Int64, string, and Index subclass.
  expect_identical(series_names(pd$RangeIndex(100L, 103L)), c("100", "101", "102"))
  expect_identical(series_names(pd$MultiIndex$from_tuples(list(tuple("a", 1L), tuple("b", 2L)))), c("('a', 1)", "('b', 2)"))
  builtins <- import_builtins(convert = FALSE)
  nullable_idx <- pd$Index(list(1L, NULL, 3L), dtype = "Int64")
  expect_identical(
    series_names(nullable_idx),
    py_to_r(builtins$list(nullable_idx$map(builtins$str)))
  )
  expect_identical(series_names(pd$Index(c("x", "y"))), c("x", "y"))
  expect_identical(series_names(ns$sub), c("sub_1", "sub_2"))
})
