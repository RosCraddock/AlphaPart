context("test-dataMethods")

# =============================================================================
# Tests for isUnknown.* methods
# =============================================================================

test_that("isUnknown.default works with numeric values", {
  x <- c(1, 2, 3, NA, 5)
  
  # Test with numeric unknown
  result <- isUnknown(x, unknown = c(1, 3))
  expect_equal(result, c(TRUE, FALSE, TRUE, FALSE, FALSE))
  
  # Test with NA in unknown
  result <- isUnknown(x, unknown = c(NA, 1))
  expect_equal(result, c(TRUE, FALSE, FALSE, TRUE, FALSE))
  
  # Test with only NA
  result <- isUnknown(x, unknown = NA)
  expect_equal(result, c(FALSE, FALSE, FALSE, TRUE, FALSE))
})

test_that("isUnknown.default works with character values", {
  x <- c("A", "B", "C", NA, "E")
  
  result <- isUnknown(x, unknown = c("A", "C"))
  expect_equal(result, c(TRUE, FALSE, TRUE, FALSE, FALSE))
  
  result <- isUnknown(x, unknown = c(NA, "A"))
  expect_equal(result, c(TRUE, FALSE, FALSE, TRUE, FALSE))
})

test_that("isUnknown.POSIXlt works correctly", {
  # Create POSIXlt dates
  x <- as.POSIXlt(c("2020-01-01", "2020-01-02", "2020-01-03"))
  unknown <- as.POSIXlt("2020-01-01")
  
  result <- isUnknown(x, unknown = unknown)
  expect_equal(result, c(TRUE, FALSE, FALSE))
  
  # Test with list of dates
  x_list <- list(
    as.POSIXlt(c("2020-01-01", "2020-01-02")),
    as.POSIXlt(c("2020-01-03", "2020-01-04"))
  )
  result <- isUnknown(x_list, unknown = unknown)
  expect_true(is.list(result))
  expect_equal(length(result), 2)
})

test_that("isUnknown.list works correctly", {
  x <- list(
    c(1, 2, 3, NA),
    c("A", "B", NA, "C"),
    c(TRUE, FALSE, NA)
  )
  
  result <- isUnknown(x, unknown = NA)
  expect_true(is.list(result))
  expect_equal(length(result), 3)
  expect_equal(result[[1]], c(FALSE, FALSE, FALSE, TRUE))
  expect_equal(result[[2]], c(FALSE, FALSE, TRUE, FALSE))
  expect_equal(result[[3]], c(FALSE, FALSE, TRUE))
  
  # Test with multiple unknown values
  result <- isUnknown(x[[1]], unknown = c(1, 3, NA))
  expect_equal(result, c(TRUE, FALSE, TRUE, TRUE))
})

test_that("isUnknown.data.frame works correctly", {
  df <- data.frame(
    num = c(1, 2, NA, 4),
    char = c("A", NA, "C", "D"),
    stringsAsFactors = FALSE
  )
  
  result <- isUnknown(df, unknown = NA)
  expect_true(is.data.frame(result))
  expect_equal(dim(result), dim(df))
  expect_equal(result$num, c(FALSE, FALSE, TRUE, FALSE))
  expect_equal(result$char, c(FALSE, TRUE, FALSE, FALSE))
  
  # Test with specific unknown values - note: data.frame applies unknown to each column separately
  result <- isUnknown(df, unknown = c(NA, "A"))
  expect_true(result$num[3])  # NA in num
  expect_true(result$char[1]) # "A" in char
  # For char column, NA doesn't match because unknown is applied per column
  expect_false(result$char[2])
})

# =============================================================================
# Tests for unknownToNA.* methods
# =============================================================================

test_that("unknownToNA.default works correctly", {
  x <- c(1, 2, 3, 999, 5)
  
  result <- unknownToNA(x, unknown = 999)
  expect_equal(result, c(1, 2, 3, NA, 5))
  
  # Test with multiple unknown values
  x <- c(1, 2, 999, 888, 5)
  result <- unknownToNA(x, unknown = c(999, 888))
  expect_equal(result, c(1, 2, NA, NA, 5))
  
  # Test with character
  x <- c("A", "B", "UNK", "D")
  result <- unknownToNA(x, unknown = "UNK")
  expect_equal(result, c("A", "B", NA, "D"))
})

test_that("unknownToNA.factor works correctly", {
  x <- factor(c("A", "B", "UNK", "A", "UNK"))
  
  result <- unknownToNA(x, unknown = "UNK")
  expect_equal(as.character(result), c("A", "B", NA, "A", NA))
  
  # Check that UNK level is removed
  expect_false("UNK" %in% levels(result))
  expect_equal(levels(result), c("A", "B"))
  
  # Test with multiple unknown levels
  x <- factor(c("A", "B", "UNK1", "UNK2", "A"))
  result <- unknownToNA(x, unknown = c("UNK1", "UNK2"))
  expect_equal(as.character(result), c("A", "B", NA, NA, "A"))
  expect_false(any(c("UNK1", "UNK2") %in% levels(result)))
})

test_that("unknownToNA.list works correctly", {
  x <- list(
    c(1, 2, 999, 4),
    c("A", "UNK", "C"),
    c(TRUE, FALSE, TRUE)
  )
  
  result <- unknownToNA(x, unknown = list(999, "UNK", NA))
  expect_true(is.list(result))
  expect_equal(length(result), 3)
  expect_equal(result[[1]], c(1, 2, NA, 4))
  expect_equal(result[[2]], c("A", NA, "C"))
  expect_equal(result[[3]], c(TRUE, FALSE, TRUE))
})

test_that("unknownToNA.data.frame works correctly", {
  df <- data.frame(
    num = c(1, 2, 999, 4),
    char = c("A", "UNK", "C", "D"),
    stringsAsFactors = FALSE
  )
  
  result <- unknownToNA(df, unknown = list(num = 999, char = "UNK"))
  expect_true(is.data.frame(result))
  expect_equal(result$num, c(1, 2, NA, 4))
  expect_equal(as.character(result$char), c("A", NA, "C", "D"))
})

test_that("unknownToNA methods handle warning correctly", {
  # Test warning when x already has NA
  x <- c(1, 2, NA, 4)
  expect_warning(
    unknownToNA(x, unknown = 999, warning = TRUE),
    "'x' already has NA"
  )
  
  # No warning when warning = FALSE (default)
  expect_silent(unknownToNA(x, unknown = 999, warning = FALSE))
})

# =============================================================================
# Tests for NAToUnknown.* methods
# =============================================================================

test_that("NAToUnknown.default works correctly", {
  x <- c(1, 2, NA, 4, NA)
  
  result <- NAToUnknown(x, unknown = 999)
  expect_equal(result, c(1, 2, 999, 4, 999))
  
  # Test with character
  x <- c("A", "B", NA, "D")
  result <- NAToUnknown(x, unknown = "UNK")
  expect_equal(result, c("A", "B", "UNK", "D"))
  
  # Test error when unknown is not single value
  expect_error(
    NAToUnknown(x, unknown = c(999, 888)),
    "'unknown' must be a single value"
  )
})

test_that("NAToUnknown.default handles force parameter", {
  x <- c(1, 2, NA, 4)
  
  # Without force, should error if x already has the unknown value
  x_with_999 <- c(1, 999, NA, 4)
  expect_error(
    NAToUnknown(x_with_999, unknown = 999, force = FALSE),
    "'x' already has value"
  )
  
  # With force = TRUE, should work
  result <- NAToUnknown(x_with_999, unknown = 999, force = TRUE)
  expect_equal(result, c(1, 999, 999, 4))
})

test_that("NAToUnknown.default handles type coercion warnings", {
  # Test warning when types don't match
  x <- c(1L, 2L, NA, 4L)  # integer
  # Note: integer to numeric coercion doesn't warn in R, so we test character to numeric
  x_char <- c("A", "B", NA, "D")  # character
  expect_warning(
    NAToUnknown(x_char, unknown = 9.5),  # numeric
    "'unknown' should be"
  )
})

test_that("NAToUnknown.factor works correctly", {
  x <- factor(c("A", "B", NA, "A"))
  
  result <- NAToUnknown(x, unknown = "UNK")
  expect_equal(as.character(result), c("A", "B", "UNK", "A"))
  expect_true("UNK" %in% levels(result))
  
  # Test error when unknown is not single value
  expect_error(
    NAToUnknown(x, unknown = c("UNK1", "UNK2")),
    "'unknown' must be a single value"
  )
})

test_that("NAToUnknown.factor handles force parameter", {
  x <- factor(c("A", "UNK", NA))
  
  # Without force, should error if level already exists
  expect_error(
    NAToUnknown(x, unknown = "UNK", force = FALSE),
    "'x' already has level"
  )
  
  # With force = TRUE, should work
  result <- NAToUnknown(x, unknown = "UNK", force = TRUE)
  expect_equal(as.character(result), c("A", "UNK", "UNK"))
  
  # Test warning when adding new level
  x2 <- factor(c("A", "B", NA))
  expect_warning(
    NAToUnknown(x2, unknown = "UNK"),
    "new level is introduced"
  )
})

test_that("NAToUnknown.list works correctly", {
  x <- list(
    c(1, 2, NA, 4),
    c("A", NA, "C"),
    c(TRUE, FALSE, NA)
  )
  
  # Use force=TRUE to allow NA replacement
  result <- NAToUnknown(x, unknown = list(999, "UNK", NA), force = TRUE)
  expect_true(is.list(result))
  expect_equal(length(result), 3)
  expect_equal(result[[1]], c(1, 2, 999, 4))
  expect_equal(result[[2]], c("A", "UNK", "C"))
  # Logical with NA stays logical
  expect_equal(result[[3]], c(TRUE, FALSE, NA))
})

# =============================================================================
# Tests for AlphaPart input validation with str() output
# =============================================================================

test_that("AlphaPart errors when colBV columns are not numeric", {
  # Create pedigree with non-numeric breeding value column
  ped <- data.frame(
    id = c(1, 2, 3, 4),
    fid = c(0, 0, 2, 0),
    mid = c(0, 0, 1, 0),
    trt1 = c("A", "B", "C", "D")  # Character instead of numeric
  )
  
  # Capture output and verify error
  expect_error(
      AlphaPart(x = ped, colBV = "trt1"),
      "colBV columns must be numeric")
})

test_that("AlphaPart errors with mixed numeric and non-numeric colBV", {
  ped <- data.frame(
    id = c(1, 2, 3, 4),
    fid = c(0, 0, 2, 0),
    mid = c(0, 0, 1, 0),
    trt1 = c(100, 120, 115, 130),  # Numeric - OK
    trt2 = c("A", "B", "C", "D")   # Character - NOT OK
  )
  
  # Should error when any colBV column is not numeric
  expect_error(
      AlphaPart(x = ped, colBV = c("trt1", "trt2")),
      "colBV columns must be numeric"
    )
})

test_that("NAToUnknown.data.frame works correctly", {
  df <- data.frame(
    num = c(1, 2, NA, 4),
    char = c("A", NA, "C", "D"),
    stringsAsFactors = FALSE
  )
  
  result <- NAToUnknown(df, unknown = list(num = 999, char = "UNK"))
  expect_true(is.data.frame(result))
  expect_equal(result$num, c(1, 2, 999, 4))
  expect_equal(as.character(result$char), c("A", "UNK", "C", "D"))
})

test_that("NAToUnknown methods handle force parameter correctly", {
  # Test with data.frame
  df <- data.frame(
    num = c(1, 999, NA),
    stringsAsFactors = FALSE
  )
  
  expect_error(
    NAToUnknown(df, unknown = list(num = 999), force = FALSE),
    "'x' already has value"
  )
  
  result <- NAToUnknown(df, unknown = list(num = 999), force = TRUE)
  expect_equal(result$num, c(1, 999, 999))
})
