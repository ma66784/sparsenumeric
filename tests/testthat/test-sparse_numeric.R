# tests/testthat/test-sparse_numeric.R

# VALIDITY TESTS
test_that("check validity method exists", {
  expect_false({
    validity_method <- getValidity(getClassDef("sparse_numeric"))
    is.null(validity_method)
  })
})

test_that("check validity method", {
  expect_true({
    x <- new("sparse_numeric",
             value = c(1, 2, 3, 1),
             pos = c(1L, 2L, 3L, 5L),
             length = 5L)
    validObject(x)
  })
})

test_that("check validity method 2", {
  expect_error({
    x <- new("sparse_numeric",
             value = c(1, 2, 3, 1),
             pos = c(1L, 2L, 3L, 5L),
             length = 5L)
    x@length <- 2L
    validObject(x)
  })
})

test_that("validity catches duplicate positions", {
  expect_error({
    x <- new("sparse_numeric",
             value = c(1, 2, 3),
             pos = c(1L, 2L, 2L),
             length = 5L)
    validObject(x)
  })
})

# COERCION TESTS
test_that("check coercion return class", {
  expect_s4_class({
    x <- as(c(0, 0, 0, 1, 2), "sparse_numeric")
  }, "sparse_numeric")
})

test_that("coercion to numeric works correctly", {
  x <- new("sparse_numeric", value = c(2, 4), pos = c(2L, 4L), length = 5L)
  dense <- as(x, "numeric")
  expect_equal(dense, c(0, 2, 0, 4, 0))
})

# METHOD EXISTENCE TESTS
test_that("check for show method", {
  expect_no_error({
    getMethod("show", "sparse_numeric")
  })
})

test_that("check for plot method", {
  expect_no_error({
    getMethod("plot", c("sparse_numeric", "sparse_numeric"))
  })
})

test_that("check for + method", {
  expect_no_error({
    getMethod("+", c("sparse_numeric", "sparse_numeric"))
  })
})

test_that("check for - method", {
  expect_no_error({
    getMethod("-", c("sparse_numeric", "sparse_numeric"))
  })
})

test_that("check for * method", {
  expect_no_error({
    getMethod("*", c("sparse_numeric", "sparse_numeric"))
  })
})

# GENERIC TESTS
test_that("sparse add generic", expect_true(isGeneric("sparse_add")))
test_that("sparse mult generic", expect_true(isGeneric("sparse_mult")))
test_that("sparse sub generic", expect_true(isGeneric("sparse_sub")))
test_that("sparse crossprod generic", expect_true(isGeneric("sparse_crossprod")))

test_that("sparse add formals", {
  expect_true(length(formals(sparse_add)) >= 2L)
})

test_that("sparse mult formals", {
  expect_true(length(formals(sparse_mult)) >= 2L)
})

test_that("sparse sub formals", {
  expect_true(length(formals(sparse_sub)) >= 2L)
})

test_that("sparse crossprod formals", {
  expect_true(length(formals(sparse_crossprod)) >= 2L)
})

# SPARSE_ADD TESTS
test_that("check returned class for add", {
  expect_s4_class({
    x <- as(c(0, 0, 0, 1, 2), "sparse_numeric")
    y <- as(c(1, 1, 0, 0, 4), "sparse_numeric")
    sparse_add(x, y)
  }, "sparse_numeric")
})

test_that("sparse_add", {
  result <- as(c(1, 1, 0, 1, 6), "sparse_numeric")
  expect_equal({
    x <- as(c(0, 0, 0, 1, 2), "sparse_numeric")
    y <- as(c(1, 1, 0, 0, 4), "sparse_numeric")
    sparse_add(x, y)
  }, result)
})

test_that("sparse add dense", {
  result <- as(c(2, 4, 6, 10, 12), "sparse_numeric")
  expect_equal({
    x <- as(c(1, 3, 4, 1, 2), "sparse_numeric")
    y <- as(c(1, 1, 2, 9, 10), "sparse_numeric")
    sparse_add(x, y)
  }, result)
})

test_that("add wrong length", {
  expect_error({
    x <- as(rep(0, 10), "sparse_numeric")
    y <- as(rep(0, 9), "sparse_numeric")
    sparse_add(x, y)
  })
})

# SPARSE_MULT TESTS
test_that("sparse_mult computes correctly", {
  x <- as(c(1, 2, 3), "sparse_numeric")
  y <- as(c(2, 0, 1), "sparse_numeric")
  result <- sparse_mult(x, y)
  expect_equal(as(result, "numeric"), c(2, 0, 3))
})

test_that("sparse mult with * operator", {
  x <- as(c(1, 2, 3), "sparse_numeric")
  y <- as(c(2, 0, 1), "sparse_numeric")
  result <- x * y
  expect_equal(as(result, "numeric"), c(2, 0, 3))
})

test_that("sparse_mult with no common positions", {
  x <- as(c(1, 0, 0), "sparse_numeric")
  y <- as(c(0, 2, 0), "sparse_numeric")
  result <- sparse_mult(x, y)
  expect_equal(length(result@value), 0)
})

# SPARSE_SUB TESTS
test_that("sparse_sub computes correctly", {
  x <- as(c(5, 3, 1), "sparse_numeric")
  y <- as(c(1, 2, 0), "sparse_numeric")
  result <- sparse_sub(x, y)
  expect_equal(as(result, "numeric"), c(4, 1, 1))
})

test_that("sparse sub with - operator", {
  x <- as(c(5, 3, 1), "sparse_numeric")
  y <- as(c(1, 2, 0), "sparse_numeric")
  result <- x - y
  expect_equal(as(result, "numeric"), c(4, 1, 1))
})

test_that("sparse_sub handles y values not in x", {
  x <- as(c(1, 0, 3), "sparse_numeric")
  y <- as(c(0, 2, 0), "sparse_numeric")
  result <- sparse_sub(x, y)
  expect_equal(as(result, "numeric"), c(1, -2, 3))
})

# SPARSE_CROSSPROD TESTS
test_that("sparse_crossprod computes correctly", {
  x <- as(c(1, 2, 3), "sparse_numeric")
  y <- as(c(2, 0, 1), "sparse_numeric")
  result <- sparse_crossprod(x, y)
  expect_equal(result, 1*2 + 3*1)
})

test_that("sparse_crossprod with no overlap", {
  x <- as(c(1, 0, 0), "sparse_numeric")
  y <- as(c(0, 2, 0), "sparse_numeric")
  result <- sparse_crossprod(x, y)
  expect_equal(result, 0)
})

# NORM TESTS
test_that("norm computes correctly", {
  x <- as(c(3, 4, 0), "sparse_numeric")
  result <- norm(x)
  expect_equal(result, 5)
})

test_that("norm of zero vector", {
  x <- as(c(0, 0, 0), "sparse_numeric")
  result <- norm(x)
  expect_equal(result, 0)
})

# SPARSE_SUM TESTS
test_that("sparse_sum computes correctly", {
  x <- as(c(1, 2, 3, 0), "sparse_numeric")
  result <- sparse_sum(x)
  expect_equal(result, 6)
})

# MEAN TESTS
test_that("mean computes correctly with zeros", {
  x <- as(c(1, 2, 3, 0, 0), "sparse_numeric")
  result <- mean(x)
  expect_equal(result, 6/5)
})

test_that("mean of dense vector", {
  x <- as(c(2, 4, 6, 8, 10), "sparse_numeric")
  result <- mean(x)
  expect_equal(result, 6)
})

# STANDARDIZE TESTS
test_that("standardize returns sparse_numeric", {
  x <- as(c(1, 2, 3, 4, 5), "sparse_numeric")
  result <- standardize(x)
  expect_s4_class(result, "sparse_numeric")
})

test_that("standardize computes correctly", {
  x <- as(c(1, 2, 3, 4, 5), "sparse_numeric")
  result <- standardize(x)

  # Manual calculation
  m <- mean(c(1, 2, 3, 4, 5))
  s <- sd(c(1, 2, 3, 4, 5))
  expected <- (c(1, 2, 3, 4, 5) - m) / s

  expect_equal(as(result, "numeric"), expected, tolerance = 1e-10)
})

test_that("standardize with zero standard deviation", {
  x <- as(c(5, 5, 5, 5), "sparse_numeric")
  expect_warning({
    result <- standardize(x)
  })
})

# SHOW METHOD TESTS
test_that("show method works", {
  x <- as(c(1, 0, 3), "sparse_numeric")
  expect_output(show(x), "Sparse Numeric Vector")
})

# PLOT METHOD TESTS
test_that("plot method works without error", {
  x <- as(c(1, 0, 3), "sparse_numeric")
  y <- as(c(0, 2, 1), "sparse_numeric")
  expect_no_error({
    plot(x, y)
  })
})



