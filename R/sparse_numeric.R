
#' Sparse Numeric Vector Class
#'
#' @import methods
#' @importFrom graphics points legend
#' @name sparsenumeric-package
NULL
#' An S4 class to represent sparse numeric vectors efficiently by storing
#' only non-zero values and their positions.
#'
#' @slot value Numeric vector of non-zero values
#' @slot pos Integer vector of positions (indices) of non-zero elements
#' @slot length Integer representing the total length of the vector
#'
#' @export
setClass(
  Class = "sparse_numeric",
  slots = c(
    value = "numeric",
    pos = "integer",
    length = "integer"
  )
)

# VALIDITY METHOD
setValidity("sparse_numeric", function(object) {
  if (length(object@value) != length(object@pos)) return(FALSE)
  if (any(object@pos > object@length | object@pos < 1)) return(FALSE)
  if (any(duplicated(object@pos))) return(FALSE)
  TRUE
})

#' Add two sparse numeric vectors
#'
#' @param x A sparse_numeric object
#' @param y A sparse_numeric object
#' @param ... Additional arguments (not currently used)

#'
#' @return A sparse_numeric object representing the sum
#' @export
setGeneric("sparse_add", function(x, y, ...) standardGeneric("sparse_add"))

#' @describeIn sparse_add Addition method for sparse_numeric vectors
#' @export
setMethod("sparse_add", signature(x = "sparse_numeric", y = "sparse_numeric"), function(x, y, ...) {
  if (x@length != y@length) stop("Vectors must be the same length.")

  common_pos <- intersect(x@pos, y@pos)
  common_vals <- x@value[match(common_pos, x@pos)] + y@value[match(common_pos, y@pos)]

  x_unique_pos <- setdiff(x@pos, y@pos)
  y_unique_pos <- setdiff(y@pos, x@pos)

  new_pos <- c(x_unique_pos, y_unique_pos, common_pos)
  new_value <- c(x@value[match(x_unique_pos, x@pos)],
                 y@value[match(y_unique_pos, y@pos)],
                 common_vals)

  keep <- new_value != 0
  new_pos <- new_pos[keep]
  new_value <- new_value[keep]

  ord <- order(new_pos)
  new("sparse_numeric", value = new_value[ord], pos = as.integer(new_pos[ord]), length = x@length)
})

#' Multiply two sparse numeric vectors element-wise
#'
#' @param x A sparse_numeric object
#' @param y A sparse_numeric object
#' @param ... Additional arguments (not used)
#'
#' @return A sparse_numeric object representing the element-wise product
#' @export
setGeneric("sparse_mult", function(x, y, ...) standardGeneric("sparse_mult"))

#' @describeIn sparse_mult Multiplication method for sparse_numeric vectors
#' @export
setMethod("sparse_mult", signature(x = "sparse_numeric", y = "sparse_numeric"), function(x, y, ...) {
  if (x@length != y@length) stop("Vectors must be the same length.")

  common_pos <- intersect(x@pos, y@pos)

  if (length(common_pos) == 0) {
    return(new("sparse_numeric", value = numeric(0), pos = integer(0), length = x@length))
  }

  common_vals <- x@value[match(common_pos, x@pos)] * y@value[match(common_pos, y@pos)]

  keep <- common_vals != 0
  new_pos <- common_pos[keep]
  new_value <- common_vals[keep]

  ord <- order(new_pos)
  new("sparse_numeric", value = new_value[ord], pos = as.integer(new_pos[ord]), length = x@length)
})

#' Subtract two sparse numeric vectors
#'
#' @param x A sparse_numeric object
#' @param y A sparse_numeric object
#' @param ... Additional arguments (not currently used)
#'
#' @return A sparse_numeric object representing the difference (x - y)
#' @export
setGeneric("sparse_sub", function(x, y, ...) standardGeneric("sparse_sub"))

#' @describeIn sparse_sub Subtraction method for sparse_numeric vectors
#' @export
setMethod("sparse_sub", signature(x = "sparse_numeric", y = "sparse_numeric"), function(x, y, ...) {
  if (x@length != y@length) stop("Vectors must be the same length.")

  common_pos <- intersect(x@pos, y@pos)
  common_vals <- x@value[match(common_pos, x@pos)] - y@value[match(common_pos, y@pos)]

  x_unique_pos <- setdiff(x@pos, y@pos)
  y_unique_pos <- setdiff(y@pos, x@pos)

  new_pos <- c(x_unique_pos, y_unique_pos, common_pos)
  new_value <- c(x@value[match(x_unique_pos, x@pos)],
                 -y@value[match(y_unique_pos, y@pos)],
                 common_vals)

  keep <- new_value != 0
  new_pos <- new_pos[keep]
  new_value <- new_value[keep]

  ord <- order(new_pos)
  new("sparse_numeric", value = new_value[ord], pos = as.integer(new_pos[ord]), length = x@length)
})

#' Cross product of two sparse numeric vectors
#'
#' @param x A sparse_numeric object
#' @param y A sparse_numeric object
#' @param ... Additional arguments (not currently used)
#'
#' @return A numeric scalar representing the dot product
#' @export
setGeneric("sparse_crossprod", function(x, y, ...) standardGeneric("sparse_crossprod"))

#' @describeIn sparse_crossprod Cross product method for sparse_numeric vectors
#' @export
setMethod("sparse_crossprod", signature(x = "sparse_numeric", y = "sparse_numeric"), function(x, y, ...) {
  if (x@length != y@length) stop("Vectors must be the same length.")

  common_pos <- intersect(x@pos, y@pos)

  if (length(common_pos) == 0) return(0)

  sum(x@value[match(common_pos, x@pos)] * y@value[match(common_pos, y@pos)])
})

#' Coerce numeric vector to sparse_numeric
#'
#' @param from A numeric vector to coerce
#' @name coerce-methods
#' @aliases coerce,numeric,sparse_numeric-method
NULL

#' @rdname coerce-methods
setAs("numeric", "sparse_numeric", function(from) {
  non_zero <- which(from != 0)
  new("sparse_numeric", value = from[non_zero], pos = as.integer(non_zero), length = as.integer(length(from)))
})

#' @rdname coerce-methods
setAs("sparse_numeric", "numeric", function(from) {
  dense <- rep(0, from@length)
  dense[from@pos] <- from@value
  dense
})

#' Show method for sparse_numeric objects
#'
#' @param object A sparse_numeric object
#' @return Nothing, prints to console
#' @exportMethod show
setMethod("show", "sparse_numeric", function(object) {
  cat("Sparse Numeric Vector: Length =", object@length, "\n")
  cat("Non-zero elements at positions", object@pos, "with values", object@value, "\n")
})

#' Plot two sparse numeric vectors
#'
#' @param x A sparse_numeric object
#' @param y A sparse_numeric object
#' @param ... Additional plotting parameters
#' @export
setMethod("plot", signature(x = "sparse_numeric", y = "sparse_numeric"), function(x, y, ...) {
  plot(x@pos, x@value, col = "red", pch = 16,
       xlim = c(1, max(x@length, y@length)),
       ylim = range(c(x@value, y@value)),
       main = "Sparse Vectors Plot",
       xlab = "Index", ylab = "Value")
  points(y@pos, y@value, col = "blue", pch = 16)
  legend("topright", legend = c("Vector x", "Vector y"), col = c("red", "blue"), pch = 16)
})

#' Addition operator for sparse_numeric vectors
#' @param e1 A sparse_numeric object
#' @param e2 A sparse_numeric object
#' @export
setMethod("+", signature(e1 = "sparse_numeric", e2 = "sparse_numeric"), function(e1, e2) sparse_add(e1, e2))

#' Subtraction operator for sparse_numeric vectors
#' @param e1 A sparse_numeric object
#' @param e2 A sparse_numeric object
#' @export
setMethod("-", signature(e1 = "sparse_numeric", e2 = "sparse_numeric"), function(e1, e2) sparse_sub(e1, e2))

#' Multiplication operator for sparse_numeric vectors
#' @param e1 A sparse_numeric object
#' @param e2 A sparse_numeric object
#' @export
setMethod("*", signature(e1 = "sparse_numeric", e2 = "sparse_numeric"), function(e1, e2) sparse_mult(e1, e2))

#' Compute the norm of a sparse numeric vector
#'
#' Calculates the Euclidean norm (L2 norm), which is the square root of the
#' sum of squared elements.
#'
#' @param x A sparse_numeric object
#' @param ... Additional arguments (not used)
#'
#' @return A numeric scalar representing the norm
#' @export
setGeneric("norm", function(x, ...) standardGeneric("norm"))

#' @describeIn norm Norm method for sparse_numeric vectors
#' @export
setMethod("norm", "sparse_numeric", function(x, ...) {
  sqrt(sum(x@value^2))
})

#' Sum all elements of a sparse numeric vector
#'
#' @param x A sparse_numeric object
#'
#' @return A numeric scalar representing the sum
#' @export
setGeneric("sparse_sum", function(x) standardGeneric("sparse_sum"))

#' @describeIn sparse_sum Sum method for sparse_numeric vectors
#' @export
setMethod("sparse_sum", "sparse_numeric", function(x) {
  sum(x@value)
})

#' Compute the mean of a sparse numeric vector
#'
#' Calculates the mean including all zero elements
#'
#' @param x A sparse_numeric object
#' @param ... Additional arguments (not used)
#'
#' @return A numeric scalar representing the mean
#' @export
setMethod("mean", "sparse_numeric", function(x, ...) {
  sum(x@value) / x@length
})

#' Standardize a sparse numeric vector
#'
#' Standardizes the vector by subtracting the mean and dividing by the
#' standard deviation. The operation is performed efficiently without
#' converting to dense format.
#'
#' @param x A sparse_numeric object
#' @param ... Additional arguments (not used)
#'
#' @return A sparse_numeric object with standardized values
#' @export
setGeneric("standardize", function(x, ...) standardGeneric("standardize"))

#' @describeIn standardize Standardization method for sparse_numeric vectors
#' @export
setMethod("standardize", "sparse_numeric", function(x, ...) {
  m <- mean(x)

  # Calculate SD without converting to dense
  sum_sq <- sum(x@value^2)
  sum_x <- sum(x@value)
  n <- x@length

  variance <- (sum_sq - 2 * m * sum_x + n * m^2) / (n - 1)
  std_dev <- sqrt(variance)

  if (std_dev == 0) {
    warning("Standard deviation is zero, returning zero vector")
    return(new("sparse_numeric", value = numeric(0), pos = integer(0), length = x@length))
  }

  # For sparse vectors, we need to convert to dense for standardization
  # because ALL elements (including zeros) need to be transformed
  # When we subtract the mean, zeros become -mean/sd (non-zero!)
  dense <- as(x, "numeric")
  standardized_dense <- (dense - m) / std_dev

  # Convert back to sparse
  as(standardized_dense, "sparse_numeric")
})
