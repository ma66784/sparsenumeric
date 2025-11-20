
<!-- README.md is generated from README.Rmd. Please edit that file -->

# sparsenumeric

<!-- badges: start -->

[![R-CMD-check](https://github.com/ma66784/sparsenumeric/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ma66784/sparsenumeric/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

The goal of sparsenumeric is to provide an efficient S4 class
implementation for sparse nuermic operations in R.

## Installation

You can install the development version of sparsenumeric like so:

``` r
# install.packages("devtools")
devtools::install_github("ma66784/sparsenumeric")
```

## Example

This is a basic example which shows you how to solve a common problem:

``` r
library(sparsenumeric)
#> 
#> Attaching package: 'sparsenumeric'
#> The following object is masked from 'package:base':
#> 
#>     norm
### Creating sparse vectors
# Create from a regular numeric vector
x <- as(c(1, 0, 0, 3, 0, 5), "sparse_numeric")
x
#> Sparse Numeric Vector: Length = 6 
#> Non-zero elements at positions 1 4 6 with values 1 3 5

# Or create directly
y <- new("sparse_numeric", 
         value = c(2, 4), 
         pos = c(2L, 4L), 
         length = 6L)
y
#> Sparse Numeric Vector: Length = 6 
#> Non-zero elements at positions 2 4 with values 2 4
```

### Basic operations

``` r
# Addition
x + y
#> Sparse Numeric Vector: Length = 6 
#> Non-zero elements at positions 1 2 4 6 with values 1 2 7 5

# Subtraction
x - y
#> Sparse Numeric Vector: Length = 6 
#> Non-zero elements at positions 1 2 4 6 with values 1 -2 -1 5

# Element-wise multiplication
x * y
#> Sparse Numeric Vector: Length = 6 
#> Non-zero elements at positions 4 with values 12

# Cross product (dot product)
sparse_crossprod(x, y)
#> [1] 12
```

### Statistical functions

``` r
# Mean (including zeros)
mean(x)
#> [1] 1.5

# Norm (Euclidean/L2 norm)
norm(x)
#> [1] 5.91608

# Sum
sparse_sum(x)
#> [1] 9

# Standardize
standardize(x)
#> Sparse Numeric Vector: Length = 6 
#> Non-zero elements at positions 1 2 3 4 5 6 with values -0.2411214 -0.7233642 -0.7233642 0.7233642 -0.7233642 1.68785
```

### Visualization

``` r
plot(x, y)
```

## Features

- Standard arithmetic operations: `+`, `-`, `*`
- Statistical functions: `mean()`, `norm()`, `standardize()`
- Cross product operation
- Coercion
- Visualization with `plot()`
