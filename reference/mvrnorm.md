# Multivariate normal random deviates

Generates samples from a multivariate normal distribution, as
[`MASS::mvrnorm()`](https://rdrr.io/pkg/MASS/man/mvrnorm.html), for
numeric vectors and for the FLR classes `FLPar`, `FLQuant` and
`FLModelSim`, whose parameters are sampled from the covariance matrix
given or estimated from the mean.

## Usage

``` r
mvrnorm(n = 1, mu, Sigma, tol = 1e-06, empirical = FALSE, EISPACK = FALSE)

# S4 method for class 'numeric,FLQuant,matrix,ANY,ANY,ANY'
mvrnorm(n = 1, mu, Sigma)

# S4 method for class 'numeric,FLQuant,missing,ANY,ANY,ANY'
mvrnorm(n = 1, mu)

# S4 method for class 'numeric,FLPar,matrix,missing,missing,missing'
mvrnorm(n, mu, Sigma)

# S4 method for class 'numeric,FLModelSim,missing,missing,missing,missing'
mvrnorm(n, mu)

# S4 method for class 'FLModelSim,missing,missing,missing,missing,missing'
mvrnorm(n)
```

## Arguments

- n:

  Number of samples to generate, or for `FLModelSim` the object to
  sample from.

- mu:

  Mean vector, as a numeric vector, `FLPar`, `FLQuant` or `FLModelSim`.

- Sigma:

  Covariance matrix. For `FLQuant`, if missing, it is estimated from
  `mu`.

- tol:

  Argument of
  [`MASS::mvrnorm()`](https://rdrr.io/pkg/MASS/man/mvrnorm.html); not
  used by the FLR methods.

- empirical:

  Argument of
  [`MASS::mvrnorm()`](https://rdrr.io/pkg/MASS/man/mvrnorm.html); not
  used by the FLR methods.

- EISPACK:

  Argument of
  [`MASS::mvrnorm()`](https://rdrr.io/pkg/MASS/man/mvrnorm.html); not
  used by the FLR methods.

## Value

The samples, as a numeric matrix or an object of the class of `mu`.

## Author

The FLR Team
