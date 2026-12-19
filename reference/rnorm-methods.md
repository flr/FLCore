# Random normal deviates

Generates normal random deviates, as
[`stats::rnorm()`](https://rdrr.io/r/stats/Normal.html), for numeric
parameters and for the FLR classes `FLQuant`, `FLPar` and
`FLQuantPoint`. The result has the dimensions and dimnames of the
`FLQuant` or `FLPar` supplied.

## Usage

``` r
# S4 method for class 'numeric,FLQuant,FLQuant'
rnorm(n = 1, mean = 0, sd = 1)

# S4 method for class 'numeric,FLQuant,numeric'
rnorm(n = 1, mean = 0, sd = 1)

# S4 method for class 'numeric,numeric,FLQuant'
rnorm(n = 1, mean = 0, sd = 1)

# S4 method for class 'numeric,FLQuant,missing'
rnorm(n = 1, mean)

# S4 method for class 'numeric,missing,FLQuant'
rnorm(n = 1, sd)

# S4 method for class 'missing,FLQuant,numeric'
rnorm(mean, sd = 1)

# S4 method for class 'missing,numeric,FLQuant'
rnorm(mean = 0, sd)

# S4 method for class 'missing,FLQuant,FLQuant'
rnorm(mean, sd)

# S4 method for class 'numeric,FLQuantPoint,missing'
rnorm(n = 1, mean)

# S4 method for class 'numeric,FLPar,FLPar'
rnorm(n = 1, mean = 0, sd = 1)

# S4 method for class 'numeric,FLPar,numeric'
rnorm(n = 1, mean = 0, sd = 1)

# S4 method for class 'numeric,numeric,FLPar'
rnorm(n = 1, mean = 0, sd = 1)

# S4 method for class 'numeric,FLPar,missing'
rnorm(n = 1, mean = 0, sd = 1)

# S4 method for class 'numeric,missing,FLPar'
rnorm(n = 1, mean = 0, sd = 1)

# S4 method for class 'FLPar,ANY,ANY'
rnorm(n, mean = 0, sd = 1)
```

## Arguments

- n:

  Number of samples to draw, or an `FLQuant` or `FLPar` whose dimensions
  and dimnames are used for the result.

- mean:

  Mean of the normal distribution, as a numeric value, `FLQuant` or
  `FLPar`. For `FLQuantPoint`, its mean is used. If missing, 0.

- sd:

  Standard deviation of the normal distribution, as a numeric value,
  `FLQuant` or `FLPar`. If missing, 1; for `FLQuantPoint`, the square
  root of its variance.

## Value

An object of the class of the `FLQuant`, `FLPar` or `FLQuantPoint`
supplied, or a numeric vector.

## Author

The FLR Team
