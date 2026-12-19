# Random log-normal deviates

Generates log-normal random deviates, as
[`stats::rlnorm()`](https://rdrr.io/r/stats/Lognormal.html), for numeric
parameters and for the FLR classes `FLQuant`, `FLPar` and
`FLQuantPoint`. The result has the dimensions and dimnames of the
`FLQuant` or `FLPar` supplied.

## Usage

``` r
# S4 method for class 'numeric,FLQuant,FLQuant'
rlnorm(n = 1, meanlog = 0, sdlog = 1)

# S4 method for class 'numeric,FLQuant,numeric'
rlnorm(n = 1, meanlog = 0, sdlog = 1)

# S4 method for class 'numeric,numeric,FLQuant'
rlnorm(n = 1, meanlog = 0, sdlog = 1)

# S4 method for class 'numeric,FLQuant,missing'
rlnorm(n = 1, meanlog = 0, sdlog = 1)

# S4 method for class 'numeric,missing,FLQuant'
rlnorm(n = 1, meanlog = 0, sdlog = 1)

# S4 method for class 'FLQuant,ANY,ANY'
rlnorm(n, meanlog = 0, sdlog = 1)

# S4 method for class 'missing,FLQuant,ANY'
rlnorm(meanlog, sdlog = 1)

# S4 method for class 'missing,FLQuant,FLQuant'
rlnorm(meanlog, sdlog)

# S4 method for class 'numeric,FLQuantPoint,missing'
rlnorm(n = 1, meanlog)

# S4 method for class 'numeric,FLPar,FLPar'
rlnorm(n = 1, meanlog = 0, sdlog = 1)

# S4 method for class 'numeric,FLPar,numeric'
rlnorm(n = 1, meanlog = 0, sdlog = 1)

# S4 method for class 'numeric,numeric,FLPar'
rlnorm(n = 1, meanlog = 0, sdlog = 1)

# S4 method for class 'numeric,FLPar,missing'
rlnorm(n = 1, meanlog = 0, sdlog = 1)

# S4 method for class 'numeric,missing,FLPar'
rlnorm(n = 1, meanlog = 0, sdlog = 1)

# S4 method for class 'FLPar,ANY,ANY'
rlnorm(n, meanlog = 0, sdlog = 1)
```

## Arguments

- n:

  Number of samples to draw, or an `FLQuant` or `FLPar` whose dimensions
  and dimnames are used for the result.

- meanlog:

  Mean of the log-normal distribution, as a numeric value, `FLQuant` or
  `FLPar`. For `FLQuantPoint`, its mean is used. If missing, 0.

- sdlog:

  Standard deviation of the log-normal distribution, as a numeric value,
  `FLQuant` or `FLPar`. If missing, 1; for `FLQuantPoint`, the square
  root of its variance.

## Value

An object of the class of the `FLQuant`, `FLPar` or `FLQuantPoint`
supplied, or a numeric vector.

## See also

[`rlnormar1()`](rlnormar1.md)

## Author

The FLR Team
