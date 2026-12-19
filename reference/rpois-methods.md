# Random deviates with mean lambda

Generates random deviates for an `FLQuant` of values `lambda`, with the
dimensions and dimnames of `lambda`. The deviates are drawn with
[`stats::rnorm()`](https://rdrr.io/r/stats/Normal.html) using `lambda`
as mean and a standard deviation of 1.

## Usage

``` r
# S4 method for class 'numeric,FLQuant'
rpois(n = 1, lambda)
```

## Arguments

- n:

  Number of samples to draw, or an `FLQuant` whose dimensions and
  dimnames are used for the result.

- lambda:

  Mean of the deviates, as an `FLQuant` with a single iteration.

## Value

An `FLQuant` of random deviates.

## Author

The FLR Team
