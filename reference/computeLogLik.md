# Log-likelihood of an FLModel at its current parameters

Evaluates the log-likelihood function of an `FLModel` at the parameter
values stored in its `params` slot, and returns it with its degrees of
freedom.

## Usage

``` r
computeLogLik(object, ...)

# S4 method for class 'FLModel'
computeLogLik(object, ...)
```

## Arguments

- object:

  An `FLModel` object.

- ...:

  Further arguments passed to methods; not used by the method.

## Value

An object of class `logLik`, with the `df` attribute set to the number
of parameters.

## Author

The FLR Team
