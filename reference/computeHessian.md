# Hessian of the log-likelihood of an FLModel

Computes the numerical Hessian matrix of the log-likelihood of an
`FLModel` with respect to its parameters, using the derivative code
adapted from the numDeriv package.

## Usage

``` r
computeHessian(object, ...)

# S4 method for class 'FLModel'
computeHessian(
  object,
  eps = 1e-04,
  d = 1e-04,
  zero.tol = sqrt(.Machine$double.eps/7e-07),
  r = 4,
  v = 2
)
```

## Arguments

- object:

  An `FLModel` object.

- ...:

  Further arguments passed to methods; not used by the method.

- eps:

  Step size for the numerical derivatives; not used by the method,
  included for compatibility with numDeriv.

- d:

  Relative step size for the numerical derivatives; not used by the
  method, included for compatibility with numDeriv.

- zero.tol:

  Tolerance below which values are treated as zero; not used by the
  method, included for compatibility with numDeriv.

- r:

  Number of Richardson extrapolation steps; not used by the method,
  included for compatibility with numDeriv.

- v:

  Reduction factor for the step size; not used by the method, included
  for compatibility with numDeriv.

## Value

A square matrix, named by the parameters of the model, with the Hessian.

## Author

The FLR Team
