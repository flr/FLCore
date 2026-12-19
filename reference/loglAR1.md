# Log-likelihood of an AR(1) process for stock-recruitment residuals

Computes the concentrated log-likelihood of the residuals between
observed and predicted values, assumed to follow a first-order
autoregressive (AR(1)) process. Used by the stock-recruitment models in
[SRModels](SRModels.md) to fit parameters by maximum likelihood.

## Usage

``` r
loglAR1(obs, hat, ...)

# S4 method for class 'FLQuant,FLQuant'
loglAR1(obs, hat, rho = 0)

# S4 method for class 'numeric,numeric'
loglAR1(obs, hat, rho = 0)
```

## Arguments

- obs:

  Observed values, as a numeric vector or `FLQuant`, e.g. log
  recruitment.

- hat:

  Predicted values on the same scale as `obs`, e.g. log of the model
  prediction.

- ...:

  Further arguments passed to methods.

- rho:

  Autoregressive parameter of the AR(1) process; defaults to 0.

## Value

The log-likelihood, as a numeric value.

## Author

The FLR Team
