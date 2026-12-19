# Class FLI

A VIRTUAL class that holds data and parameters related to abundance
indices.

## Usage

``` r
# S4 method for class 'FLI'
dim(x)
```

## Arguments

- x:

  An input object

## Slots

- distribution:

  Statistical distribution of the index values (`character`).

- index:

  Index values (`FLQuant`).

- index.var:

  Variance of the index (`FLQuant`).

- catch.n:

  Catch numbers used to create the index (`FLQuant`).

- catch.wt:

  Catch weight of the index (`FLQuant`).

- effort:

  Effort used to create the index (`FLQuant`).

- sel.pattern:

  Selection pattern for the index (`FLQuant`).

- index.q:

  Catchability of the index (`FLQuant`).

- name:

  Name of the stock (`character`).

- desc:

  General description of the object (`character`).

- range:

  Range of the object (`numeric`)

## Validity

- Dimensions:

  All FLQuant slots must have iters equal to 1 or 'n'.

- Iters:

  The dimname for iter\\1\\ should be '1'.

- Dimnames:

  The name of the quant dimension must be the same for all FLQuant
  slots.

## See also

[computeCatch](compute.md), [dims](dims.md), [iter](iter.md),
[plot](https://rdrr.io/r/graphics/plot.default.html),
[propagate](propagate.md),
[summary](https://rdrr.io/r/base/summary.html),
[transform](https://rdrr.io/r/base/transform.html), [trim](trim.md),
[window](https://rdrr.io/r/stats/window.html), [FLComp](FLComp.md)

## Author

The FLR Team
