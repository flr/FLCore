# Class FLArray

A basic 6D array class. No objects of this class are created in FLCore,
as it is used only for method inheritance.

## Usage

``` r
# S4 method for class 'FLArray'
dim(x)
```

## Arguments

- x:

  An input object

## Slots

- .Data:

  Internal S4 data representation, of class `array`.

## Validity

- Dimensions::

  Array must have 6 dimensions

- Content::

  Array must be of class `numeric`

## See also

[`FLQuant`](FLQuant.md), [`FLCohort`](FLCohort.md)

## Author

The FLR Team
