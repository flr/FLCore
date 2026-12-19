# Spawners per recruit at zero fishing mortality

Calculates `spr0`, the spawners per recruit at F=0, as the intercept of
a linear regression of spawners per recruit (`ssb/rec`) on fishing
mortality (`fbar`), computed separately for each iteration. The
`FLStock` and `FLSR` methods extract the required inputs and call the
`FLQuant` method.

## Arguments

- ssb:

  Spawning stock, as an `FLQuant`, `FLStock` or `FLSR` object.

- rec:

  Recruitment, as an `FLQuant`.

- fbar:

  Mean fishing mortality, as an `FLQuant`.

- ...:

  Further arguments passed to methods.

## Value

An `FLPar` with element `spr0` for each iteration.

## Author

The FLR Team
