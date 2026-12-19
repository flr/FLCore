# Catch curve estimates of total mortality at age (Z)

Catch curve estimates of total mortality at age (Z)

## Usage

``` r
acc(object, ...)

# S4 method for class 'FLQuant'
acc(object, ages = seq(dim(object)[1]))

# S4 method for class 'FLStock'
acc(
  object,
  metric = "catch.n",
  ages = seq(range(object, "minfbar"), range(object, "plusgroup") - 1)
)
```

## Arguments

- object:

  An input object of the right class

- ...:

  Further arguments passed to methods.

- ages:

  Ages to uise, as number or character string

- metric:

  Slot or metric to use, defaults to "catch.n"

## Examples

``` r
data(ple4)
# catch curve from FLQuant
acc(catch.n(ple4), ages=2:9)
#> An object of class "FLQuant"
#> , , unit = unique, season = all, area = unique
#> 
#>      year
#> age   1957  1958  1959  1960  1961  1962  1963  1964  1965  1966  1967  1968 
#>   all 0.359 0.379 0.434 0.485 0.478 0.516 0.513 0.518 0.579 0.524 0.491 0.455
#>      year
#> age   1969  1970  1971  1972  1973  1974  1975  1976  1977  1978  1979  1980 
#>   all 0.410 0.409 0.369 0.302 0.401 0.531 0.612 0.622 0.598 0.640 0.654 0.620
#>      year
#> age   1981  1982  1983  1984  1985  1986  1987  1988  1989  1990  1991  1992 
#>   all 0.572 0.637 0.735 0.755 0.737 0.768 0.834 0.803 0.782 0.715 0.691 0.625
#>      year
#> age   1993  1994  1995  1996  1997  1998  1999  2000  2001  2002  2003  2004 
#>   all 0.557 0.505 0.565 0.618 0.682 0.819 0.834 0.838 0.869 0.837 0.867 0.779
#>      year
#> age   2005  2006  2007  2008  2009  2010  2011  2012  2013  2014  2015  2016 
#>   all 0.738 0.793 0.786 0.797 0.766 0.675 0.724 0.683 0.682 0.642 0.607 0.572
#>      year
#> age   2017 
#>   all 0.566
#> 
#> units:  z 
# catch curve from FLStock, takes catch.n
acc(ple4)
#> An object of class "FLQuant"
#> , , unit = unique, season = all, area = unique
#> 
#>      year
#> age   1957  1958  1959  1960  1961  1962  1963  1964  1965  1966  1967  1968 
#>   all 0.359 0.379 0.434 0.485 0.478 0.516 0.513 0.518 0.579 0.524 0.491 0.455
#>      year
#> age   1969  1970  1971  1972  1973  1974  1975  1976  1977  1978  1979  1980 
#>   all 0.410 0.409 0.369 0.302 0.401 0.531 0.612 0.622 0.598 0.640 0.654 0.620
#>      year
#> age   1981  1982  1983  1984  1985  1986  1987  1988  1989  1990  1991  1992 
#>   all 0.572 0.637 0.735 0.755 0.737 0.768 0.834 0.803 0.782 0.715 0.691 0.625
#>      year
#> age   1993  1994  1995  1996  1997  1998  1999  2000  2001  2002  2003  2004 
#>   all 0.557 0.505 0.565 0.618 0.682 0.819 0.834 0.838 0.869 0.837 0.867 0.779
#>      year
#> age   2005  2006  2007  2008  2009  2010  2011  2012  2013  2014  2015  2016 
#>   all 0.738 0.793 0.786 0.797 0.766 0.675 0.724 0.683 0.682 0.642 0.607 0.572
#>      year
#> age   2017 
#>   all 0.566
#> 
#> units:  z 
# Takes landings.n
acc(ple4, metric="landings.n")
#> An object of class "FLQuant"
#> , , unit = unique, season = all, area = unique
#> 
#>      year
#> age   1957   1958   1959   1960   1961   1962   1963   1964   1965   1966  
#>   all 0.1546 0.1386 0.1870 0.1712 0.0546 0.0575 0.1048 0.2443 0.2097 0.0993
#>      year
#> age   1967   1968   1969   1970   1971   1972   1973   1974   1975   1976  
#>   all 0.1202 0.2129 0.2397 0.1883 0.2107 0.1978 0.3204 0.3076 0.3312 0.4421
#>      year
#> age   1977   1978   1979   1980   1981   1982   1983   1984   1985   1986  
#>   all 0.4337 0.5035 0.4898 0.5320 0.4825 0.4974 0.5924 0.5844 0.6055 0.5685
#>      year
#> age   1987   1988   1989   1990   1991   1992   1993   1994   1995   1996  
#>   all 0.5415 0.4130 0.5060 0.4650 0.4490 0.4181 0.4151 0.3911 0.4563 0.4157
#>      year
#> age   1997   1998   1999   2000   2001   2002   2003   2004   2005   2006  
#>   all 0.4001 0.4633 0.4844 0.5825 0.5540 0.5705 0.6086 0.4947 0.4352 0.5305
#>      year
#> age   2007   2008   2009   2010   2011   2012   2013   2014   2015   2016  
#>   all 0.5596 0.5737 0.5148 0.4403 0.4600 0.2726 0.3759 0.2418 0.1475 0.1850
#>      year
#> age   2017  
#>   all 0.1807
#> 
#> units:  z 
```
