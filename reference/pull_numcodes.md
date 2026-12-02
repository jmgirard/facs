# Pull the code numbers from a FACS coding string

Pull the code numbers from a FACS coding string

## Usage

``` r
pull_numcodes(x)
```

## Arguments

- x:

  A single FACS coding string, such as `"1+2+L12C"`.

## Value

An integer vector of the code numbers in `x`, in the order given,
without prefix or suffix letters.

## Examples

``` r
pull_numcodes("1+2+L12C")
#> [1]  1  2 12
```
