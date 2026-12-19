# Fingerprint of the data, used to check that `prev_shapr_object` is continued with the same data

A hash of the ordered data. For forecasts, it also covers the `y` and
`xreg` histories and the indices, lags and horizon that the predictions
use.

## Usage

``` r
get_data_fingerprint(internal)
```

## Arguments

- internal:

  List. Holds all parameters, data, functions and computed objects used
  within
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  The list contains one or more of the elements `parameters`, `data`,
  `objects`, `iter_list`, `timing_list`, `main_timing_list`, `output`,
  and `iter_timing_list`.

## Value

Character string.
