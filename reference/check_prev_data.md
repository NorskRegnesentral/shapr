# Check that the data fingerprint matches that of `prev_shapr_object`

Check that the data fingerprint matches that of `prev_shapr_object`

## Usage

``` r
check_prev_data(internal, prev_params)
```

## Arguments

- internal:

  List. Holds all parameters, data, functions and computed objects used
  within
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  The list contains one or more of the elements `parameters`, `data`,
  `objects`, `iter_list`, `timing_list`, `main_timing_list`, `output`,
  and `iter_timing_list`.

- prev_params:

  List with the parameters of `prev_shapr_object`.

## Value

`NULL` (invisibly). Errors if the data differ.
