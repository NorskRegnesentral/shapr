# Names of the approach-specific arguments of the given approaches

Names of the approach-specific arguments of the given approaches

## Usage

``` r
get_approach_arg_names(approach)
```

## Arguments

- approach:

  Character vector of length `1` or one less than the number of
  features. All elements should either be `"arf"`, `"categorical"`,
  `"copula"`, `"ctree"`, `"empirical"`, `"gaussian"`, `"independence"`,
  `"regression_separate"`, `"regression_surrogate"`, `"timeseries"`, or
  `"vaeac"`. The two regression approaches cannot be combined with any
  other approach. See details for more information.

## Value

Character vector.
