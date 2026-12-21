# Check That No Feature Uses a Name Reserved for Internal Columns

A feature must not have the same name as one of the internal columns, as
it would clash with it. The reserved names are

- `.SD`, `.N` and `.I` (data.table special symbols),

- `id`, `id_coalition` and `w` for the Monte Carlo approaches,

- `N`, `joint_prob`, `id_all`, `prob`, `marg_prob`, `cond_prob` and
  `<feature>_conditioned` for `categorical`,

- `y_hat` for the regression approaches, and `mask_<feature>` for
  `regression_surrogate`.

## Usage

``` r
check_reserved_feature_names(feature_names, approach)
```

## Arguments

- feature_names:

  Character vector. The names of the features.

- approach:

  Character vector of length `1` or one less than the number of
  features. All elements should either be `"arf"`, `"categorical"`,
  `"copula"`, `"ctree"`, `"empirical"`, `"gaussian"`, `"independence"`,
  `"regression_separate"`, `"regression_surrogate"`, `"timeseries"`, or
  `"vaeac"`. The two regression approaches cannot be combined with any
  other approach. See details for more information.

## Value

`NULL`, invisibly. Gives an error if a name is reserved.
