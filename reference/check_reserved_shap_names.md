# Check That No Feature or Group Uses a Reserved Output Name

The Shapley value output has a `none` column, and `explain_id` (for
[`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md))
or `explain_idx` and `horizon` (for
[`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md))
columns. The tables of the iterations also have an `iter` column. A
feature or group with one of these names would clash with them.

## Usage

``` r
check_reserved_shap_names(shap_names, type)
```

## Arguments

- shap_names:

  Character vector. The names of the Shapley values.

- type:

  Character. Either "regular" or "forecast", matching the function the
  call originated from, and thus the type of explanation to generate.

## Value

`NULL`, invisibly. Gives an error if a name is reserved.
