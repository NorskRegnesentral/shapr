# Get the Feature Specifications of a Formula-Based Model

Shared by
[`get_model_specs()`](https://norskregnesentral.github.io/shapr/reference/get_model_specs.md)
for `lm`, `glm` and `gam` models.

## Usage

``` r
get_formula_model_specs(x)
```

## Arguments

- x:

  A fitted model with a formula, `terms` with a `dataClasses` attribute,
  and `xlevels`.

## Value

A list with the elements `labels`, `classes` and `factor_levels`.

## Details

The labels are the variables in the formula. A variable used only inside
a transformation (e.g. `log(x)`, `I(x^2)`, `factor(x)` or `s(x)`) has no
class of its own in the model, so its class is `NA`, and shapr then uses
the class and factor levels from the data.
