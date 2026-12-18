# Get the v(S) values of one forecast horizon

`dt_vS` has one row per distinct coalition across all horizons, while
`X_list[[i]]` numbers the coalitions of horizon `i` on its own. This
returns the v(S) columns of horizon `i` with `id_coalition` in the
numbering of `X_list[[i]]`.

## Usage

``` r
get_horizon_vS(dt_vS, id_coalition_mapper_dt, i)
```

## Arguments

- dt_vS:

  data.table. The contribution matrix, with the column `id_coalition` in
  the numbering shared by all horizons, and one column `p_hat<h>_<j>`
  with the v(S) values of horizon `h` and observation `j`.

- id_coalition_mapper_dt:

  data.table. Maps the coalitions of each horizon to the rows of
  `dt_vS`, using the columns `horizon`, `horizon_id_coalition` and
  `id_coalition`.

- i:

  Integer. The horizon.

## Value

A data.table keyed by `id_coalition`, with one row per coalition of
horizon `i`. The columns are `id_coalition`, in the numbering of
`X_list[[i]]`, and `p_hat<i>_1`, ..., `p_hat<i>_<n_explain>`, with the
v(S) values of horizon `i` for each observation.
