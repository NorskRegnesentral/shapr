# Calculate the Weight Matrix for Exact Asymmetric Shapley Values

For feature `i` in component `C_k`, let `E_k` contain all earlier
components and let `m_k` be the size of `C_k`. The asymmetric Shapley
value is \$\$\phi_i = \sum\_{T \subseteq C_k \setminus \\i\\}
\frac{1}{m_k {m_k-1 \choose \|T\|}} \[v(E_k \cup T \cup \\i\\) - v(E_k
\cup T)\].\$\$ This averages marginal contributions over all permissible
feature orders without enumerating those orders.

## Usage

``` r
weight_matrix_asymmetric(X, causal_ordering)
```

## Arguments

- X:

  Coalition table containing all coalitions respecting
  `causal_ordering`.

- causal_ordering:

  List of integer vectors specifying the ordered feature/group
  components.

## Value

Numeric matrix with one column per coalition and one row per
feature/group plus the baseline row.
