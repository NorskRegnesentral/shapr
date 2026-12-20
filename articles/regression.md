# Shapley value explanations using the regression paradigm

This vignette elaborates and demonstrates the regression paradigm
explained in Olsen et al. (2024). We describe how to specify the
regression model, how to enable automatic cross-validation of the
model’s hyperparameters, and applying pre-processing steps to the data
before fitting the regression models. We refer to Olsen et al. (2024)
for when one should use the different paradigms, method classes, and
methods.

Olsen et al. (2024) divides the regression paradigm into the separate
and surrogate regression method classes. In this vignette, we briefly
introduce the two method classes. For an in-depth explanation, we refer
the reader to Sections 3.5 and 3.6 in Olsen et al. (2024).

Briefly stated, the regression paradigm uses regression models to
directly estimate the contribution function
$`v(S) = E[f(\boldsymbol{x})|\boldsymbol{x}_S = \boldsymbol{x}_S^*]`$.
The separate regression method class fits a separate regression model
for each coalition $`S`$, while the surrogate regression method class
fits a single regression model to simultaneously predict the
contribution function for all coalitions.

The `shapr` package supports any regression model from the popular
`tidymodels` package developed by Kuhn and Wickham (2020). The
[`tidymodels`](https://www.tidymodels.org/) framework is a collection of
packages for modeling and machine learning using
[`tidyverse`](https://tidyverse.org/) principles. Some packages included
in the `tidymodels` framework are `parsnip`, `recipes`, `workflows`,
`tune`, and `rsample`; see the [setup](#setup) section below for more
examples. Furthermore, click
[here](https://www.tidymodels.org/find/parsnip/) to access the complete
list of supported regression models in the `tidymodels` package. There
are currently 80 supported models, but the framework also allows adding
regression models not already implemented in `tidymodels`. It is also
possible to apply a wide range of pre-processing data steps. For
instance, we can either apply the linear regression model directly to
the data or pre-process the data to compute principal components
(principal component regression) before fitting the linear regression to
the first few eigenvectors (processed features), see the
[pre-process](#separate_preproc) section for an example. In the [add new
regression methods](#new) section, we demonstrate how to incorporate the
projection pursuit regression model into the `tidymodels` framework.

Note that our framework does not currently support model formulas with
special terms. For example, we do not support
[`parsnip::gen_additive_mod`](https://parsnip.tidymodels.org/reference/gen_additive_mod.html)
(i.e., [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html)) as it
uses a non-standard notion in its formulas (in this case, the
`s(feature, k = 2)` function). See `?parsnip::model_formula()` for more
information. However, this hurdle is overcome by pre-processing data
steps containing spline functions, which we showcase in the
[pre-process](#separate_preproc) section for the separate regression
method class.

In the [mixed data](#mixed) section, we demonstrate that the
regression-based methods work on mixed data, too. However, we must add a
pre-processing step for the regression models that do not natively
support categorical data to encode the categorical features.

We use the same data and predictive models in this vignette as in the
general usage.

See the end of the [continuous data](#summary_figures) and [mixed
data](#summary_mixed) sections for summary figures of all the methods
used in this vignette to compute the Shapley value explanations.

## The separate regression method class

In the `regression_separate` methods, we train a new regression model
$`g_S(\boldsymbol{x}_S)`$ to estimate the conditional expectation for
each coalition of features.

The idea is to estimate
$`v(S) = E[f(\boldsymbol{x})|\boldsymbol{x}_S = \boldsymbol{x}_S^*] = E[f(\boldsymbol{x}_{\bar{S}},\boldsymbol{x}_S)|\boldsymbol{x}_S=\boldsymbol{x}_S^*]`$
separately for each coalition $`S`$ using regression. Let
$`\mathcal{D} = \{ \boldsymbol{x}^{[i]}, y^{[i]} \}_{i=1}^{N_{\text{train}}}`$
denote the training data, where $`\boldsymbol{x}^{[i]}`$ is the $`i`$th
$`M`$-dimensional input and $`y^{[i]}`$ is the associated response. For
each coalition $`S \subseteq \{1,2,\dots,M\}`$, the corresponding
training data set is
``` math
\begin{align*}
            \mathcal{D}_S
            =
            \{\boldsymbol{x}_S^{[i]}, f(\underbrace{\boldsymbol{x}_\bar{S}^{[i]}, \boldsymbol{x}_S^{[i]}}_{\boldsymbol{x}^{[i]}})\}_{i=1}^{N_{\text{train}}}
            =
            \{\boldsymbol{x}_S^{[i]}, \underbrace{f(\boldsymbol{x}^{[i]})}_{z^{[i]}}\}_{i=1}^{N_{\text{train}}}
            =
            \{\boldsymbol{x}_S^{[i]}, z^{[i]}\}_{i=1}^{N_{\text{train}}}.
\end{align*}
```

For each data set $`\mathcal{D}_S`$, we train a regression model
$`g_S(\boldsymbol{x}_S)`$ with respect to the mean squared error loss
function. That is, we fit a regression model where the prediction
$`f(\boldsymbol{x})`$ is acting as the response and the feature subset
of coalition $`S`$, $`\boldsymbol{x}_S`$, is acting as the available
features. The optimal model, with respect to the loss function, is
$`g^*_S(\boldsymbol{x}_S) = E[z|\boldsymbol{x}_S] = E[f(\boldsymbol{x}_\bar{S}, \boldsymbol{x}_S)|\boldsymbol{x}_S]`$,
which corresponds to the contribution function $`v(S)`$. The regression
model $`g_S`$ aims for the optimal, hence, it resembles/estimates the
contribution function, i.e.,
$`g_S(\boldsymbol{x}_S) = \hat{v}(S) \approx v(S) = E[f(\boldsymbol{x}_\bar{S}, \boldsymbol{x}_S) | \boldsymbol{x}_S = \boldsymbol{x}_S^*]`$.

### Code

In this supplementary vignette, we use the same data and explain the
same model type as in the general usage. We train a simple `xgboost`
model on the `airquality` dataset and demonstrate how to use the `shapr`
and the separate regression method class to explain the individual
predictions.

#### Setup

First, we set up the `airquality` dataset and train an `xgboost` model,
whose predictions we want to explain using the Shapley value explanation
framework. We import all packages in the `tidymodels` framework in the
code chunk below, but we could have specified them directly, too. In
this vignette, we use the following packages in the `tidymodels`
framework: `parsnip`, `recipes`, `workflows`, `dials`, `hardhat`,
`tibble`, `rlang`, and `ggplot2`. We include the `package::function()`
notation throughout this vignette to indicate which package the
functions originate from in the `tidymodels` framework.

``` r

# Either use `library(tidymodels)` or separately specify the libraries indicated
# above
library(tidymodels)
library(shapr)

# Ensure that shapr's functions are prioritized, otherwise we need to use the
# `shapr::` prefix when calling explain(). The `conflicted` package is imported
# by `tidymodels`.
conflicted::conflicts_prefer(shapr::explain, shapr::prepare_data)
```

``` r

# Other libraries
library(xgboost)
library(data.table)

data("airquality")
data <- data.table::as.data.table(airquality)
data <- data[complete.cases(data), ]

x_var <- c("Solar.R", "Wind", "Temp", "Month")
y_var <- "Ozone"

ind_x_explain <- 1:20
x_train <- data[-ind_x_explain, ..x_var]
y_train <- data[-ind_x_explain, get(y_var)]
x_explain <- data[ind_x_explain, ..x_var]

# Fitting a basic xgboost model to the training data
set.seed(123) # Set seed for reproducibility
model <- xgboost::xgboost(
  x = x_train,
  y = y_train,
  nround = 20,
  verbosity = 0
)

# Specifying the phi_0, i.e. the expected prediction without any features
p0 <- mean(y_train)

# List to store all the explanation objects
explanation_list <- list()
```

To make the rest of the vignette easier to follow, we create some helper
functions that plot and summarize the results of the explanation
methods. This code block is optional to understand and can be skipped.

``` r

# Plot the MSEv criterion scores as horizontal bars and add dashed line of one
# method's score
plot_MSEv_scores <- function(explanation_list, method_line = NULL) {
  fig <- plot_MSEv_eval_crit(explanation_list) +
    ggplot2::theme(legend.position = "none") +
    ggplot2::coord_flip() +
    ggplot2::theme(plot.title = ggplot2::element_text(size = ggplot2::rel(0.95)))
  fig <- fig + ggplot2::scale_x_discrete(limits = rev(levels(fig$data$Method)))
  if (!is.null(method_line) && method_line %in% fig$data$Method) {
    fig <- fig + ggplot2::geom_hline(
      yintercept = fig$data$MSEv[fig$data$Method == method_line],
      linetype = "dashed",
      color = "black"
    )
  }
  return(fig)
}

# Extract the MSEv criterion scores and elapsed times
print_MSEv_scores_and_time <- function(explanation_list) {
  res <- as.data.frame(t(sapply(
    explanation_list,
    function(explanation) {
      round(c(explanation$MSEv$MSEv$MSEv, explanation$timing$summary$total_time_secs), 2)
    }
  )))
  colnames(res) <- c("MSEv", "Time")
  return(res)
}

# Extract the k best methods in decreasing order
get_k_best_methods <- function(explanation_list, k_best) {
  res <- print_MSEv_scores_and_time(explanation_list)
  return(rownames(res)[order(res$MSEv)[seq(k_best)]])
}
```

To establish a baseline against which to compare the regression methods,
we will compare them with the Monte Carlo-based `empirical` approach
with default hyperparameters. In the last section, we include all Monte
Carlo-based methods implemented in `shapr` to make an extensive
comparison.

``` r

# Compute the Shapley value explanations using the empirical method
explanation_list$MC_empirical <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  approach = "empirical",
  phi0 = p0,
  seed = 1
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:01:11 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Monte Carlo integration
#> • Approach: empirical
#> • Procedure: Non-iterative
#> • Number of Monte Carlo integration samples: 1000
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b626011ea.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 3.7 seconds.
```

#### Linear regression model

Then we compute the Shapley value explanations using a linear regression
model and the separate regression method class.

``` r

explanation_list$sep_lm <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  approach = "regression_separate",
  regression.model = parsnip::linear_reg()
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:01:15 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b1be1cf43.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.7 seconds.
```

A linear model is often not flexible enough to properly model the
contribution function. Thus, it can produce inaccurate Shapley value
explanations. The figure below shows that the `empirical` approach
outperforms the linear regression model approach quite significantly
concerning the $`\operatorname{MSE}_v`$ evaluation criterion.

``` r

plot_MSEv_scores(explanation_list)
#> ℹ Showing 10 of 20 observations.
```

![](figure_regression/lm-emp-msev-1.webp)

#### Pre-processing

This section describes how to pre-process the data before fitting the
separate regression models. We demonstrate this for the linear
regression model, but we can apply this pre-processing to other
regression methods.

The `recipes` package in the `tidymodels` framework contains many
functions to pre-process the data before fitting the model, for example,
normalization, interaction, encodings, and transformations (e.g., log,
splines, pls, pca). Click
[here](https://recipes.tidymodels.org/reference/index.html) to access a
complete list of all available functions. The list also contains
functions for helping us select which features to apply the functions
to, e.g.,
[`recipes::all_predictors()`](https://recipes.tidymodels.org/reference/has_role.html),
[`recipes::all_numeric_predictors()`](https://recipes.tidymodels.org/reference/has_role.html),
and
[`recipes::all_factor_predictors()`](https://recipes.tidymodels.org/reference/has_role.html)
apply the functions to all features, only the numerical features, and
only the factor features, respectively. We can also specify the names of
the features to which the functions are applied. However, as the
included features change in each coalition, we need to check that the
feature we want to apply the function to is present in the dataset. We
give an example of this below.

First, we demonstrate how to compute the principal components and use
(up to) the first two components for each separate linear regression
model. We write “up to” as we can only compute a single principal
component for the singleton coalitions, i.e., the feature itself. This
regression model is called principal component regression.

``` r

explanation_list$sep_pcr <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::linear_reg(),
  regression.recipe_func = function(regression_recipe) {
    return(recipes::step_pca(regression_recipe, recipes::all_numeric_predictors(), num_comp = 2))
  }
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:01:28 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b4cab4af2.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.8 seconds.
```

Second, we apply a pre-processing step that computes the basis
expansions of the features using natural splines with two degrees of
freedom. This is similar to fitting a generalized additive model.

``` r

explanation_list$sep_splines <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  approach = "regression_separate",
  regression.model = parsnip::linear_reg(),
  regression.recipe_func = function(regression_recipe) {
    return(recipes::step_ns(regression_recipe, recipes::all_numeric_predictors(), deg_free = 2))
  }
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:01:29 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b776cfd92.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.8 seconds.
```

Finally, we provide an example where we include interactions between the
features `Solar.R` and `Wind`, log-transform `Solar.R`, convert `Wind`
to be between 0 and 1 and then take the square root, include polynomials
of the third degree for `Temp`, and apply the Box-Cox transformation to
`Month`. These transformations are only applied when the features are
present for the different separate models.

Furthermore, we stress that the purpose of this example is to highlight
the framework’s flexibility, *not* that the transformations below are
reasonable.

``` r

# Example function of how to apply step functions from the recipes package to
# specific features
regression.recipe_func <- function(recipe) {
  # Get the names of the present features
  feature_names <- recipe$var_info$variable[recipe$var_info$role == "predictor"]

  # If Solar.R and Wind is present, then we add the interaction between them
  if (all(c("Solar.R", "Wind") %in% feature_names)) {
    recipe <- recipes::step_interact(recipe, terms = ~ Solar.R:Wind)
  }

  # If Solar.R is present, then log transform it
  if ("Solar.R" %in% feature_names) recipe <- recipes::step_log(recipe, Solar.R)

  # If Wind is present, then scale it to be between 0 and 1 and then sqrt it
  if ("Wind" %in% feature_names) recipe <- recipes::step_sqrt(recipes::step_range(recipe, Wind))

  # If Temp is present, then expand it using orthogonal polynomials of degree 3
  if ("Temp" %in% feature_names) recipe <- recipes::step_poly(recipe, Temp, degree = 3)

  # If Month is present, then Box-Cox transform it
  if ("Month" %in% feature_names) recipe <- recipes::step_BoxCox(recipe, Month)

  # Finally we normalize all features (not needed as LM does this internally)
  recipe <- recipes::step_normalize(recipe, recipes::all_numeric_predictors())

  return(recipe)
}

# Compute the Shapley values using the pre-processing steps defined above
explanation_list$sep_recipe_example <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::linear_reg(),
  regression.recipe_func = regression.recipe_func
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:01:30 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b4a930331.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 1.2 second.
```

We can examine the $`\operatorname{MSE}_v`$ evaluation scores, and we
see that the method using natural splines significantly outperforms the
other methods.

``` r

# Compare the MSEv criterion of the different explanation methods
plot_MSEv_scores(explanation_list, method_line = "MC_empirical")
#> ℹ Showing 10 of 20 observations.
```

![](figure_regression/preproc-plot-1.webp)

``` r


# Print the MSEv scores and the elapsed time (in seconds) for the different methods
print_MSEv_scores_and_time(explanation_list)
#>                      MSEv Time
#> MC_empirical       188.54 3.69
#> sep_lm             715.79 0.73
#> sep_pcr            761.31 0.82
#> sep_splines        179.15 0.84
#> sep_recipe_example 680.72 1.25
```

#### Other regression models

In the following example, we use a decision tree model instead of the
simple linear regression model.

The `tidymodels` framework supports several implementations of the
decision tree model. We use `set_engine("rpart")` to specify that we
want to use the implementation in the `rpart` package, and we use
`set_mode("regression")` to specify that we are doing regression. The
`tidymodels` framework uses the default hyperparameter values set in
`rpart` when we do not specify them. For the [`rpart`
engine](https://parsnip.tidymodels.org/reference/details_decision_tree_rpart.html),
these defaults correspond to `tree_depth = 30`, `min_n = 20`, and
`cost_complexity = 0.01`. The `min_n` parameter corresponds to
`minsplit` in `rpart`, the minimum number of observations a node must
contain before the tree can split it.

``` r

# Decision tree with specified parameters (stumps)
explanation_list$sep_tree_stump <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::decision_tree(
    tree_depth = 1,
    min_n = 2,
    cost_complexity = 0.01,
    engine = "rpart",
    mode = "regression"
  )
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:01:32 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b53543959.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.7 seconds.

# Decision tree with default parameters
explanation_list$sep_tree_default <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::decision_tree(engine = "rpart", mode = "regression")
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:01:32 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b65fad448.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.7 seconds.
```

We can also set
`regression.model = parsnip::decision_tree(tree_depth = 1, min_n = 2, cost_complexity = 0.01) %>% parsnip::set_engine("rpart") %>% parsnip::set_mode("regression")`
if we want to use the pipe function (`%>%`).

We can now compare the two new methods. The decision tree with default
parameters outperforms the linear model approach concerning the
$`\operatorname{MSE}_v`$ criterion and is on the same level as the
empirical approach. We obtained a worse method by using stumps, i.e.,
trees with depth one.

``` r

# Compare the MSEv criterion of the different explanation methods
plot_MSEv_scores(explanation_list, method_line = "MC_empirical")
#> ℹ Showing 10 of 20 observations.
```

![](figure_regression/decision-tree-plot-1.webp)

``` r

# Print the MSEv scores and the elapsed time (in seconds) for the different methods
print_MSEv_scores_and_time(explanation_list)
#>                      MSEv Time
#> MC_empirical       188.54 3.69
#> sep_lm             715.79 0.73
#> sep_pcr            761.31 0.82
#> sep_splines        179.15 0.84
#> sep_recipe_example 680.72 1.25
#> sep_tree_stump     196.95 0.72
#> sep_tree_default   190.77 0.71
```

#### Cross-validation

Another option is to use cross-validation to tune the hyperparameters.
To do this, we need to specify three things:

1.  In `regression.model`, we need to specify which parameters to tune
    in the model. We do this by setting the parameter equal to
    [`hardhat::tune()`](https://hardhat.tidymodels.org/reference/tune.html).
    For example, if we want to tune the `min_n` parameter in the
    [`parsnip::decision_tree`](https://parsnip.tidymodels.org/reference/decision_tree.html)
    model while using default parameters for the other parameters, then
    we set `parsnip::decision_tree(min_n = hardhat::tune())`.
2.  In `regression.tune_values`, we must provide either a data.frame
    (can also be a data.table or tibble) containing the possible
    hyperparameter values or a function that takes in the training data
    for each combination/coalition and outputs a data.frame containing
    the possible hyperparameter values. The latter allows us to use
    different hyperparameter values for different coalition sizes, which
    is essential if a hyperparameter’s domain changes with the coalition
    size. For example, see the example below where we want to tune the
    `mtry` parameter in `ranger` (random forest). The column names of
    `regression.tune_values` (or the output if it is a function) must
    match the tunable hyperparameters specified in `regression.model`.
    For the decision tree above, the grid must have a single column
    named `min_n`. We can specify the values manually or generate them
    with `dials::grid_regular(dials::min_n(c(5, 20)), levels = 4)`.
3.  Specifying the `regression.vfold_cv_para` parameter is optional. If
    used, then `regression.vfold_cv_para` must be a list specifying the
    parameters to send to the cross-validation function
    [`rsample::vfold_cv()`](https://rsample.tidymodels.org/reference/vfold_cv.html).
    Use
    [`?rsample::vfold_cv`](https://rsample.tidymodels.org/reference/vfold_cv.html)
    to see the default parameters. The names of the objects in the
    `regression.vfold_cv_para` list must match the parameter names in
    [`rsample::vfold_cv()`](https://rsample.tidymodels.org/reference/vfold_cv.html).
    For example, if we want 5-fold cross-validation, we set
    `regression.vfold_cv_para = list(v = 5)`.

First, let us look at some ways to specify `regression.tune_values`.
Note that `dials` have several other grid functions, e.g.,
[`dials::grid_random()`](https://dials.tidymodels.org/reference/grid_regular.html)
and
[`dials::grid_latin_hypercube()`](https://dials.tidymodels.org/reference/grid_max_entropy.html).

``` r

# Possible ways to define the `regression.tune_values` object.
# function(x) dials::grid_regular(dials::min_n(c(5, 20)), levels = 4)
dials::grid_regular(dials::min_n(c(5, 20)), levels = 4)
data.table::data.table(min_n = c(5, 10, 15, 20)) # Can also use data.frame or tibble

# For several hyperparameters
# function(x) dials::grid_regular(dials::min_n(), dials::cost_complexity(), levels = 3)
dials::grid_regular(dials::min_n(), dials::cost_complexity(), levels = 3)
expand.grid(min_n = c(5, 10, 20), cost_complexity = c(0.001, 0.01, 0.1))
```

For the decision tree, we first tune `min_n` using a grid generated by
[`dials::grid_regular()`](https://dials.tidymodels.org/reference/grid_regular.html).
We then tune `min_n` and `cost_complexity` together using a manually
specified grid.

``` r

# Tune the minimum number of observations needed to split a node
explanation_list$sep_tree_cv <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::decision_tree(
    min_n = hardhat::tune(), engine = "rpart", mode = "regression"
  ),
  regression.tune_values = dials::grid_regular(dials::min_n(c(5, 20)), levels = 4),
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:01:34 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b4f32140d.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 19.1 seconds.

# Tune both the minimum split size and cost complexity
explanation_list$sep_tree_cv_2 <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::decision_tree(
    min_n = hardhat::tune(),
    cost_complexity = hardhat::tune(),
    engine = "rpart",
    mode = "regression"
  ),
  regression.tune_values =
    expand.grid(min_n = c(5, 10, 20), cost_complexity = c(0.001, 0.01, 0.1)),
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:01:53 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b7c077f9c.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 35.9 seconds.
```

For the random forest, we keep the default of 500 trees and tune two
parameters that control how the trees split: the number of features
considered at each split (`mtry`) and the minimum node size (`min_n`).
Since `mtry` cannot exceed the number of features in the coalition, we
use a function to generate a separate grid for each coalition. We
include `"vS_details"` in `verbose` to display the cross-validation
results.

``` r

# Using random forest with default parameters
explanation_list$sep_rf <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::rand_forest(engine = "ranger", mode = "regression")
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:02:28 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b5e679186.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 1.2 second.

# Using random forest with parameters tuned by cross-validation
explanation_list$sep_rf_cv <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  verbose = c("basic", "vS_details"), # To get printouts
  approach = "regression_separate",
  regression.model = parsnip::rand_forest(
    mtry = hardhat::tune(), min_n = hardhat::tune(), engine = "ranger", mode = "regression"
  ),
  regression.tune_values =
    function(x) {
      expand.grid(mtry = seq_len(ncol(x)), min_n = c(5, 10, 20))
    },
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:02:30 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b7855eb28.rds'
#>
#> ── Additional details about the regression model
#> Random Forest Model Specification (regression)
#>
#> Main Arguments: mtry = hardhat::tune() min_n = hardhat::tune()
#>
#> Computational engine: ranger
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#>
#> ── Extra info about the tuning of the regression model ──
#>
#> ── Top 6 best configs for  v(1 4) (using 5-fold CV)
#> #1: mtry = 1 min_n = 20 rmse = 28.09 rmse_std_err = 2.54
#> #2: mtry = 2 min_n = 20 rmse = 28.49 rmse_std_err = 2.12
#> #3: mtry = 1 min_n = 10 rmse = 28.60 rmse_std_err = 2.68
#> #4: mtry = 1 min_n = 5 rmse = 28.86 rmse_std_err = 2.62
#> #5: mtry = 2 min_n = 10 rmse = 29.03 rmse_std_err = 2.45
#> #6: mtry = 2 min_n = 5 rmse = 29.37 rmse_std_err = 2.47
#>
#> ── Top 6 best configs for  v(2 4) (using 5-fold CV)
#> #1: mtry = 2 min_n = 5 rmse = 21.34 rmse_std_err = 1.03
#> #2: mtry = 1 min_n = 5 rmse = 21.60 rmse_std_err = 0.51
#> #3: mtry = 2 min_n = 10 rmse = 22.35 rmse_std_err = 1.00
#> #4: mtry = 1 min_n = 10 rmse = 22.51 rmse_std_err = 0.67
#> #5: mtry = 1 min_n = 20 rmse = 23.42 rmse_std_err = 0.85
#> #6: mtry = 2 min_n = 20 rmse = 23.62 rmse_std_err = 1.24
#>
#> ── Top 6 best configs for  v(1 3) (using 5-fold CV)
#> #1: mtry = 1 min_n = 10 rmse = 21.84 rmse_std_err = 3.10
#> #2: mtry = 2 min_n = 10 rmse = 21.95 rmse_std_err = 2.95
#> #3: mtry = 2 min_n = 20 rmse = 22.06 rmse_std_err = 2.81
#> #4: mtry = 1 min_n = 20 rmse = 22.11 rmse_std_err = 2.99
#> #5: mtry = 1 min_n = 5 rmse = 22.11 rmse_std_err = 3.10
#> #6: mtry = 2 min_n = 5 rmse = 22.25 rmse_std_err = 2.90
#>
#> ── Top 6 best configs for  v(3 4) (using 5-fold CV)
#> #1: mtry = 2 min_n = 20 rmse = 21.32 rmse_std_err = 4.54
#> #2: mtry = 1 min_n = 20 rmse = 21.90 rmse_std_err = 4.48
#> #3: mtry = 1 min_n = 10 rmse = 22.04 rmse_std_err = 4.34
#> #4: mtry = 2 min_n = 10 rmse = 22.35 rmse_std_err = 4.24
#> #5: mtry = 1 min_n = 5 rmse = 22.69 rmse_std_err = 4.19
#> #6: mtry = 2 min_n = 5 rmse = 23.97 rmse_std_err = 4.12
#>
#> ── Top 6 best configs for  v(2 3) (using 5-fold CV)
#> #1: mtry = 2 min_n = 5 rmse = 17.96 rmse_std_err = 2.35
#> #2: mtry = 1 min_n = 5 rmse = 18.13 rmse_std_err = 2.09
#> #3: mtry = 1 min_n = 10 rmse = 18.20 rmse_std_err = 2.13
#> #4: mtry = 2 min_n = 10 rmse = 18.51 rmse_std_err = 2.68
#> #5: mtry = 1 min_n = 20 rmse = 18.96 rmse_std_err = 1.98
#> #6: mtry = 2 min_n = 20 rmse = 19.05 rmse_std_err = 2.35
#>
#> ── Top 3 best configs for  v(3) (using 5-fold CV)
#> #1: mtry = 1 min_n = 20 rmse = 21.57 rmse_std_err = 5.22
#> #2: mtry = 1 min_n = 10 rmse = 22.29 rmse_std_err = 4.84
#> #3: mtry = 1 min_n = 5 rmse = 23.01 rmse_std_err = 4.75
#>
#> ── Top 6 best configs for  v(1 2) (using 5-fold CV)
#> #1: mtry = 1 min_n = 10 rmse = 22.30 rmse_std_err = 2.59
#> #2: mtry = 1 min_n = 20 rmse = 22.43 rmse_std_err = 2.74
#> #3: mtry = 2 min_n = 20 rmse = 22.55 rmse_std_err = 2.47
#> #4: mtry = 1 min_n = 5 rmse = 22.65 rmse_std_err = 2.47
#> #5: mtry = 2 min_n = 10 rmse = 22.93 rmse_std_err = 2.43
#> #6: mtry = 2 min_n = 5 rmse = 23.37 rmse_std_err = 2.54
#>
#> ── Top 3 best configs for  v(4) (using 5-fold CV)
#> #1: mtry = 1 min_n = 10 rmse = 32.37 rmse_std_err = 4.26
#> #2: mtry = 1 min_n = 5 rmse = 32.37 rmse_std_err = 4.35
#> #3: mtry = 1 min_n = 20 rmse = 32.46 rmse_std_err = 4.21
#>
#> ── Top 3 best configs for  v(1) (using 5-fold CV)
#> #1: mtry = 1 min_n = 20 rmse = 30.29 rmse_std_err = 2.69
#> #2: mtry = 1 min_n = 10 rmse = 30.38 rmse_std_err = 3.02
#> #3: mtry = 1 min_n = 5 rmse = 30.59 rmse_std_err = 3.34
#>
#> ── Top 3 best configs for  v(2) (using 5-fold CV)
#> #1: mtry = 1 min_n = 20 rmse = 25.75 rmse_std_err = 2.30
#> #2: mtry = 1 min_n = 10 rmse = 26.65 rmse_std_err = 2.20
#> #3: mtry = 1 min_n = 5 rmse = 27.00 rmse_std_err = 2.20
#>
#> ── Top 9 best configs for  v(1 2 4) (using 5-fold CV)
#> #1: mtry = 1 min_n = 5 rmse = 20.64 rmse_std_err = 2.84
#> #2: mtry = 2 min_n = 5 rmse = 20.65 rmse_std_err = 2.49
#> #3: mtry = 2 min_n = 10 rmse = 20.74 rmse_std_err = 2.64
#> #4: mtry = 2 min_n = 20 rmse = 21.09 rmse_std_err = 2.69
#> #5: mtry = 1 min_n = 10 rmse = 21.20 rmse_std_err = 3.12
#> #6: mtry = 3 min_n = 5 rmse = 21.26 rmse_std_err = 2.49
#> #7: mtry = 3 min_n = 10 rmse = 21.27 rmse_std_err = 2.51
#> #8: mtry = 3 min_n = 20 rmse = 21.57 rmse_std_err = 2.64
#> #9: mtry = 1 min_n = 20 rmse = 21.69 rmse_std_err = 3.22
#>
#> ── Top 9 best configs for  v(1 2 3) (using 5-fold CV)
#> #1: mtry = 2 min_n = 5 rmse = 16.62 rmse_std_err = 2.73
#> #2: mtry = 3 min_n = 5 rmse = 16.90 rmse_std_err = 2.66
#> #3: mtry = 1 min_n = 5 rmse = 16.96 rmse_std_err = 3.10
#> #4: mtry = 3 min_n = 10 rmse = 17.01 rmse_std_err = 2.76
#> #5: mtry = 2 min_n = 10 rmse = 17.04 rmse_std_err = 2.79
#> #6: mtry = 1 min_n = 10 rmse = 17.51 rmse_std_err = 3.19
#> #7: mtry = 3 min_n = 20 rmse = 17.58 rmse_std_err = 2.87
#> #8: mtry = 2 min_n = 20 rmse = 17.71 rmse_std_err = 2.98
#> #9: mtry = 1 min_n = 20 rmse = 18.36 rmse_std_err = 3.14
#>
#> ── Top 9 best configs for  v(1 3 4) (using 5-fold CV)
#> #1: mtry = 2 min_n = 20 rmse = 21.61 rmse_std_err = 4.52
#> #2: mtry = 1 min_n = 10 rmse = 22.00 rmse_std_err = 4.34
#> #3: mtry = 2 min_n = 10 rmse = 22.11 rmse_std_err = 4.33
#> #4: mtry = 1 min_n = 20 rmse = 22.17 rmse_std_err = 4.39
#> #5: mtry = 1 min_n = 5 rmse = 22.21 rmse_std_err = 4.42
#> #6: mtry = 3 min_n = 20 rmse = 22.22 rmse_std_err = 4.27
#> #7: mtry = 2 min_n = 5 rmse = 22.83 rmse_std_err = 4.21
#> #8: mtry = 3 min_n = 10 rmse = 22.93 rmse_std_err = 4.05
#> #9: mtry = 3 min_n = 5 rmse = 23.79 rmse_std_err = 3.87
#>
#> ── Top 9 best configs for  v(2 3 4) (using 5-fold CV)
#> #1: mtry = 3 min_n = 5 rmse = 18.23 rmse_std_err = 3.46
#> #2: mtry = 1 min_n = 5 rmse = 18.30 rmse_std_err = 3.44
#> #3: mtry = 3 min_n = 20 rmse = 18.31 rmse_std_err = 3.18
#> #4: mtry = 2 min_n = 5 rmse = 18.34 rmse_std_err = 3.54
#> #5: mtry = 3 min_n = 10 rmse = 18.41 rmse_std_err = 3.35
#> #6: mtry = 2 min_n = 10 rmse = 18.44 rmse_std_err = 3.44
#> #7: mtry = 2 min_n = 20 rmse = 18.48 rmse_std_err = 3.55
#> #8: mtry = 1 min_n = 10 rmse = 18.58 rmse_std_err = 3.54
#> #9: mtry = 1 min_n = 20 rmse = 19.29 rmse_std_err = 3.64
#> ✔ `shapr::explain()` finished in 38.5 seconds.
```

In this example, both tuned decision trees and the tuned random forest
achieve lower $`\operatorname{MSE}_v`$ scores than their counterparts
with default settings, but require more computation time. The vertical
line marks the $`\operatorname{MSE}_v`$ score of the `empirical` method.

``` r

plot_MSEv_scores(explanation_list, method_line = "MC_empirical")
#> ℹ Showing 10 of 20 observations.
```

![](figure_regression/dt-cv-plot-1.webp)

``` r

# Print the MSEv scores and the elapsed time (in seconds) for the different methods
print_MSEv_scores_and_time(explanation_list)
#>                      MSEv  Time
#> MC_empirical       188.54  3.69
#> sep_lm             715.79  0.73
#> sep_pcr            761.31  0.82
#> sep_splines        179.15  0.84
#> sep_recipe_example 680.72  1.25
#> sep_tree_stump     196.95  0.72
#> sep_tree_default   190.77  0.71
#> sep_tree_cv        180.18 19.05
#> sep_tree_cv_2      178.70 35.88
#> sep_rf             218.68  1.16
#> sep_rf_cv          189.75 38.47
```

#### Parallelization

The `future` package can train the separate regression models in
parallel. More specifically, we parallelize both the training step (when
we fit the models) and the prediction step (when we compute $`v(S)`$).
In the general usage, we also explain how to enable progress bars.

In the code chunk below, we consider four regression-based methods. The
first method uses `xgboost` models with default hyperparameter values,
while the remaining three use cross-validation to tune the number of
trees. The second and third methods specify the same potential
hyperparameter values, but we run the former sequentially while the
latter is run in parallel to speed up the computations. The fourth model
is run in parallel but also tunes the depth of the trees and not only
the number of trees.

A small side note: If we let `"vS_details" %in% verbose`, we can see
which `tree` value `shapr` chooses for each coalition. We would then see
that the values 25, 50, 100, and 500 are never chosen. Thus, we can
remove these values without influencing the result and instead do a
finer grid search among the lower values. We do this in the fourth
method.

``` r

# Regular xgboost with default parameters
explanation_list$sep_xgboost <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::boost_tree(engine = "xgboost", mode = "regression")
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:03:08 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b4e9ab577.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.9 seconds.

# Cross validate the number of trees
explanation_list$sep_xgboost_cv <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model =
    parsnip::boost_tree(trees = hardhat::tune(), engine = "xgboost", mode = "regression"),
  regression.tune_values = expand.grid(trees = c(10, 15, 25, 50, 100, 500)),
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:03:09 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b1839c36e.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 20.2 seconds.

# Cross validate the number of trees in parallel on two threads
future::plan(future::multisession, workers = 2)
explanation_list$sep_xgboost_cv_par <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model =
    parsnip::boost_tree(trees = hardhat::tune(), engine = "xgboost", mode = "regression"),
  regression.tune_values = expand.grid(trees = c(10, 15, 25, 50, 100, 500)),
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:03:30 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b6fcdcd05.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 12.8 seconds.

# Use a finer grid of low values for `trees` and also tune `tree_depth`
future::plan(future::multisession, workers = 4) # Change to 4 threads due to more complex CV
explanation_list$sep_xgboost_cv_2_par <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::boost_tree(
    trees = hardhat::tune(),
    tree_depth = hardhat::tune(),
    engine = "xgboost",
    mode = "regression"
  ),
  regression.tune_values = expand.grid(trees = c(8, 10, 12, 15), tree_depth = c(4, 6, 8)),
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:03:44 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b2d506134.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 13.1 seconds.
future::plan(future::sequential) # To return to non-parallel computation
```

Looking at the elapsed time, we see that the parallel version with two
workers is faster than the sequential version. Note that the elapsed
time of the parallel version is not reduced by a factor of two as the
creation of the parallel processes creates some additional overhead,
which is significant in this small example. However, parallelization
will yield considerable relative time improvements in more complex
situations. E.g., in settings with (more) training observations with
more features (i.e., more coalitions to compute) and situations with
more time-consuming cross-validation (i.e., more folds, hyperparameters
to tune, or hyperparameter values to consider). Furthermore, we see that
conducting the cross-validation has lowered the $`\operatorname{MSE}_v`$
criterion drastically. Finally, note that we obtain the same value
whether we run the cross-validation in parallel or sequentially.

``` r

# Print the MSEv scores and the elapsed time (in seconds) for the different methods
print_MSEv_scores_and_time(explanation_list)
#>                        MSEv  Time
#> MC_empirical         188.54  3.69
#> sep_lm               715.79  0.73
#> sep_pcr              761.31  0.82
#> sep_splines          179.15  0.84
#> sep_recipe_example   680.72  1.25
#> sep_tree_stump       196.95  0.72
#> sep_tree_default     190.77  0.71
#> sep_tree_cv          180.18 19.05
#> sep_tree_cv_2        178.70 35.88
#> sep_rf               218.68  1.16
#> sep_rf_cv            189.75 38.47
#> sep_xgboost          256.64  0.88
#> sep_xgboost_cv       228.70 20.23
#> sep_xgboost_cv_par   228.70 12.80
#> sep_xgboost_cv_2_par 221.63 13.10
```

## The surrogate regression method class

Since the `regression_separate` methods train a new regression model
$`g_S(\boldsymbol{x}_S)`$ for each coalition
$`S \subseteq \{1,2,\dots,M\}`$, a total of $`2^M-2`$ models have to be
trained, which can be time-consuming for slowly fitted models. The minus
two corresponds to the empty and grand coalitions.

The `regression_surrogate` method class builds on the ideas from the
`regression_separate` class, but instead of fitting a new regression
model for each coalition, we train a single regression model
$`g(\tilde{\boldsymbol{x}}_S)`$ for all coalitions
$`S \subseteq \{1,2,\dots,M\}`$ (except the empty and grand coalitions),
where $`\tilde{\boldsymbol{x}}_S`$ is an augmented version of
$`\boldsymbol{x}_S`$. See Section 3.6.1 in Olsen et al. (2024) for more
details and examples.

We can also apply all the examples above for the separate regression
method class to the surrogate regression method class.

### Code

We demonstrate the surrogate method class using several regression
models below. More specifically, we use linear regression, random forest
(with and without (some) cross-validation), and `xgboost` (with and
without (some) cross-validation).

``` r

# Compute the Shapley value explanations using a surrogate linear regression model
explanation_list$sur_lm <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_surrogate",
  regression.model = parsnip::linear_reg()
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:03:57 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_surrogate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b3d370f74.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.5 seconds.

# Using xgboost with default parameters as the surrogate model
explanation_list$sur_xgboost <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_surrogate",
  regression.model = parsnip::boost_tree(engine = "xgboost", mode = "regression")
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:03:58 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_surrogate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b6da9e719.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.6 seconds.

# Using xgboost with parameters tuned by cross-validation as the surrogate model
explanation_list$sur_xgboost_cv <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_surrogate",
  regression.model = parsnip::boost_tree(
    trees = hardhat::tune(),
    tree_depth = hardhat::tune(),
    engine = "xgboost",
    mode = "regression"
  ),
  regression.tune_values = expand.grid(trees = c(5, 15, 25), tree_depth = c(2, 6, 10)),
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:03:59 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_surrogate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b7602024a.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 2.8 seconds.

# Using random forest with default parameters as the surrogate model
explanation_list$sur_rf <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_surrogate",
  regression.model = parsnip::rand_forest(engine = "ranger", mode = "regression")
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:04:01 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_surrogate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b7e887d7c.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.9 seconds.

# Using random forest with parameters tuned by cross-validation as the surrogate
# model
explanation_list$sur_rf_cv <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_surrogate",
  regression.model = parsnip::rand_forest(
    mtry = hardhat::tune(), trees = hardhat::tune(), engine = "ranger", mode = "regression"
  ),
  regression.tune_values = dials::grid_regular(
    dials::mtry(c(1, ncol(x_explain))),
    dials::trees(c(50, 750)),
    levels = 6
  ),
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:04:02 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_surrogate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447be65a3fa.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 30.6 seconds.
```

#### Parallelization

The code chunk below demonstrates how to run the surrogate regression
method class in parallel using the `future` package. The setup procedure
is identical to the one we specified for [separate regression method
class](#separate_parallelization). The training step of the surrogate
regression model can be run in parallel if we tune some of its
hyperparameters. We parallelize the cross-validation procedure in the
training step; hence, we apply no parallelization in the training step
of a surrogate model with specified hyperparameters. Furthermore, we
parallelize the prediction step (when we compute $`v(S)`$) in the same
way as for the separate regression method class. Note that
parallelization will introduce some overhead, which can cause it to be
slower than running the code sequentially for smaller problems.

``` r

# Cross validate the number of trees in parallel on four threads
future::plan(future::multisession, workers = 4)
explanation_list$sur_rf_cv_par <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_surrogate",
  regression.model = parsnip::rand_forest(
    mtry = hardhat::tune(), trees = hardhat::tune(), engine = "ranger", mode = "regression"
  ),
  regression.tune_values = dials::grid_regular(
    dials::mtry(c(1, ncol(x_explain))),
    dials::trees(c(50, 750)),
    levels = 6
  ),
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:04:33 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_surrogate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b110eceb3.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 16.5 seconds.
future::plan(future::sequential) # To return to non-parallel computation

# Check that we get identical Shapley value explanations
all.equal(
  explanation_list$sur_rf_cv$shapley_values_est,
  explanation_list$sur_rf_cv_par$shapley_values_est
)
#> [1] TRUE
```

The surrogate random forest methods achieve slightly lower
$`\operatorname{MSE}_v`$ scores than the `empirical` approach and the
best separate regression method, whereas the other surrogate methods
perform worse. Parallelization reduces the elapsed time for the
cross-validated random forest without affecting the estimated Shapley
values.

``` r

# Print the MSEv scores and the elapsed time (in seconds) for the different methods
print_MSEv_scores_and_time(explanation_list)
#>                        MSEv  Time
#> MC_empirical         188.54  3.69
#> sep_lm               715.79  0.73
#> sep_pcr              761.31  0.82
#> sep_splines          179.15  0.84
#> sep_recipe_example   680.72  1.25
#> sep_tree_stump       196.95  0.72
#> sep_tree_default     190.77  0.71
#> sep_tree_cv          180.18 19.05
#> sep_tree_cv_2        178.70 35.88
#> sep_rf               218.68  1.16
#> sep_rf_cv            189.75 38.47
#> sep_xgboost          256.64  0.88
#> sep_xgboost_cv       228.70 20.23
#> sep_xgboost_cv_par   228.70 12.80
#> sep_xgboost_cv_2_par 221.63 13.10
#> sur_lm               615.22  0.54
#> sur_xgboost          282.86  0.55
#> sur_xgboost_cv       232.34  2.78
#> sur_rf               176.26  0.87
#> sur_rf_cv            177.16 30.65
#> sur_rf_cv_par        177.16 16.46

# Compare the MSEv criterion of the different explanation methods.
# Include vertical line corresponding to the MSEv of the empirical method.
plot_MSEv_scores(explanation_list, method_line = "MC_empirical")
#> ℹ Showing 10 of 20 observations.
```

![](figure_regression/surrogate-plot-1.webp)

## Add new regression methods

Even though the `tidymodels` framework contains many
[models](https://www.tidymodels.org/find/parsnip/), we might want to add
additional methods. In the following section, we demonstrate how to add
the projection pursuit regression (PPR) model as a new method that can
be used by `shapr` to compute the Shapley value explanations, both as a
separate and surrogate method.

We use the [`ppr()`](https://rdrr.io/r/stats/ppr.html) implementation in
the `stats` package to fit the PPR model. The model has several
hyperparameters that can be tuned, but the main hyperparameter is the
number of terms `nterms`. The following is based on the [`tidymodels`
guide](https://www.tidymodels.org/learn/develop/models/) on adding new
regression models. We refer to that guide for more details and
explanations of the code below.

``` r

# Step 1: register the model, modes, and arguments
parsnip::set_new_model(model = "ppr_reg")
parsnip::set_model_mode(model = "ppr_reg", mode = "regression")
parsnip::set_model_engine(model = "ppr_reg", mode = "regression", eng = "ppr")
parsnip::set_dependency("ppr_reg", eng = "ppr", pkg = "stats")

# If your function has several parameters, then we add one of these functions for
# each parameter
parsnip::set_model_arg(
  model = "ppr_reg",
  eng = "ppr",
  original = "nterms", # The original parameter name used in stats::ppr
  parsnip = "num_terms", # Change parameter name to match tidymodels' name convention
  func = list(pkg = "dials", fun = "num_terms"), # list(pkg = "stats", fun = "ppr"),
  has_submodel = FALSE
)

# Step 2: create the model function
ppr_reg <- function(mode = "regression", engine = "ppr", num_terms = NULL) {
  # Check for correct mode
  if (mode != "regression") rlang::abort("`mode` should be 'regression'")

  # Check for correct engine
  if (engine != "ppr") rlang::abort("`engine` should be 'ppr'")

  # Capture the arguments in quosures
  args <- list(num_terms = rlang::enquo(num_terms))

  # Save some empty slots for future parts of the specification
  parsnip::new_model_spec(
    "ppr_reg",
    args = args,
    eng_args = NULL,
    mode = mode,
    method = NULL,
    engine = engine
  )
}

# Step 3: add a fit module
parsnip::set_fit(
  model = "ppr_reg",
  eng = "ppr",
  mode = "regression",
  value = list(
    interface = "formula",
    protect = c("formula", "data", "weights"),
    func = c(pkg = "stats", fun = "ppr"),
    defaults = list()
  )
)

parsnip::set_encoding(
  model = "ppr_reg",
  eng = "ppr",
  mode = "regression",
  options = list(
    predictor_indicators = "traditional",
    compute_intercept = TRUE,
    remove_intercept = TRUE,
    allow_sparse_x = FALSE
  )
)

# Step 4: add modules for prediction
parsnip::set_pred(
  model = "ppr_reg",
  eng = "ppr",
  mode = "regression",
  type = "numeric",
  value = list(
    pre = NULL,
    post = NULL,
    func = c(fun = "predict"),
    args = list(
      object = quote(object$fit),
      newdata = quote(new_data),
      type = "numeric"
    )
  )
)

# Step 5: add tuning function (used by tune::tune_grid())
tunable.ppr_reg <- function(x, ...) {
  tibble::tibble(
    name = c("num_terms"),
    call_info = list(list(pkg = NULL, fun = "num_terms")),
    source = "model_spec",
    component = "ppr_reg",
    component_id = "main"
  )
}

# Step 6: add updating function (used by tune::finalize_workflow())
update.ppr_reg <- function(object, parameters = NULL, num_terms = NULL, ...) {
  rlang::check_installed("parsnip")
  eng_args <- parsnip::update_engine_parameters(object$eng_args, fresh = TRUE, ...)
  args <- list(num_terms = rlang::enquo(num_terms))
  args <- parsnip::update_main_parameters(args, parameters)
  parsnip::new_model_spec(
    "ppr_reg",
    args = args,
    eng_args = eng_args,
    mode = object$mode,
    method = NULL,
    engine = object$engine
  )
}
```

We can now use the PPR model to compute the Shapley value explanations.
We can use it as a separate and surrogate regression method, and we can
either set the number of terms `num_terms` to a specific value or use
cross-validation to tune the hyperparameter. We do all four combinations
below.

``` r

# PPR separate with specified number of terms
explanation_list$sep_ppr <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model = ppr_reg(num_terms = 2)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:04:50 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b8aac282.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.7 seconds.

# PPR separate with cross-validated number of terms
explanation_list$sep_ppr_cv <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model = ppr_reg(num_terms = hardhat::tune()),
  regression.tune_values = dials::grid_regular(dials::num_terms(c(1, 4)), levels = 3),
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:04:51 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b2f199d35.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 15.8 seconds.

# PPR surrogate with specified number of terms
explanation_list$sur_ppr <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_surrogate",
  regression.model = ppr_reg(num_terms = 3)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:05:07 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_surrogate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b27a0a1ba.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.5 seconds.

# PPR surrogate with cross-validated number of terms
explanation_list$sur_ppr_cv <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_surrogate",
  regression.model = ppr_reg(num_terms = hardhat::tune()),
  regression.tune_values = dials::grid_regular(dials::num_terms(c(1, 8)), levels = 4),
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:05:08 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_surrogate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b78788f87.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 2.1 seconds.
```

We can then compare the $`\operatorname{MSE}_v`$ and some of the Shapley
value explanations. We see that conducting cross-validation improves the
evaluation criterion, but also increase the running time.

``` r

# Print the MSEv scores and the elapsed time (in seconds) for the different methods
print_MSEv_scores_and_time(explanation_list)
#>                        MSEv  Time
#> MC_empirical         188.54  3.69
#> sep_lm               715.79  0.73
#> sep_pcr              761.31  0.82
#> sep_splines          179.15  0.84
#> sep_recipe_example   680.72  1.25
#> sep_tree_stump       196.95  0.72
#> sep_tree_default     190.77  0.71
#> sep_tree_cv          180.18 19.05
#> sep_tree_cv_2        178.70 35.88
#> sep_rf               218.68  1.16
#> sep_rf_cv            189.75 38.47
#> sep_xgboost          256.64  0.88
#> sep_xgboost_cv       228.70 20.23
#> sep_xgboost_cv_par   228.70 12.80
#> sep_xgboost_cv_2_par 221.63 13.10
#> sur_lm               615.22  0.54
#> sur_xgboost          282.86  0.55
#> sur_xgboost_cv       232.34  2.78
#> sur_rf               176.26  0.87
#> sur_rf_cv            177.16 30.65
#> sur_rf_cv_par        177.16 16.46
#> sep_ppr              316.06  0.67
#> sep_ppr_cv           274.25 15.83
#> sur_ppr              429.73  0.51
#> sur_ppr_cv           429.73  2.14

# Compare the MSEv criterion of the different explanation methods
plot_MSEv_scores(explanation_list, method_line = "MC_empirical")
#> ℹ Showing 10 of 20 observations.
```

![](figure_regression/ppr-plot-1.webp)

## Summary figures

In this section, we compute the Shapley value explanations for the Monte
Carlo-based methods in the `shapr` package and compare the results with
all the regression-based methods above. The purpose of this vignette is
to demonstrate the rich possibilities that the regression paradigm and
the `tidymodels` framework adds to the `shapr` package.

In the code chunk below, we compute the Shapley value explanations using
the different Monte Carlo-based methods.

``` r

explanation_list_MC <- list()

# Compute the Shapley value explanations using the independence method
explanation_list_MC$MC_independence <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  approach = "independence",
  phi0 = p0,
  seed = 1
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:05:10 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Monte Carlo integration
#> • Approach: independence
#> • Procedure: Non-iterative
#> • Number of Monte Carlo integration samples: 1000
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b658bb929.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.7 seconds.

# Copy the Shapley value explanations for the empirical method
explanation_list_MC$MC_empirical <- explanation_list$MC_empirical

# Compute the Shapley value explanations using the gaussian method
explanation_list_MC$MC_gaussian <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  approach = "gaussian",
  phi0 = p0,
  seed = 1
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:05:11 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Monte Carlo integration
#> • Approach: gaussian
#> • Procedure: Non-iterative
#> • Number of Monte Carlo integration samples: 1000
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b4dc19737.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.5 seconds.

# Compute the Shapley value explanations using the copula method
explanation_list_MC$MC_copula <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  approach = "copula",
  phi0 = p0,
  seed = 1
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:05:11 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Monte Carlo integration
#> • Approach: copula
#> • Procedure: Non-iterative
#> • Number of Monte Carlo integration samples: 1000
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b7ba562e9.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.5 seconds.

# Compute the Shapley value explanations using the ctree method
explanation_list_MC$MC_ctree <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  approach = "ctree",
  phi0 = p0,
  seed = 1
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:05:12 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Monte Carlo integration
#> • Approach: ctree
#> • Procedure: Non-iterative
#> • Number of Monte Carlo integration samples: 1000
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b78d6eea6.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 2 seconds.

# Compute the Shapley value explanations using the vaeac method
explanation_list_MC$MC_vaeac <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  approach = "vaeac",
  phi0 = p0,
  seed = 1,
  vaeac.epochs = 10
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:05:14 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Monte Carlo integration
#> • Approach: vaeac
#> • Procedure: Non-iterative
#> • Number of Monte Carlo integration samples: 1000
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b39fdb05c.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 1 minute, 59.6 seconds.

# Combine the two explanations lists
explanation_list$MC_empirical <- NULL
explanation_list <- c(explanation_list_MC, explanation_list)
```

We then compare the regression and Monte Carlo-based methods by plotting
the $`\operatorname{MSE}_v`$ evaluation criterion. We continue with
include a vertical line corresponding to the $`\operatorname{MSE}_v`$ of
the `MC_empirical` method to make the comparison easier.

``` r

# Print the MSEv scores and the elapsed time (in seconds) for the different methods
print_MSEv_scores_and_time(explanation_list)
#>                        MSEv   Time
#> MC_independence      233.48   0.74
#> MC_empirical         188.54   3.69
#> MC_gaussian          214.11   0.54
#> MC_copula            214.78   0.54
#> MC_ctree             200.08   1.96
#> MC_vaeac             192.98 119.62
#> sep_lm               715.79   0.73
#> sep_pcr              761.31   0.82
#> sep_splines          179.15   0.84
#> sep_recipe_example   680.72   1.25
#> sep_tree_stump       196.95   0.72
#> sep_tree_default     190.77   0.71
#> sep_tree_cv          180.18  19.05
#> sep_tree_cv_2        178.70  35.88
#> sep_rf               218.68   1.16
#> sep_rf_cv            189.75  38.47
#> sep_xgboost          256.64   0.88
#> sep_xgboost_cv       228.70  20.23
#> sep_xgboost_cv_par   228.70  12.80
#> sep_xgboost_cv_2_par 221.63  13.10
#> sur_lm               615.22   0.54
#> sur_xgboost          282.86   0.55
#> sur_xgboost_cv       232.34   2.78
#> sur_rf               176.26   0.87
#> sur_rf_cv            177.16  30.65
#> sur_rf_cv_par        177.16  16.46
#> sep_ppr              316.06   0.67
#> sep_ppr_cv           274.25  15.83
#> sur_ppr              429.73   0.51
#> sur_ppr_cv           429.73   2.14

# Compare the MSEv criterion of the different explanation methods
# Include vertical line corresponding to the MSEv of the MC_empirical method
plot_MSEv_scores(explanation_list, method_line = "MC_empirical")
#> ℹ Showing 10 of 20 observations.
```

![](figure_regression/MSEv-sum-1.webp)

In this example, the surrogate random forest methods achieve the lowest
$`\operatorname{MSE}_v`$ scores, closely followed by separate regression
using tuned decision trees or natural splines. The `empirical` approach
performs best among the Monte Carlo-based methods. However, the
differences between the best-performing methods are small relative to
the uncertainty in the estimated $`\operatorname{MSE}_v`$ scores.

We can also order the methods to more easily look at the order of the
methods according to the $`\operatorname{MSE}_v`$ criterion.

``` r

order <- get_k_best_methods(explanation_list, k = length(explanation_list))
plot_MSEv_scores(explanation_list[order], method_line = "MC_empirical")
#> ℹ Showing 10 of 20 observations.
```

![](figure_regression/MSEv-sum-2-1.webp)

We can also examine the different Shapley value explanations for the
first six explicands (two at a time), and we still sort the methods from
best to worst. Most methods agree in the general directions, especially
for the most important features (the features with the largest absolute
Shapley values), but there are some differences for the less important
features. These tendencies/discrepancies are often more visible for the
methods with poor/larger $`\operatorname{MSE}_v`$ values.

``` r

plot_SV_several_approaches(explanation_list[order], index_explicands = c(1, 2), facet_ncol = 1)
```

![](figure_regression/SV-sum-1.webp)

``` r

plot_SV_several_approaches(explanation_list[order], index_explicands = c(3, 4), facet_ncol = 1)
```

![](figure_regression/SV-sum-2.webp)

``` r

plot_SV_several_approaches(explanation_list[order], index_explicands = c(5, 6), facet_ncol = 1)
```

![](figure_regression/SV-sum-3.webp)

Here, we focus on the five best methods (and `MC_empirical`) to make it
easier to analyze the individual Shapley value explanations, and we see
a quite strong agreement between the different methods.

``` r

# Extract the 5 best methods (and empirical)
best_methods <- get_k_best_methods(explanation_list, k = 5)
if (!"MC_empirical" %in% best_methods) best_methods <- c(best_methods, "MC_empirical")
plot_SV_several_approaches(explanation_list[best_methods], index_explicands = 1:4)
```

![](figure_regression/SV-sum-2-1.webp)

## Mixed data

In this section, we replicate and extend the mixed data example from the
general usage by demonstrating the separate and surrogate regression
methods. Of the Monte Carlo-based methods, only the `independence` (not
recommended), `ctree`, and `vaeac` methods support mixed data. We can
divide the regression models into two groups based on whether the model
can handle categorical features by default or if we need to apply
pre-processing of the categorical features. By pre-processing, we mean
that we need to convert the categorical features into numerical values
using, for example, dummy features. We demonstrate this below using the
`regression.recipe_func` function.

### Mixed data: setup

First, we copy the setup from the general usage.

``` r

# Convert the month variable to a factor
data_cat <- copy(data)[, Month_factor := as.factor(Month)]

data_train_cat <- data_cat[-ind_x_explain, ]
data_explain_cat <- data_cat[ind_x_explain, ]

x_var_cat <- c("Solar.R", "Wind", "Temp", "Month_factor")

x_train_cat <- data_train_cat[, ..x_var_cat]
x_explain_cat <- data_explain_cat[, ..x_var_cat]

p0_cat <- mean(y_train)

# Fitting an lm model here as xgboost does not handle categorical features directly
formula <- as.formula(paste0(y_var, " ~ ", paste0(x_var_cat, collapse = " + ")))
model_cat <- lm(formula, data_train_cat)

# We could also consider other models such as random forest which supports mixed data
# model_cat <- ranger(formula, data_train_cat)

# List to store the explanations for this mixed data setup
explanation_list_mixed <- list()
```

### Mixed data: Monte Carlo-based methods

Second, we compute the explanations using the Monte Carlo-based methods.

``` r

explanation_list_mixed$MC_independence <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "independence"
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:07:16 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Monte Carlo integration
#> • Approach: independence
#> • Procedure: Non-iterative
#> • Number of Monte Carlo integration samples: 1000
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b50444be0.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.8 seconds.

explanation_list_mixed$MC_ctree <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "ctree"
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:07:17 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Monte Carlo integration
#> • Approach: ctree
#> • Procedure: Non-iterative
#> • Number of Monte Carlo integration samples: 1000
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b4e9e6a0d.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 1.8 second.

explanation_list_mixed$MC_vaeac <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "vaeac"
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:07:19 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Monte Carlo integration
#> • Approach: vaeac
#> • Procedure: Non-iterative
#> • Number of Monte Carlo integration samples: 1000
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b7de5e9b8.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 3 minutes, 9.8 seconds.
```

### Mixed data: separate regression methods

Third, we compute the Shapley value explanations using separate
regression methods. We use many of the same regression models as we did
above for the continuous data examples.

``` r

# Standard linear regression
explanation_list_mixed$sep_lm <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::linear_reg()
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:10:29 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b2cff86ee.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.7 seconds.

# Linear regression where we have added splines to the numerical features
explanation_list_mixed$sep_splines <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::linear_reg(),
  regression.recipe_func = function(regression_recipe) {
    return(step_ns(regression_recipe, all_numeric_predictors(), deg_free = 2))
  }
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:10:30 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b597ddc4a.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.9 seconds.

# Decision tree with default parameters
explanation_list_mixed$sep_tree <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::decision_tree(engine = "rpart", mode = "regression")
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:10:30 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b4fc1bc16.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.8 seconds.

# Use trees with cross-validation on the depth and cost complexity. Manually set the
# values.
explanation_list_mixed$sep_tree_cv <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::decision_tree(
    tree_depth = hardhat::tune(),
    cost_complexity = hardhat::tune(),
    engine = "rpart",
    mode = "regression"
  ),
  regression.tune_values =
    expand.grid(tree_depth = c(1, 3, 5), cost_complexity = c(0.001, 0.01, 0.1)),
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:10:31 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b31154a6d.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 38.3 seconds.

# Random forest with default hyperparameters. Do NOT need to use dummy features.
explanation_list_mixed$sep_rf <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::rand_forest(engine = "ranger", mode = "regression")
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:11:09 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b11b9343f.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 1.2 second.

# Random forest with cross-validated hyperparameters.
explanation_list_mixed$sep_rf_cv <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::rand_forest(
    mtry = hardhat::tune(), trees = hardhat::tune(), engine = "ranger", mode = "regression"
  ),
  regression.tune_values =
    function(x) {
      dials::grid_regular(dials::mtry(c(1, ncol(x))), dials::trees(c(50, 750)), levels = 4)
    },
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:11:11 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b4878cdad.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 49.2 seconds.

# XGBoost with default hyperparameters, but we have to dummy encode the factors
explanation_list_mixed$sep_xgboost <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::boost_tree(engine = "xgboost", mode = "regression"),
  regression.recipe_func = function(regression_recipe) {
    return(step_dummy(regression_recipe, all_factor_predictors()))
  }
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:12:00 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b748c0f5.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 1.1 second.

# XGBoost with cross-validated hyperparameters and we dummy encode the factors
explanation_list_mixed$sep_xgboost_cv <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::boost_tree(
    trees = hardhat::tune(),
    tree_depth = hardhat::tune(),
    engine = "xgboost",
    mode = "regression"
  ),
  regression.recipe_func = function(regression_recipe) {
    return(step_dummy(regression_recipe, all_factor_predictors()))
  },
  regression.tune_values = expand.grid(trees = c(5, 15, 25), tree_depth = c(2, 6, 10)),
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:12:01 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b7744ed68.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 30.4 seconds.
```

### Mixed data: surrogate regression methods

Fourth, we compute the Shapley value explanations using surrogate
regression methods. We use the same regression models as we did above
for separate regression method class.

``` r

# Standard linear regression
explanation_list_mixed$sur_lm <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "regression_surrogate",
  regression.model = parsnip::linear_reg()
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:12:32 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Regression
#> • Approach: regression_surrogate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b701bdc0f.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.6 seconds.

# Linear regression where we have added splines to the numerical features
# NOTE that we remove the augmented mask variables to avoid a rank-deficient fit
explanation_list_mixed$sur_splines <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "regression_surrogate",
  regression.model = parsnip::linear_reg(),
  regression.recipe_func = function(recipe) {
    return(step_ns(recipe, all_numeric_predictors(), -starts_with("mask_"), deg_free = 2))
  }
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:12:32 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Regression
#> • Approach: regression_surrogate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b50381540.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.7 seconds.

# Decision tree with default parameters
explanation_list_mixed$sur_tree <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "regression_surrogate",
  regression.model = parsnip::decision_tree(engine = "rpart", mode = "regression")
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:12:33 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Regression
#> • Approach: regression_surrogate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b3bca963b.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.6 seconds.

# Use trees with cross-validation on the depth and cost complexity. Manually set the
# values.
explanation_list_mixed$sur_tree_cv <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "regression_surrogate",
  regression.model = parsnip::decision_tree(
    tree_depth = hardhat::tune(),
    cost_complexity = hardhat::tune(),
    engine = "rpart",
    mode = "regression"
  ),
  regression.tune_values =
    expand.grid(tree_depth = c(1, 3, 5), cost_complexity = c(0.001, 0.01, 0.1)),
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:12:33 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Regression
#> • Approach: regression_surrogate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b569cb1ce.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 3.4 seconds.

# Random forest with default hyperparameters. Do NOT need to use dummy features.
explanation_list_mixed$sur_rf <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "regression_surrogate",
  regression.model = parsnip::rand_forest(engine = "ranger", mode = "regression")
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:12:37 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Regression
#> • Approach: regression_surrogate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b37c7e6.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.9 seconds.

# Random forest with cross-validated hyperparameters.
explanation_list_mixed$sur_rf_cv <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "regression_surrogate",
  regression.model = parsnip::rand_forest(
    mtry = hardhat::tune(), trees = hardhat::tune(), engine = "ranger", mode = "regression"
  ),
  regression.tune_values = expand.grid(mtry = c(1, 2, 4), trees = c(50, 250, 500, 750)),
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:12:38 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Regression
#> • Approach: regression_surrogate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b732f8615.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 15.1 seconds.

# XGBoost with default hyperparameters, but we have to dummy encode the factors
explanation_list_mixed$sur_xgboost <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "regression_surrogate",
  regression.model = parsnip::boost_tree(engine = "xgboost", mode = "regression"),
  regression.recipe_func = function(regression_recipe) {
    return(step_dummy(regression_recipe, all_factor_predictors()))
  }
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:12:53 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Regression
#> • Approach: regression_surrogate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b4b832b88.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.8 seconds.

# XGBoost with cross-validated hyperparameters and we dummy encode the factors
explanation_list_mixed$sur_xgboost_cv <- explain(
  model = model_cat,
  x_explain = x_explain_cat,
  x_train = x_train_cat,
  phi0 = p0_cat,
  seed = 1,
  approach = "regression_surrogate",
  regression.model = parsnip::boost_tree(
    trees = hardhat::tune(),
    tree_depth = hardhat::tune(),
    engine = "xgboost",
    mode = "regression"
  ),
  regression.recipe_func = function(regression_recipe) {
    return(step_dummy(regression_recipe, all_factor_predictors()))
  },
  regression.tune_values = expand.grid(trees = c(5, 15, 25), tree_depth = c(2, 6, 10)),
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:12:54 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <lm>
#> • v(S) estimation class: Regression
#> • Approach: regression_surrogate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b756b90e4.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 3.2 seconds.
```

### Mixed data: summary

Fifth, and finally, we compare the results. The surrogate random forest
model performs well and outperforms the cross-validated version, but
note the wide confidence interval. We see that several of the
regression-based methods outperform the Monte Carlo-based methods. More
specifically, three separate regression methods and three surrogate
regression methods.

``` r

# Print the MSEv scores and the elapsed time (in seconds) for the different methods
print_MSEv_scores_and_time(explanation_list_mixed)
#>                   MSEv   Time
#> MC_independence 641.82   0.80
#> MC_ctree        555.58   1.85
#> MC_vaeac        623.53 189.76
#> sep_lm          550.06   0.69
#> sep_splines     541.36   0.89
#> sep_tree        753.84   0.77
#> sep_tree_cv     756.27  38.27
#> sep_rf          523.61   1.24
#> sep_rf_cv       596.09  49.18
#> sep_xgboost     760.08   1.12
#> sep_xgboost_cv  615.92  30.39
#> sur_lm          610.61   0.58
#> sur_splines     596.86   0.70
#> sur_tree        677.04   0.65
#> sur_tree_cv     789.37   3.39
#> sur_rf          406.09   0.95
#> sur_rf_cv       524.53  15.09
#> sur_xgboost     809.53   0.80
#> sur_xgboost_cv  518.44   3.20

# Compare the MSEv criterion of the different explanation methods
# Include vertical line corresponding to the MSEv of the empirical method.
plot_MSEv_scores(explanation_list_mixed, method_line = "MC_ctree")
#> ℹ Showing 10 of 20 observations.
```

![](figure_regression/mixed-plot-1.webp)

The best-performing methods are the surrogate random forest and XGBoost
with cross-validation methods. The Monte Carlo-based methods perform
worse, with `ctree` being the best, with a seventh-place overall
ranking.

We can also order the methods to more easily look at the order of the
methods according to the $`\operatorname{MSE}_v`$ criterion.

``` r

order <- get_k_best_methods(explanation_list_mixed, k = length(explanation_list_mixed))
plot_MSEv_scores(explanation_list_mixed[order], method_line = "MC_ctree")
#> ℹ Showing 10 of 20 observations.
```

![](figure_regression/mixed-plot-2-1.webp)

We also look at some of the Shapley value explanations and see that many
methods produce similar explanations.

``` r

plot_SV_several_approaches(explanation_list_mixed[order], index_explicands = c(1, 2), facet_ncol = 1)
```

![](figure_regression/mixed-plot-3-1.webp)

We can also focus on the Shapley value explanations for the best five
methods according to the $`\operatorname{MSE}_v`$ criterion. We also
include the `ctree` method, the best-performing Monte Carlo-based
method.

``` r

best_methods <- get_k_best_methods(explanation_list_mixed, k = 5)
if (!"MC_ctree" %in% best_methods) best_methods <- c(best_methods, "MC_ctree")
plot_SV_several_approaches(explanation_list_mixed[best_methods], index_explicands = 1:4)
```

![](figure_regression/mixed-plot-4-1.webp)

## Regression arguments as strings

In this section, we demonstrate that the `regression.model`,
`regression.tune_values`, and `regression.recipe_func` parameters can be
provided as strings. This is a property which is convenient when the
[`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
function is called from Python through the associated `pyshapr` Python
library. That is, the user only has to specify strings containing R code
instead of having to deal with creating the R objects in Python. In the
code chunk below, we see that we obtain identical
$`\operatorname{MSE}_v`$ scores for the string and non-string versions.

``` r

explanation_list_str <- list()
explanation_list_str$sep_lm <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model = "parsnip::linear_reg()"
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:12:58 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b57c7047f.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.6 seconds.

explanation_list_str$sep_pcr <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model = "parsnip::linear_reg()",
  regression.recipe_func = "function(regression_recipe) {
    return(recipes::step_pca(regression_recipe, recipes::all_numeric_predictors(), num_comp = 2))
  }"
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:12:59 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b610a6df0.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.8 seconds.

explanation_list_str$sep_splines <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model = parsnip::linear_reg(),
  regression.recipe_func = "function(regression_recipe) {
    return(recipes::step_ns(regression_recipe, recipes::all_numeric_predictors(), deg_free = 2))
  }"
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:13:00 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b3425f02f.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 0.9 seconds.

explanation_list_str$sep_tree_cv <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model = "parsnip::decision_tree(
    min_n = hardhat::tune(), engine = 'rpart', mode = 'regression'
  )",
  regression.tune_values = "dials::grid_regular(dials::min_n(c(5, 20)), levels = 4)",
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:13:01 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b4c68b6d.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 19.4 seconds.

# Using random forest with parameters tuned by cross-validation
explanation_list_str$sep_rf_cv <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_separate",
  regression.model = "parsnip::rand_forest(
    mtry = hardhat::tune(), min_n = hardhat::tune(), engine = 'ranger', mode = 'regression'
  )",
  regression.tune_values =
    "function(x) {
      expand.grid(mtry = seq_len(ncol(x)), min_n = c(5, 10, 20))
    }",
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:13:20 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_separate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b3a884a3a.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 38.8 seconds.

# Using random forest with parameters tuned by cross-validation as the surrogate
# model
explanation_list_str$sur_rf_cv <- explain(
  model = model,
  x_explain = x_explain,
  x_train = x_train,
  phi0 = p0,
  seed = 1,
  approach = "regression_surrogate",
  regression.model = "parsnip::rand_forest(
    mtry = hardhat::tune(), trees = hardhat::tune(), engine = 'ranger', mode = 'regression'
  )",
  regression.tune_values = "dials::grid_regular(
    dials::mtry(c(1, ncol(x_explain))),
    dials::trees(c(50, 750)),
    levels = 6
  )",
  regression.vfold_cv_para = list(v = 5)
)
#>
#> ── Starting `shapr::explain()` at 2026-12-20 10:13:59 ───────────────────────────────
#> ℹ `max_n_coalitions` is `NULL` or larger than `2^n_features = 16`, and is therefore
#>   set to `2^n_features = 16`.
#>
#> ── Explanation overview ──
#>
#> • Model class: <xgboost>
#> • v(S) estimation class: Regression
#> • Approach: regression_surrogate
#> • Procedure: Non-iterative
#> • Number of feature-wise Shapley values: 4
#> • Number of observations to explain: 20
#> • Computations (temporary) saved at: '/tmp/RtmpSpGkx2/shapr_obj_13447b3e7ac45.rds'
#>
#> ── Main computation started ──
#>
#> ℹ Using 16 of 16 coalitions.
#> ℹ Coalitions split into 10 batches (mean 1.6 per batch).
#> ✔ `shapr::explain()` finished in 30.6 seconds.

# See that the evaluation scores match the non-string versions.
print_MSEv_scores_and_time(explanation_list_str)
#>               MSEv  Time
#> sep_lm      715.79  0.64
#> sep_pcr     761.31  0.84
#> sep_splines 179.15  0.87
#> sep_tree_cv 180.18 19.42
#> sep_rf_cv   189.75 38.83
#> sur_rf_cv   177.16 30.62
print_MSEv_scores_and_time(explanation_list[names(explanation_list_str)])
#>               MSEv  Time
#> sep_lm      715.79  0.73
#> sep_pcr     761.31  0.82
#> sep_splines 179.15  0.84
#> sep_tree_cv 180.18 19.05
#> sep_rf_cv   189.75 38.47
#> sur_rf_cv   177.16 30.65
```

## Summary

This vignette demonstrates the rich possibilities that the regression
paradigm and the `tidymodels` framework add to the `shapr` package. We
have seen that regression-based methods are on par with or outperform
the Monte Carlo-based methods regarding the $`\operatorname{MSE}_v`$
evaluation criterion. Furthermore, we have seen that the
regression-based methods are relatively computationally fast and that
parallelization can be used to speed up the computations.

## References

Kuhn, Max, and Hadley Wickham. 2020. *Tidymodels: A Collection of
Packages for Modeling and Machine Learning Using Tidyverse Principles.*
<https://www.tidymodels.org/>.

Olsen, Lars Henry Berge, Ingrid Kristine Glad, Martin Jullum, and
Kjersti Aas. 2024. “A Comparative Study of Methods for Estimating
Model-Agnostic Shapley Value Explanations.” *Data Mining and Knowledge
Discovery*, 1–48.
