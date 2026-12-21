# Changelog

## shapr 1.1.0.9001

#### New features

- Support group-wise bar and waterfall plots for mixed data, and
  uncolored beeswarm plots via `beeswarm_color_by_feature = FALSE`. Use
  group-aware labels, correct group counts and ties in top-k plots, and
  optionally label means for all-numeric groups. Groups without means
  are shown by name, drawn grey in feature-colored beeswarm plots, and
  skipped in scatter plots. Beeswarm plots now error with a pointer to
  `col` when a color is passed through `...`. (branch:
  martin/group-plotting-geneshap)

#### Bug fixes

- Features named like internal objects of shapr (e.g. `model`, `S` or
  `n_MC_samples`) no longer cause errors or wrong Shapley values.
  Feature names that are used for internal columns (`id`,
  `id_coalition`, `w` and a few approach-specific ones) now give an
  informative error.
  ([\#550](https://github.com/NorskRegnesentral/shapr/pull/550))
- `prev_shapr_object` now reuses the saved estimation settings instead
  of silently mixing estimates from different settings. Basic verbosity
  gives a reminder that corresponding arguments are ignored.
  Continuation requires a matching data fingerprint, so older objects
  and files without one must be recomputed. Non-iterative continuation
  now goes up to `max_n_coalitions` and respects `compute_sd`. Iterative
  continuation uses the current iteration factors and requires standard
  deviations from the last sampled iteration. Continuation is not
  supported for `regression_surrogate`, `vaeac` or asymmetric
  explanations with multiple causal-ordering components.
  ([\#548](https://github.com/NorskRegnesentral/shapr/pull/548))
- Corrected asymmetric Shapley and SAGE values when the causal ordering
  has more than one component. They now use the exact
  marginal-contribution weights, which require all valid coalitions, so
  coalition sampling and iterative estimation are no longer supported
  for them. Setting them up is also faster when a component has many
  features.
  ([\#546](https://github.com/NorskRegnesentral/shapr/pull/546))
- [`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md)
  now uses the `phi0` of the right horizon. With `phi0` differing
  between the horizons and more than one observation to explain, the
  observations got each other’s `phi0`, which made the Shapley values
  wrong. ([\#547](https://github.com/NorskRegnesentral/shapr/pull/547))
- The bootstrapped standard deviations of
  [`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md)
  used the v(S) values of the wrong coalitions when not all coalitions
  were used, and unpaired sampling failed with an index error. The
  Shapley values in each iteration were correct, but the wrong SDs could
  make iterative forecasts stop too early or too late.
  ([\#547](https://github.com/NorskRegnesentral/shapr/pull/547))
- The checks of `iterative`, `testing`,
  `extra_computation_args$paired_shap_sampling` and
  `extra_computation_args$semi_deterministic_sampling` now reject `NA`
  and vectors, instead of failing later with unclear errors.
  ([\#543](https://github.com/NorskRegnesentral/shapr/pull/543))
- Explaining a model with a single feature now gives an informative
  error instead of a misleading `initial_n_coalitions` error.
  ([\#543](https://github.com/NorskRegnesentral/shapr/pull/543))
- `y_explain` with `scope = "local"` now gives a warning that it is
  ignored.
  ([\#543](https://github.com/NorskRegnesentral/shapr/pull/543))
- [`summary()`](https://rdrr.io/r/base/summary.html) and the printed
  output of SAGE explanations (`scope = "global"`) now refer to SAGE
  values instead of Shapley values.
  ([\#543](https://github.com/NorskRegnesentral/shapr/pull/543))
- The intended error for survival `ranger` models is now shown (ranger
  uses `treetype = "Survival"`).
  ([\#543](https://github.com/NorskRegnesentral/shapr/pull/543))
- The `arf` approach now requires `arf` (\>= 0.2.4), as earlier versions
  lack arguments used in
  [`arf::forge()`](https://bips-hb.github.io/arf/reference/forge.html).
  An informative error is given for older versions.
  ([\#543](https://github.com/NorskRegnesentral/shapr/pull/543))
- The time spent setting up the approach is now recorded in the timing
  output as `setup_approach`, instead of being counted in the main
  computation.
  ([\#543](https://github.com/NorskRegnesentral/shapr/pull/543))
- Fixed sampling of training rows in the `ctree` approach when a leaf
  holds a single training observation, and of explicands in
  `empirical.type = "AICc_each_k"`/`"AICc_full"` when one sample is
  drawn for a coalition.
  [`sample()`](https://rdrr.io/r/base/sample.html) drew from `1:x`
  instead of returning `x`.
  ([\#543](https://github.com/NorskRegnesentral/shapr/pull/543))
- Fixed
  [`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md)
  for `Arima` models fitted with
  [`stats::arima()`](https://rdrr.io/r/stats/arima.html) or
  [`forecast::Arima()`](https://pkg.robjhyndman.com/forecast/reference/Arima.html).
  Explanations now use the supplied regressor lags when
  `explain_xreg_lags > 0`. For multi-step forecasts, the ARIMA component
  now advances at each horizon instead of reusing its one-step
  prediction, both with and without exogenous regressors. This corrects
  forecasts and their explanations beyond the first step.
  ([\#541](https://github.com/NorskRegnesentral/shapr/pull/541))
- `glm` and [`mgcv::gam`](https://rdrr.io/pkg/mgcv/man/gam.html) models
  with a non-binomial family (e.g. Poisson) are now explained on the
  response scale, as `predict(type = "response")`. Before, only binomial
  models used the response scale, and other families were explained on
  the link scale (e.g. log counts). This changes the Shapley values of
  such models, so do not continue an explanation of such a model from an
  earlier version with `prev_shapr_object`; start it again instead.
  `mgcv` Cox PH, `ocat`, `multinom` and `gfam` models still use the link
  scale. ([\#542](https://github.com/NorskRegnesentral/shapr/pull/542))
- [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) models (class
  `bam`), [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html)
  models (class `negbin`) and
  [`forecast::Arima()`](https://pkg.robjhyndman.com/forecast/reference/Arima.html)
  models with `forecast` \< 9 (class `forecast_ARIMA`) are now natively
  supported, through `predict_model` and `get_model_specs` methods that
  use those for `gam`, `glm` and `Arima`. Before, they were rejected as
  not natively supported.
  ([\#542](https://github.com/NorskRegnesentral/shapr/pull/542))
- Fixed
  [`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md)
  for `ar` models giving wrong forecasts when `explain_y_lags` is
  smaller than the AR order. The unexplained lags now keep their
  observed values, as for `Arima` models, and in that case lagged `xreg`
  columns are no longer used as AR lags. `ar` models of order 0, whose
  forecasts do not depend on any lags, now give a clear error, and
  [`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md)
  gives a clear error when column names of `y` and `xreg` are equal, or
  one is another followed by `.` and a number (e.g. `Wind` and
  `Wind.1`), since such names clash with the names of lags, forecasts
  and groups.
  ([\#542](https://github.com/NorskRegnesentral/shapr/pull/542))
- Fixed
  [`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md)
  with `group_lags = TRUE` failing when an exogenous variable has no
  lags (`explain_xreg_lags` contains 0).
  ([\#542](https://github.com/NorskRegnesentral/shapr/pull/542))
- [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  and
  [`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md)
  now give a clear error when a feature or group is named `none` or
  `iter`, or `explain_id`
  ([`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md))
  or `explain_idx` or `horizon`
  ([`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md)),
  as these names are used for other columns of the output.
  ([\#542](https://github.com/NorskRegnesentral/shapr/pull/542))
- Fixed
  [`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md)
  with `group_lags = FALSE` and several `xreg` columns putting Shapley
  values under the wrong feature names. The values were computed with
  the features in the column order of the data, which has all lags
  before the forecasts, but labelled with each regressor’s lags and
  forecasts together.
  ([\#542](https://github.com/NorskRegnesentral/shapr/pull/542))
- Fixed bar and waterfall plots of several observations showing another
  observation’s feature label on a bar when two observations have
  exactly the same absolute Shapley value.
  ([\#537](https://github.com/NorskRegnesentral/shapr/pull/537))
- Fixed an odd `max_n_coalitions` with paired sampling (the default): it
  now rounds down to an even number (or up to all coalitions if only one
  is missing, or up to the minimum number of coalitions if rounding down
  would go below it) instead of erroring in non-iterative runs, and
  stalling or overshooting the maximum in iterative runs.
  ([\#540](https://github.com/NorskRegnesentral/shapr/pull/540))
- Fixed iterative estimation failing with “missing value where
  TRUE/FALSE needed” when `n_coal_next_iter_factor_vec` is shorter than
  the number of iterations, e.g. with the default vector and
  `max_iter > 20`. The last element is now reused for the remaining
  iterations.
  ([\#540](https://github.com/NorskRegnesentral/shapr/pull/540))
- `extra_computation_args$compute_sd = FALSE` with `iterative = TRUE`
  now gives an error. Before, the zero standard deviations made the run
  stop as converged after the first iteration.
  ([\#540](https://github.com/NorskRegnesentral/shapr/pull/540))
- The default `iterative_args$initial_n_coalitions` is now based on the
  number of groups instead of the number of features for group-wise
  Shapley values. Before, it could include all coalitions, so iterative
  estimation did nothing.
  ([\#540](https://github.com/NorskRegnesentral/shapr/pull/540))
- Fixed the `timeseries` approach, which weighted the training series by
  their distance to the explicand on the unobserved instead of the
  observed time points, so v(S) depended on the values it should
  integrate out. It also shifted the training segments onto a line
  through the wrong points, so a training series equal to the explicand
  was not imputed exactly. Together these fixes roughly halve the MSEv
  in the package tests, and change the Shapley values of the
  `timeseries` approach. The kernel weights are also computed on the log
  scale, so they no longer underflow to `NaN` Shapley values for large
  data values.
  ([\#539](https://github.com/NorskRegnesentral/shapr/pull/539))
- Fixed one-sided `timeseries.bounds`: `c(0, NA)` or `c(NA, 1)` now sets
  only the given bound, while before every imputed value became `NA`.
  Use `NA` for a missing bound, as `c(0, NULL)` is just `0` in R.
  ([\#539](https://github.com/NorskRegnesentral/shapr/pull/539))
- Fixed the grammar of the warning given when `iterative = TRUE` is used
  with the `vaeac` or `regression_surrogate` approach, and avoided
  listing `vaeac` more than once when it appears multiple times in a
  combined `approach` vector.
  ([\#535](https://github.com/NorskRegnesentral/shapr/pull/535))
- Fixed four approach arguments that were silently ignored:
  `empirical.cov_mat` (the sample covariance was always used),
  `categorical.epsilon` (always `0.001`), `ctree.minsplit` (never passed
  to `ctree_control()`, so always `20`), and
  `regression.surrogate_n_comb` (the default, not the user’s value, was
  used to group the augmented rows in the cross-validation folds when
  tuning).
  ([\#538](https://github.com/NorskRegnesentral/shapr/pull/538))
- `gaussian.mu` is now checked to be a numeric vector of length
  `n_features`, `gaussian.cov_mat` and `empirical.cov_mat` to be numeric
  `n_features` x `n_features` matrices, and `categorical.epsilon` to be
  a single positive number, giving informative errors instead of
  internal ones. `regression.surrogate_n_comb = NULL` now means the
  default instead of giving an error.
  ([\#538](https://github.com/NorskRegnesentral/shapr/pull/538))
- `ctree.mincriterion` must now be a single numeric value between 0 and
  1, and the documentation no longer mentions a vector form, which
  crashed in
  [`party::ctree_control()`](https://rdrr.io/pkg/party/man/ctree_control.html)
  (support for one value per number of conditioned features was dropped
  in the shapr 1.0.0 rewrite).
  ([\#538](https://github.com/NorskRegnesentral/shapr/pull/538))
- Fixed the `ctree` fallback from
  [`party::ctree()`](https://rdrr.io/pkg/party/man/ctree.html) to
  [`partykit::ctree()`](https://rdrr.io/pkg/partykit/man/ctree.html),
  which never ran when the `party` error message contained a `{` because
  the message was pasted into the `cli` warning text.
  ([\#538](https://github.com/NorskRegnesentral/shapr/pull/538))
- Fixed `lm` and `glm` models with transformed terms (e.g. `log(x)`,
  `I(x^2)`, `poly(x, 2)` or `factor(x)`), which gave an error in the
  feature checks because the model classes were named by term instead of
  by feature. A feature used only inside a transformation now gets the
  class from the data.
  ([\#544](https://github.com/NorskRegnesentral/shapr/pull/544))
- Fixed tidymodels `workflow` models with an ordered factor, with only
  factor features that have the same number of levels, or without a
  recipe (`add_formula()` or `add_variables()`), which all gave errors.
  The feature specifications are now taken from the fitted workflow’s
  blueprint, and ordered factors are passed to the workflow as ordered
  factors.
  ([\#544](https://github.com/NorskRegnesentral/shapr/pull/544))

#### Documentation

- Documented in
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)/[`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md)
  and the general usage vignette that the `vaeac` and
  `regression_surrogate` approaches do not support iterative estimation
  and always use direct (non-iterative) estimation: if `approach`
  contains either of them, `iterative` is set to `FALSE`, with a warning
  if `iterative = TRUE`.
  ([\#535](https://github.com/NorskRegnesentral/shapr/pull/535))

#### New features

- [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  and
  [`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md)
  now print a completion message, including the total elapsed time when
  not running in testing mode, whenever `verbose` is not `NULL` (branch:
  feature/verbose-basic-completion).

## shapr 1.1.0

CRAN release: 2026-09-11

#### New features

- Added the `"arf"` approach for conditional sampling with adversarial
  random forests via the `arf` package
  ([\#497](https://github.com/NorskRegnesentral/shapr/pull/497))
- Added the `extra_computation_args$max_batch_cube_size` argument, which
  caps the dense per-batch array of the `gaussian`, `copula` and
  `empirical` approaches by automatically using more batches in
  high-dimensional settings, avoiding the `RcppArmadillo`
  `Cube::init(): requested size is too large` failure and often reducing
  runtime. For `gaussian`/`copula` the array has
  `n_MC_samples * n_explain * coalitions_per_batch * n_features`
  elements, and for `empirical` it is the distance array with
  `n_train * n_explain * coalitions_per_batch` elements. Defaults to
  `1e6` elements.
  ([\#504](https://github.com/NorskRegnesentral/shapr/pull/504))
- The basic verbose output now reports how many batches the coalitions
  are split into and the mean number of coalitions per batch.
  ([\#504](https://github.com/NorskRegnesentral/shapr/pull/504),
  [\#517](https://github.com/NorskRegnesentral/shapr/pull/517))
- Added support for SAGE (Shapley Additive Global importancE) values via
  the new `scope` and `y_explain` arguments to
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md).
  Set `scope = "global"` to explain the model’s global loss (using
  `extra_computation_args$global_loss_func`, defaulting to log-loss for
  binary 0/1 responses and MSE otherwise) instead of individual
  predictions, and plot the result with
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) using
  `plot_type = "bar"` or `"waterfall"`. `scope = "global"` also works
  together with grouping (`group`), causal Shapley values
  (`causal_ordering`/`confounding`), and asymmetric Shapley values
  (`asymmetric`).
  ([\#503](https://github.com/NorskRegnesentral/shapr/pull/503))
- [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  now errors early when the `vaeac` approach uses future batching with a
  serializing parallelization backend (a `future` `multisession` or
  `cluster` plan) with more than one worker, since `torch` objects are
  external pointers that cannot be exported to separate R processes. Use
  a forking plan (`future::plan(future::multicore)`) or set
  `extra_computation_args$vS_batching_method = "forloop"`.
  ([\#507](https://github.com/NorskRegnesentral/shapr/pull/507),
  [\#517](https://github.com/NorskRegnesentral/shapr/pull/517))

#### Bug fixes

- Avoided extra blank lines in knitted informational output by using CLI
  display messages consistently, while preserving preformatted tables
  and message suppression.
  ([\#519](https://github.com/NorskRegnesentral/shapr/pull/519))
- Fixed a bug in the `vaeac` approach where an all-categorical data set
  whose features all have the same number of levels was encoded
  incorrectly, causing a torch `index ... is out of bounds` error.
  [`vaeac_preprocess_data()`](https://norskregnesentral.github.io/shapr/reference/vaeac_preprocess_data.md)
  used `sapply(data, levels)`, which simplifies to a matrix (instead of
  a per-feature list) when every feature is a factor with the same
  number of levels, corrupting `one_hot_max_sizes`.
  ([\#506](https://github.com/NorskRegnesentral/shapr/pull/506))
- Fixed a bug where non-iterative estimation (`iterative = FALSE`) with
  a moderate number of features could ignore `max_n_coalitions` and
  enumerate all `2^n_features` coalitions (an incorrect
  exact-computation threshold of `n_shapley_values^2` instead of
  `2^n_shapley_values`), causing severe slowdowns and `RcppArmadillo`
  `Cube::init()` failures in high dimensions.
  ([\#505](https://github.com/NorskRegnesentral/shapr/pull/505))
- Fixed handling of ordered factor features by treating them as factors
  in feature specifications and adding stricter checks for malformed
  feature specification lists.
  ([\#495](https://github.com/NorskRegnesentral/shapr/pull/495))
- Fixed
  [`cli::cli_progress_step()`](https://cli.r-lib.org/reference/cli_progress_step.html)
  reporting artificially short timings for the v(S) computation step by
  passing `.envir = parent.frame()` to bind the progress bar’s lifetime
  to the correct calling environment.
  ([\#496](https://github.com/NorskRegnesentral/shapr/pull/496))

#### Development and testing

- Added repository-wide agent instructions, VS Code tasks, and
  snapshot-safe local testing helpers
  ([\#493](https://github.com/NorskRegnesentral/shapr/pull/493)).
- Added pre-PR workflow scripts (`dev/prepare-pr`, `dev/check-pr`,
  `dev/publish-pr`) with `dev/pr-workflow.md` for automated and
  agent-assisted PR readiness checks; consolidated development scripts
  under `dev/`.
  ([\#494](https://github.com/NorskRegnesentral/shapr/pull/494))
- Added a full computational benchmark suite for runtime and peak RAM
  usage across the supported approaches and representative workloads,
  together with a pkgdown article presenting the retained results. The
  benchmark framework includes coalition-budget validation for iterative
  pairs, corrected process-tree RAM polling, and optional realistic
  parallel-workload studies.
  ([\#510](https://github.com/NorskRegnesentral/shapr/pull/510),
  [\#517](https://github.com/NorskRegnesentral/shapr/pull/517),
  [\#520](https://github.com/NorskRegnesentral/shapr/pull/520))
- Skip `vdiffr` plot snapshot tests on R \< 4.5.0 to avoid spurious
  failures caused by formatting changes in older R versions.
  ([\#494](https://github.com/NorskRegnesentral/shapr/pull/494))
- Added macOS-only smoke tests for the `"arf"` and `"vaeac"` approaches
  that verify
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  runs without errors and that the returned Shapley values satisfy the
  efficiency property, providing platform coverage for the snapshot
  tests skipped on macOS.
  ([\#497](https://github.com/NorskRegnesentral/shapr/pull/497))
- Added scheduled/manual maintenance runs for R CMD check and Python
  tests, and updated Python testing to use `uv` with Python 3.14
  ([\#493](https://github.com/NorskRegnesentral/shapr/pull/493)).

#### Documentation

- Simplified roxygen2 (following package update) inheritance for
  approach-specific arguments and refreshed affected documentation
  ([\#493](https://github.com/NorskRegnesentral/shapr/pull/493)).
- Updated computational benchmark reporting to use wall time measured
  directly around
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  rather than fresh-process runtime, while retaining harness timings as
  diagnostics, and refreshed the retained results so all published peak
  RAM values use cgroup-v2 `memory.peak`.
  ([\#511](https://github.com/NorskRegnesentral/shapr/pull/511))
- Added practical guidance in README and general usage vignette for
  choosing conditional approaches, covering computational cost, the MSEv
  evaluation criterion, and recommendations from Olsen et al. (2024).
  ([\#513](https://github.com/NorskRegnesentral/shapr/pull/513))
- Added a section to the asymmetric and causal Shapley values vignette
  that shows how to specify the causal chain graph with the `igraph` and
  `dagitty` packages and extract the `causal_ordering` and `confounding`
  arguments from the graph.
  ([\#533](https://github.com/NorskRegnesentral/shapr/pull/533))

#### Python

- Renamed the Python wrapper from `shaprpy` to `pyshapr`. R console
  output from
  [`summary()`](https://rdrr.io/r/base/summary.html)/[`print()`](https://rdrr.io/r/base/print.html)
  on Python-initiated explanations now references
  `pyshapr.explain()`/`pyshapr.explain_forecast()`. A thin `shaprpy`
  compatibility package remains available on PyPI for a transition
  period. ([\#500](https://github.com/NorskRegnesentral/shapr/pull/500))

## shapr 1.0.8

CRAN release: 2026-01-20

#### Improvements

- Enhanced
  [`plot.shapr()`](https://norskregnesentral.github.io/shapr/reference/plot.shapr.md)
  with smarter defaults for `index_x_explain`: now defaults to `1:10`
  for bar and waterfall plots, and all observations for scatter and
  beeswarm plots. Informative messages are shown if more than 10
  observations are available for bar/waterfall plots
  ([\#487](https://github.com/NorskRegnesentral/shapr/pull/487)).
- Renamed ARIMA model methods from `forecast_ARIMA` to `fc_model` in S3
  method registrations and implementations after class name change in
  the `forecast` package (to align with `fable` package conventions).
  This affects both `get_model_specs` and `predict_model` methods. CRAN
  tests added to catch such up front in the future
  ([\#487](https://github.com/NorskRegnesentral/shapr/pull/487)).
- Updated
  [`plot_MSEv_eval_crit()`](https://norskregnesentral.github.io/shapr/reference/plot_MSEv_eval_crit.md)
  and related documentation to use “coalition” instead of “comb” for
  plot types, improving clarity and consistency
  ([\#487](https://github.com/NorskRegnesentral/shapr/pull/487)).

#### Documentation

- Various minor documentation clarifications and improvements
  ([\#487](https://github.com/NorskRegnesentral/shapr/pull/487))

## shapr 1.0.7

CRAN release: 2025-12-22

#### Improvements

- Updated
  [`summary.shapr()`](https://norskregnesentral.github.io/shapr/reference/summary.shapr.md)
  to return a `summary.shapr` class object (rather than just printing)
  for improved reusability and consistency with R conventions
  ([\#482](https://github.com/NorskRegnesentral/shapr/pull/482)).
- Enhanced
  [`plot.shapr()`](https://norskregnesentral.github.io/shapr/reference/plot.shapr.md)
  with default `index_x_explain = 1:10` for more convenient plotting of
  first observations (and printing info about this)
  ([\#482](https://github.com/NorskRegnesentral/shapr/pull/482)).

#### Bug fixes

- Fixed compatibility with `xgboost` after their breaking change class
  update (version \>= 3.1.2.1). We now support both the previous and the
  new xgboost versions
  ([\#481](https://github.com/NorskRegnesentral/shapr/pull/481)).

#### Robustness and documentation

- Added tests for
  [`summary.shapr()`](https://norskregnesentral.github.io/shapr/reference/summary.shapr.md)
  method ([\#482](https://github.com/NorskRegnesentral/shapr/pull/482))
- Added non-snapshot tests for all natively supported model classes
  ([\#481](https://github.com/NorskRegnesentral/shapr/pull/481)).
- Minor updates to examples and vignettes the updates in
  [`summary.shapr()`](https://norskregnesentral.github.io/shapr/reference/summary.shapr.md)
  and the `xgboost` class
  ([\#483](https://github.com/NorskRegnesentral/shapr/pull/483)).

## shapr 1.0.6

CRAN release: 2025-11-17

#### Improvements

- Added “proglang” to the `what` argument in
  [`get_results()`](https://norskregnesentral.github.io/shapr/reference/get_results.md)
  to extract the programming language used (R or Python)
  ([\#477](https://github.com/NorskRegnesentral/shapr/pull/477)), to
  ease reuse of the `R` methods in the `shaprpy` Python wrapper.
- Added `print_ggplot` argument to
  [`plot.shapr()`](https://norskregnesentral.github.io/shapr/reference/plot.shapr.md)
  (default `TRUE`) to ensure ggplots are displayed when sourced, in
  functions, loops etc. Applied the same fix to
  [`plot_SV_several_approaches()`](https://norskregnesentral.github.io/shapr/reference/plot_SV_several_approaches.md).
  ([\#478](https://github.com/NorskRegnesentral/shapr/pull/478))

#### Minor fixes

- Converted all exported function titles to Title Case in the
  documentation
  ([\#477](https://github.com/NorskRegnesentral/shapr/pull/477))

## shapr 1.0.5

CRAN release: 2025-08-25

#### New features

- Added
  [`get_results()`](https://norskregnesentral.github.io/shapr/reference/get_results.md)
  for extracting key components from a `shapr` object, including Shapley
  values, model parameters, and iterative computation details
  ([\#460](https://github.com/NorskRegnesentral/shapr/pull/460)).
- Added
  [`summary.shapr()`](https://norskregnesentral.github.io/shapr/reference/summary.shapr.md)
  method, which builds on
  [`get_results()`](https://norskregnesentral.github.io/shapr/reference/get_results.md)
  and internal `format_xyz()` functions to provide a concise overview of
  explanation objects
  ([\#460](https://github.com/NorskRegnesentral/shapr/pull/460)).

#### Improvements

- Enhanced
  [`print.shapr()`](https://norskregnesentral.github.io/shapr/reference/print.shapr.md)
  to support printing of specific components, with customizable control
  over digits and decimal precision
  ([\#460](https://github.com/NorskRegnesentral/shapr/pull/460)).
- Refactored `cli`-based output functions for improved reuse across
  multiple methods
  ([\#460](https://github.com/NorskRegnesentral/shapr/pull/460)).
- Updated vignettes, examples, and tests to reflect the new
  functionality
  ([\#460](https://github.com/NorskRegnesentral/shapr/pull/460)).
- Fixed spelling, grammar, and other textual inconsistencies in
  documentation, comments, and vignettes
  ([\#465](https://github.com/NorskRegnesentral/shapr/pull/465)).
- Applied various minor visual improvements
  ([\#460](https://github.com/NorskRegnesentral/shapr/pull/460),
  [\#464](https://github.com/NorskRegnesentral/shapr/pull/464)).
- Converted vignette figures to WebP format to significantly reduce
  tarball size
  ([\#468](https://github.com/NorskRegnesentral/shapr/pull/468))

#### Bug fixes

- Fixed error when handling many features by removing
  [`as.integer()`](https://rdrr.io/r/base/integer.html) coercion in the
  computation of coalitions per coalition size
  ([\#462](https://github.com/NorskRegnesentral/shapr/pull/462)).

#### Python

- Publish `shaprpy` on PyPI. See the [shaprpy
  CHANGELOG](https://norskregnesentral.github.io/shapr/py_changelog.html)
  for details.

## shapr 1.0.4

CRAN release: 2025-04-28

- Implement semi-deterministic sampling of coalitions similar to the
  default in the *shap* python library and described and discussed as
  the PySHAP\* strategy in [Olsen & Jullum
  (2024)](https://arxiv.org/abs/2410.04883). It is disabled by default,
  but can be set via
  `extra_computation_args = list(semi_deterministic_sampling = TRUE)` in
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md).
  The functionality is available when paired coalition sampling (the
  default) is enabled. See
  [\#449](https://github.com/NorskRegnesentral/shapr/pull/449) for
  details.

- Deletes the regression-surrogate parsnip object when testing to avoid
  future conflicts with model object changes. (Second last commit in
  [\#447](https://github.com/NorskRegnesentral/shapr/pull/447)).

- Improve and update the logic and print for setting the number of
  coalitions in the next iteration for `iterative = TRUE`
  ([\#452](https://github.com/NorskRegnesentral/shapr/pull/452))

- Allow passing `vS_batching_method` to `explain()/explain_forecast()`
  to specify the batch computation method (default is `"future"` for
  both, `"forloop"` available mainly for dev purposes)
  ([\#452](https://github.com/NorskRegnesentral/shapr/pull/452))

- Transform to use the `cli` and `rlang` packages to provide all
  messages/warnings/stops with nicer formatting and layout. The messages
  (via `cli_inform()`) now also obey the `verbose` argument and are
  displayed only if `'basic' %in% verbose` is TRUE. The header printout
  also differs between
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)/[`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md)
  and whether called from Python. This also adds `cli` and `rlang` to
  imports.
  ([\#453](https://github.com/NorskRegnesentral/shapr/pull/453))

- Now using
  [`testthat::skip_if_not_installed`](https://testthat.r-lib.org/reference/skip.html)
  for all tests requiring suggested packages to ensure they are skipped
  gracefully when dependencies are unavailable
  ([\#451](https://github.com/NorskRegnesentral/shapr/pull/451))

### Other minor fixes

- Two minor bugs related to `KernelSHAP_reweighing()`
  ([\#448](https://github.com/NorskRegnesentral/shapr/pull/448))
- Two minor bugs related to weighting for asymmetric Shapley values
  ([\#449](https://github.com/NorskRegnesentral/shapr/pull/449))
- Check `seed` argument, and only pass to `torch` if not NULL
  ([\#452](https://github.com/NorskRegnesentral/shapr/pull/452))
- Make
  [`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md)
  use `future` for batch computation as well (by default)
  ([\#452](https://github.com/NorskRegnesentral/shapr/pull/452))
- Fix bug for the AICc + independence variants of
  `approach = 'empirical'` occurring when `n_features < n_explain`
  ([\#453](https://github.com/NorskRegnesentral/shapr/pull/453))

## shapr 1.0.3

CRAN release: 2025-03-26

- Fix documentation issues detected during shapr 1.0.2 release
  ([\#442](https://github.com/NorskRegnesentral/shapr/pull/442))

  - Remove examples from unexported functions
  - Replace by for long running examples
  - Replace usage of [`print()`](https://rdrr.io/r/base/print.html) by
    [`warning()`](https://rdrr.io/r/base/warning.html) on two occasions

- Fix issue with `Expected <nn_module> but got object of type <NULL>`
  for `approach='vaeac'` after recent `torch` update broke it
  ([\#444](https://github.com/NorskRegnesentral/shapr/pull/444))

- Changes default seed in
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  and
  [`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md)
  from 1 to NULL to avoid set.seed() to conflict with later called code
  ([\#445](https://github.com/NorskRegnesentral/shapr/pull/445))

- Other minor fixes

  - Add digits as arguments to the internal snapshot testing
    `expect_snapshot_rds()` to reduce false positive roundoff-errors
    between platforms
    ([\#444](https://github.com/NorskRegnesentral/shapr/pull/444))
  - Adjust dependencies in Suggests and their usage in tests
    ([\#446](https://github.com/NorskRegnesentral/shapr/pull/446))
  - Used skip_on_cran() to reduce check time on CRAN for snapshot tests
    which where not tested anyway

## shapr 1.0.2

CRAN release: 2025-02-06

- Fix CRAN NOTE which turned out to be bug related to returning NULL
  rather than integer(0) to identify (unconditional) asymmetric causal
  sampling
  ([\#435](https://github.com/NorskRegnesentral/shapr/pull/435))
- \[Py\] Get ‘shaprpy’ up to speed with the latest ‘shapr’ version and
  return the internal list properly
  ([\#436](https://github.com/NorskRegnesentral/shapr/pull/436))
- Allow manual groups in
  [`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md)
  ([\#433](https://github.com/NorskRegnesentral/shapr/pull/433))
- Minor updates to readme and pkgdown site after CRAN release of shapr
  1.0.1 ([\#437](https://github.com/NorskRegnesentral/shapr/pull/437),
  [\#438](https://github.com/NorskRegnesentral/shapr/pull/438))
- Require data.table \>= 1.15.0 to allow uniform usage of `by=.I`
  ([\#434](https://github.com/NorskRegnesentral/shapr/issues/434))
- Minor doc edits
  ([\#439](https://github.com/NorskRegnesentral/shapr/issues/439))

## shapr 1.0.1

CRAN release: 2025-01-16

- Spelling checking and other minor clean up
  ([\#431](https://github.com/NorskRegnesentral/shapr/pull/431))
- Add extra_computation_args and output_args to explain_forecast()
  ([\#428](https://github.com/NorskRegnesentral/shapr/pull/428))
- Rename vaeac plotting functions
  ([\#428](https://github.com/NorskRegnesentral/shapr/pull/428))
- Move explain() arguments `paired_shap_sampling` and
  `kernelSHAP_reweighting` into `extra_computation_args`
  ([\#428](https://github.com/NorskRegnesentral/shapr/pull/428))
- Improved and unified the documentation
  ([\#427](https://github.com/NorskRegnesentral/shapr/pull/427))
- Remove seed argument from the bootstrap function as it is better
  handled by the mother function
  ([\#427](https://github.com/NorskRegnesentral/shapr/pull/427))
- Renamed various internal functions to be consistent with names in the
  rest of the package
  ([\#427](https://github.com/NorskRegnesentral/shapr/pull/427))
- Remove MSEv from explain_forecast (as it was only supported for
  horizon=1). Should return in a more general manner in the future
  ([\#427](https://github.com/NorskRegnesentral/shapr/pull/427))
- Improve efficiency of coalition sampling code and move to string
  sampling
  ([\#426](https://github.com/NorskRegnesentral/shapr/pull/426))
- Bugfix `iterative = TRUE` for
  [`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md)
  which was not using coalitions from previous iterations
  ([\#426](https://github.com/NorskRegnesentral/shapr/pull/426))
- Bugfix the handling and output with the `verbose` argument for
  [`explain_forecast()`](https://norskregnesentral.github.io/shapr/reference/explain_forecast.md)
  ([\#425](https://github.com/NorskRegnesentral/shapr/pull/425))
- Improved flexibility of the beeswarm plot functionality
  ([\#424](https://github.com/NorskRegnesentral/shapr/pull/424))
- Bugfix edge case where the `party` package returns a `constparty`
  object ([\#423](https://github.com/NorskRegnesentral/shapr/pull/423))
- Bugfix error due to extra comma in rarely used warning
  ([\#422](https://github.com/NorskRegnesentral/shapr/pull/422))
- Shined up the vignettes a bit
  ([\#421](https://github.com/NorskRegnesentral/shapr/pull/421))
- Bugfix `keep_samp_for_vS` with iterative approach
  ([\#417](https://github.com/NorskRegnesentral/shapr/pull/417))
- [Python](#python) Brought the python code base up to speed with
  essentially all functionality in
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  in R ([\#416](https://github.com/NorskRegnesentral/shapr/pull/416))
- Please CRAN with dontrun on long running examples + skip_on_cran for
  the parallelized tests.

## shapr 1.0.0 (GitHub only)

#### Breaking changes

- Moved from explaining predictions using *two* functions
  ([`shapr()`](https://norskregnesentral.github.io/shapr/reference/shapr-package.md)
  for initial setup +
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  for explanation for specific observations), to a *single* function
  call (also named
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)).
  The data used for training and to be explained have gotten explicit
  names (`x_train` and `x_explain`). The order of the input arguments
  has also been slightly changed (`model` is now the first argument).
- Prediction and checking functions for custom models are now passed
  directly as arguments to
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  instead of being defined as functions of a specific class in the
  global env.
- The previously exported function `make_dummies` used to explain
  `xgboost` models with categorical data, is removed to simplify the
  code base. This is rather handled with a custom prediction model.
- The function `explain.ctree_comb_mincrit`, which allowed combining
  models with `approch=ctree` with different `mincrit` parameters, has
  been removed to simplify the code base. It may return in a completely
  general manner in later version of `shapr`.
- New argument names: prediction_zero -\> phi0, n_combinations -\>
  max_n_coalitions, n_samples -\> n_MC_samples,

#### New features

- Iterative Shapley value estimation with convergence detection
- New approaches: vaeac, regression_separate, regression_surrogate,
  timeseries, categorical
- verbose argument for explain() to control the amount of output
- Parallelized computation of v(S) with future, including progress
  updates
- Paired_sampling of coalitions
- prev_shapr_object argument to explain() to continue explanation from a
  previous object
- asymmetric and causal Shapley values
- Improved KernelSHAP estimation with adjusted weights for reduced
  variance
- Release a Python wrapper (`shaprpyr`,
  [\#325](https://github.com/NorskRegnesentral/shapr/pull/325)) for
  explaining predictions from Python models (from Python) utilizing
  almost all functionality of `shapr`. The wrapper moves back and forth
  back and forth between Python and R, doing the prediction in Python,
  and almost everything else in R. This simplifies maintenance of
  `shaprpy` significantly. The wrapper is available
  [here](https://github.com/NorskRegnesentral/shapr/tree/master/python).
- Introduce batch computation of conditional expectations
  ([\#244](https://github.com/NorskRegnesentral/shapr/issues/244)). This
  essentially compute $`v(S)`$ for a portion of the $`S`$-subsets at a
  time, to reduce the amount of data needed to be held in memory. The
  user can control the number of batches herself, but we set a
  reasonable value by default
  ([\#327](https://github.com/NorskRegnesentral/shapr/pull/327)). This
  allows models with large number of features to be explained with a
  significantly lower RAM consumption (at the cost of a slight increase
  in the computation time)
- Parallelization over batches
  ([\#38](https://github.com/NorskRegnesentral/shapr/issues/38)) using
  the [future](https://future.futureverse.org/) framework.
- Progress bar
  ([\#293](https://github.com/NorskRegnesentral/shapr/pull/293)) using
  the [`progressr`](https://progressr.futureverse.org/) package. Must be
  activated by the user with `progressr::handlers(global = TRUE)` or
  wrapping the call to
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  around `progressr::with_progress({})`
- Added `approach = 'categorical'`
  ([\#256](https://github.com/NorskRegnesentral/shapr/issues/256),
  [\#307](https://github.com/NorskRegnesentral/shapr/pull/307)) used to
  explain models with solely categorical features by directly
  using/estimating the joint distribution of all feature combinations.
- Added `approch='timeseries'`
  ([\#314](https://github.com/NorskRegnesentral/shapr/pull/314)) for
  explaining classifications based on time series data/models with the
  method described in Sec 4.3 of the [groupShapley
  paper](https://martinjullum.com/publication/jullum-2021-efficient/jullum-2021-efficient.pdf).
- Implemented unique sampling of Shapley value subsets
  ([\#227](https://github.com/NorskRegnesentral/shapr/issues/227))
- Added new function `explain_forecast` to explain forecasts from time
  series models, at various prediction horizons
  ([\#328](https://github.com/NorskRegnesentral/shapr/pull/328)). Uses a
  different set of input argument which is more appropriate for these
  models.
- Re-implementation of `approach = 'independence'` method providing
  significantly faster computation (no longer as a special case of the
  `empirical` method). Also allow the method to be used on models with
  categorical data
  ([\#315](https://github.com/NorskRegnesentral/shapr/pull/315)).
- Added ‘beeswarm’ and ‘waterfall’ plots + new coloring scheme for all
  plots. See the
  [vignette](https://norskregnesentral.github.io/shapr/articles/general_usage.html#ex)
  for examples.
- Added timing of the various parts of the explanation process.

#### Under the hood

- The test base have been completely rewritten
  ([\#249](https://github.com/NorskRegnesentral/shapr/issues/249)). Now
  heavily utilizing
  [snapshots](https://testthat.r-lib.org/articles/snapshotting.html) on
  a large set of benchmark calls to `explain`, also using
  [vdiffr](https://vdiffr.r-lib.org/) for plot tests. Test functions are
  only written for exported core functions. Internal functions are only
  tested through the exported ones.
- Update GitHub actions
  ([\#335](https://github.com/NorskRegnesentral/shapr/pull/335)).
- Avoid unnecessary computation of inverse for weight matrix
  ([\#280](https://github.com/NorskRegnesentral/shapr/issues/280))

### Minor improvements and bug fixes

- The vignette/readme/tests now uses the
  [`datasets::airquality`](https://rdrr.io/r/datasets/airquality.html)
  dataset. This avoids including a new package just for the dataset
  ([\#248](https://github.com/NorskRegnesentral/shapr/issues/248)).
- Allows lm/glm/gam models with interactions
  ([\#303](https://github.com/NorskRegnesentral/shapr/pull/303)).
  Previously, this was not possible with the prediction functions
  defined internally due to a bug.
- Sampling of group subsets implemented also for grouping, not only
  features.

#### Documentation improvements

- The
  [vignette](https://norskregnesentral.github.io/shapr/articles/general_usage.html)
  has been updated to reflect the new framework for explaining
  predictions, and all the new package features/functionality.
- New vignettes also for the regression paradigm, vaeac and the
  asymmetric/causal Shapley values

## shapr 0.2.3 (GitHub only)

- Development version
- Added support for groupSHAP, including check of appropriate groups,
  examples and tests
- Various modifications to input of internal functions to reflect that
  Shapley values may be computed both feature-wise and group-wise
- Fixed bug when passing non-named data to shapr() or explain()
  (e.g. `shapr(data[,1:5],model...)`

## shapr 0.2.2

CRAN release: 2023-05-04

- Patch to fix failing CRAN-tests on R-devel due to changed behavior of
  [`attach()`](https://rdrr.io/r/base/attach.html): Fixed by changing
  how we simulate adding a function to .GlobalEnv in the failing test.
  Actual package not affected.

## shapr 0.2.1

CRAN release: 2023-02-27

- Patch to fix warning from development version of data.table due to the
  use of nomatch argument in merge(), as requested from [data.table
  developers](https://github.com/NorskRegnesentral/shapr/issues/322).

## shapr 0.2.0

CRAN release: 2021-01-28

- Minor CRAN release
- Added the new dependence modeling approach “ctree” which handles
  categorical features in addition to numerical ones. For more
  information see our paper
  <https://doi.org/10.1007/978-3-030-57321-8_7>
- Added support to explain models which take as input categorical
  features for model classes like xgboost which originally takes only
  numeric input. On the user side, an additional call to the new
  *make_dummies* function is required. See the vignette for details.
- Slight change in the user procedure for explaining predictions from
  custom models. This now requires only a single function
  *predict_model*.
- Introduced a thorough system for extracting and checking the feature
  information in the model and the data passed to *shapr* and *explain*.
  The features in the data are checked for consistency with what can be
  extracted from the model object. If the model object is missing some
  of the necessary information, the info from the data is used instead.
  The system checks feature labels, classes, and any factor levels.
- Due to the previous point, the *feature_names* option previously used
  for custom models is removed.
- Added a manual testing script for custom model (currently cannot be
  handled by testthat due to environment issues).
- A few under-the-hood changes for checking in the *shapr* function.

## shapr 0.1.4

CRAN release: 2021-01-21

- Patch to fulfill CRAN policy of using packages under Suggests
  conditionally (in tests and examples)

## shapr 0.1.3

CRAN release: 2020-09-03

- Fix installation error on Solaris
- Updated README with CRAN installation instructions and badges

## shapr 0.1.2

CRAN release: 2020-09-03

- CRAN release
- Removed unused clustering code
- Removed several package dependencies
- Moved automatic check and pkgdown site build from Circle CI to GitHub
  actions
- Some minor efficiency fixes
- Changed stopping threshold from 12 to 13 features for none-sampling
  version of KernelSHAP for consistency with our recommendation
- Changed package title (shortened)
- Minor fixes to fulfill CRAN policy
- Improved documentation
- Revised internal/external and exported/non-exported functions, leading
  to far fewer external functions and a cleaner manual.

## shapr 0.1.1

- Journal of Open Source Software release
- Improved installation instructions and community guidelines in README
- Improved documentation
- Some minor bugfixes

## shapr 0.1.0

- Support for custom models
- Improved documentation
- Automated testing using [testthat](https://github.com/r-lib/testthat)
- Added vignette that gives an introduction to the package
- Added webpage for package using
  [pkgdown](https://github.com/r-lib/pkgdown)
- Improved API for end user
- Various bugfixes

## shapr 0.0.0.9000

- First version of the package. Currently under development.
