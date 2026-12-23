# Changelog

All notable changes to the Python `pyshapr` library will be documented
in this file. Changes to the underlying `shapr` R package is documented
in [shapr
CHANGELOG](https://norskregnesentral.github.io/shapr/news/index.html)

The format is based on [Keep a
Changelog](https://keepachangelog.com/en/1.0.0/), and this project
adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## \[0.6.2\] - 2026-12-23

### Changed

- [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  now requires the R package `shapr` \>= 1.1.1. Recompute explanations
  affected by feature names such as `w0` or `n_MC_samples`. For Monte
  Carlo explanations, rename any feature called `p_hat`.
  ([\#550](https://github.com/NorskRegnesentral/shapr/pull/550))
- [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  now rejects `prev_shapr_object`. Use R to resume estimation. Clarified
  that `vaeac` and `regression_surrogate` always use direct estimation.
  ([\#548](https://github.com/NorskRegnesentral/shapr/pull/548),
  [\#535](https://github.com/NorskRegnesentral/shapr/pull/535))
- `to_shap()` now supports grouped explanations. With an integer `idx`
  (including NumPy integers), it returns a single explanation for
  `shap.plots.waterfall()`.
  ([\#534](https://github.com/NorskRegnesentral/shapr/pull/534),
  [\#545](https://github.com/NorskRegnesentral/shapr/pull/545))

### Fixed

- Corrected asymmetric Shapley and SAGE values for causal orderings with
  multiple components. These require all valid coalitions, so coalition
  sampling and iterative estimation are unavailable.
  ([\#546](https://github.com/NorskRegnesentral/shapr/pull/546))
- Supported scikit-learn models and XGBoost Boosters fitted on
  DataFrames now receive columns in training order. Multiclass
  classifiers require a custom `predict_model`.
  ([\#545](https://github.com/NorskRegnesentral/shapr/pull/545))
- Options and approach arguments accept lists, tuples and NumPy arrays.
  `causal_ordering` accepts nested lists or dictionaries of feature
  names or 1-based indices. `confounding` accepts a single boolean.
  ([\#545](https://github.com/NorskRegnesentral/shapr/pull/545))
- Verbose output reports completion and elapsed time. Timings include
  `test_prediction` and `setup_approach`, with start and end times as
  datetimes.
  ([\#536](https://github.com/NorskRegnesentral/shapr/pull/536),
  [\#543](https://github.com/NorskRegnesentral/shapr/pull/543),
  [\#545](https://github.com/NorskRegnesentral/shapr/pull/545))

## \[0.6.1\] - 2026-10-02

### Changed

- Switched the package license metadata to an SPDX expression
  (`license = "MIT"`, `license-files`) and removed the deprecated
  license classifier. No functional changes.
  ([\#525](https://github.com/NorskRegnesentral/shapr/pull/525))

## \[0.6.0\] - 2026-09-15

### Changed

- Updated the compatibility policy for the `shapr` 1.1.0 CRAN release
  and changed backend update guidance from the GitHub development
  version to CRAN.
  ([\#517](https://github.com/NorskRegnesentral/shapr/pull/517))
- Removed the obsolete `numpy<2.5` constraint now that current `numba`
  releases support NumPy 2.5. Python 3.11 continues to resolve to the
  newest compatible NumPy release.
  ([\#515](https://github.com/NorskRegnesentral/shapr/pull/515))
- Configured the default uv development environment with the test and
  code-paper tools while keeping these tools out of pyshapr’s runtime
  dependencies.
  ([\#515](https://github.com/NorskRegnesentral/shapr/pull/515))
- Expanded the `extra_computation_args`, `iterative_args` and
  `output_args` docstrings in
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  to list the keys forwarded to shapr’s
  [`get_extra_comp_args_default()`](https://norskregnesentral.github.io/shapr/reference/get_extra_comp_args_default.md),
  [`get_iterative_args_default()`](https://norskregnesentral.github.io/shapr/reference/get_iterative_args_default.md)
  and
  [`get_output_args_default()`](https://norskregnesentral.github.io/shapr/reference/get_output_args_default.md)
  (e.g. `semi_deterministic_sampling`, `max_batch_cube_size`,
  `convergence_tol`, `saving_path`). No functional change; these keys
  were already accepted via the generic dict.
  ([\#504](https://github.com/NorskRegnesentral/shapr/pull/504))
- Documented the `"timeseries"` approach as supported in the `approach`
  docstring and README (verified to work through the wrapper). No
  functional change.
  ([\#504](https://github.com/NorskRegnesentral/shapr/pull/504))

### Added

- Added a first-use compatibility warning when the installed `shapr` R
  package does not provide all functionality documented by the current
  `pyshapr` version. Existing functionality remains available. Added a
  capability-based error for SAGE when the installed `shapr` does not
  expose its SAGE API, preventing it from silently returning local SHAP
  values instead. The compatibility policy is maintained in a packaged
  TOML file that also generates the README compatibility table. The
  warning records the `shapr` version used to develop the `pyshapr`
  release and gives an update command. The check runs when
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  is first called; importing `pyshapr` or `explain` remains lightweight.
  ([\#512](https://github.com/NorskRegnesentral/shapr/pull/512))
- Added support for computing SAGE values (Shapley Additive Global
  importancE) via the new
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  arguments `scope` and `y_explain`. Set `scope="global"` to compute
  SAGE values. A custom Python loss function can be passed through
  `extra_computation_args={"global_loss_func": my_loss}` and is bridged
  into the R computation. Added the `Shapr.get_shap_values_est()`
  accessor for the per-observation Shapley values computed alongside the
  SAGE values, and made `Shapr.to_shap()` SAGE-aware (returns the single
  global loss explanation).
  ([\#503](https://github.com/NorskRegnesentral/shapr/pull/503))

## \[0.5.1\] - 2026-06-24

### Fixed

- Constrained `numpy<2.5` to keep `pip install pyshapr` resolvable on
  Python 3.12 and 3.13. No `numba` release yet supports numpy 2.5, so an
  unconstrained install (via the transitive `shap` -\> `numba`
  dependency) backtracked to an ancient, incompatible `numba` that fails
  to build. The cap may be lifted once `numba` supports numpy 2.5.

## \[0.5.0\] - 2026-06-23

### Changed

- **Renamed the package from `shaprpy` to `pyshapr`** (both the PyPI
  distribution name and the import name). Update installs to
  `pip install pyshapr` and imports to `import pyshapr`. This is the
  first release published under the `pyshapr` name. The previous
  `shaprpy` package remains available on PyPI for a transition period as
  a thin compatibility shim (released as `shaprpy 0.4.4`) that depends
  on and forwards to `pyshapr`.

## \[0.4.4\] - 2026-06-23

### Added

- Added basic snapshot tests for `approach="arf"` on both numerical and
  mixed categorical feature sets.
- Added an `arf`/`vaeac` end-to-end example script for numerical and
  mixed categorical feature sets.

### Changed

- Updated documentation to explicitly list `arf` and `vaeac` as
  supported approaches.
- Updated local `vaeac` snapshot tests to pass `vaeac_*` arguments
  directly to
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md).
- Made the `python/` package pass `ruff check` and `ruff format`.

### Fixed

- Fixed minor `ruff` lint issues in the source code.

### Removed

- Dropped support for Python 3.10. The minimum supported version is now
  Python 3.11.

## \[0.4.3\] - 2026-01-24

### Fixed

- Fixed compatibility with pandas 3.0 for categorical data handling in
  tests.
- Fixed XGBoost model support when `feature_names_in_` attribute is not
  available.

## \[0.4.2\] - 2026-01-23

### Fixed

- Adding predictor names to DMatrix when using XGBoost models to avoid
  issues with missing feature names.

## \[0.4.1\] - 2025-12-22

### Added

- **NEW**: `ShaprSummary` class for enhanced summary functionality
  - Dedicated class for handling summary results with improved display
    and access methods
  - Support for tab-completion in IPython/Jupyter environments
- Adjusted the unit tests to cover the new `ShaprSummary` class
  functionality

### Changed

- Update `class_exploration.py` example to demonstrate the new
  `ShaprSummary` class

## \[0.4.0\] - 2025-11-28

### Added

- **NEW**: `Shapr` class for exploration and analysis of explanation
  results
  - Object-oriented interface for working with Shapley value
    explanations
  - Methods for extracting results:
    [`get_results()`](https://norskregnesentral.github.io/shapr/reference/get_results.md),
    `get_explanation_dict()`, `get_r_object()`
  - Summary and printing functionality:
    [`summary()`](https://rdrr.io/r/base/summary.html),
    [`print()`](https://rdrr.io/r/base/print.html)
  - Integration with SHAP library via `to_shap()` method for plotting
- Enhanced example scripts demonstrating new class-based functionality
- Added comprehensive unit and snapshot tests covering all approaches
  and full functionality, including categorical features and causal
  ordering

### Changed

- **BREAKING**:
  [`explain()`](https://norskregnesentral.github.io/shapr/reference/explain.md)
  function now returns a `Shapr` object instead of a plain dictionary
- Restructured internal module organization with private `_explain.py`
  and `_rutils.py` modules
- Updated all example scripts, tests and README to demonstrate new
  class-based API
- Improved lazy loading for R package dependencies
- Cleaned up unused library components

### Fixed

- Enhanced R package import reliability by removing empty paths from
  library locations, effectively resolving confusing warnings from R on
  package load
- Fixed a bug in handling categorical features (R factors) during
  conversion to Python
- Fixed an issue with passing boolean vectors for the `confounding`
  argument

## \[0.3.0\] - 2025-08-27

### Added

- Publish `shaprpy` on PyPI
- Restructured the `shaprpy` package for improved modularity and
  maintainability
- Test suite with snapshot testing for output validation using syrupy
- GitHub Actions CI/CD pipeline for automated testing across Python
  versions
- Input validation tests for error handling

### Changed

- **BREAKING**: Minimum Python version requirement increased from 3.8+
  to 3.10+
- Updated package classifiers to reflect Python 3.10+ requirement

### Dependencies

- Added `tabulate>=0.8.10` dependency for markdown table formatting in
  DataFrame comparisons

### Documentation

- Added Python 3.10+ requirement notice in README
- Improved installation instructions
- Added this changelog for better version tracking

## \[0.2.1\] - Previous Release

### Known Issues

- Limited testing coverage
- Some numerical precision issues in certain environments
- Python 3.8-3.9 compatibility issues with newer type annotations
