# shapr 1.1.1

This release mainly fixes bugs, including corrected asymmetric Shapley
values for causal orderings with multiple components. It also extends grouped
plotting and model support (see NEWS.md for details).

## Resubmission

This is a resubmission. The previous upload accidentally included a `.git` file,
which is now excluded via `.Rbuildignore`.

## Test environments

The majority of our tests use snapshots to check result reproducibility.
Snapshot tests are excluded when checks run on CRAN.
Our test environments therefore include checks both with and without `--as-cran`,
as well as depends-only and sanitizer checks.

### Checks with `--as-cran`

Snapshot tests are excluded and suggested packages are included.

* Local Ubuntu 24.04.5, R 4.6.2 (release)
* win-builder, R devel, release, and oldrelease
* R-hub Ubuntu 26.04.1, R devel
* R-hub Windows Server 2022, R devel

### Checks without `--as-cran`

Snapshot tests and suggested packages are included.

* Local Ubuntu 24.04.5, R 4.6.2 (release)
* GHA Ubuntu, R devel, release, oldrel-1, and oldrel-2
* GHA Windows, R release
* GHA macOS, R release

### Additional checks

Both checks excluded snapshot tests without explicitly passing `--as-cran`.

* Local Ubuntu 24.04.5, R 4.6.2 (release): depends-only check without suggested packages
* R-hub Clang ASAN on Ubuntu 26.04.1, R devel: CRAN-like check with suggested packages

## Current R CMD check results

There were no ERRORs, WARNINGs or NOTEs, and all snapshot tests passed locally and on
GHA.

## Reverse dependencies

We checked all 6 reverse dependencies (`futurize`, `MLwrap`, `nestedcv`,
`rtemis`, and `shapley` from CRAN; `XAItest` from Bioconductor), comparing the
CRAN release (1.1.0) with this release (1.1.1).

* We saw 0 new problems
* We failed to check 0 packages
