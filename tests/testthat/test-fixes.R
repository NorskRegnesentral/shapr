skip_on_cran()

test_that("vaeac one_hot_max_sizes is correct for all-categorical data with uniform level counts", {
  # Regression test: `vaeac_preprocess_data()` previously built `feature_list$factor_levels`
  # with `sapply(data, levels)`. When every feature is a factor with the SAME number of levels,
  # `sapply()` simplifies the result to a matrix instead of a list, so `one_hot_max_sizes` became
  # length `n_features * n_levels` (all 1s, i.e. every feature wrongly treated as continuous)
  # instead of length `n_features`. That corrupted the categorical encoding and produced an
  # out-of-bounds torch index ("index k is out of bounds for dimension 1 with size k") during
  # vaeac. Using `lapply()` keeps one entry per feature. `normalize = FALSE` avoids needing torch.
  set.seed(1)
  n <- 50
  n_levels <- 3
  n_features <- 4
  dt <- data.table::as.data.table(
    setNames(
      lapply(seq_len(n_features), function(j) {
        factor(sample(paste0("L", seq_len(n_levels)), n, replace = TRUE), levels = paste0("L", seq_len(n_levels)))
      }),
      paste0("f", seq_len(n_features))
    )
  )

  pp <- vaeac_preprocess_data(data = dt, normalize = FALSE)

  # One entry per feature (not n_features * n_levels), each equal to the number of levels.
  expect_length(pp$one_hot_max_sizes, n_features)
  expect_equal(pp$one_hot_max_sizes, rep(as.integer(n_levels), n_features))
})

test_that("check_computability rejects future-batched vaeac with a serializing future plan", {
  skip_if_not_installed("future")

  make_internal <- function(approach, vS_batching_method = "future") {
    list(parameters = list(
      is_groupwise = FALSE,
      max_n_coalitions = 32L,
      n_features = 5L,
      n_groups = 1L,
      exact = FALSE,
      approach = approach,
      causal_sampling = FALSE,
      asymmetric = FALSE,
      max_n_coalitions_causal = NULL,
      extra_computation_args = list(vS_batching_method = vS_batching_method)
    ))
  }

  # Always restore the sequential plan afterwards so the plan does not leak to other tests.
  on.exit(future::plan("sequential"), add = TRUE)

  # Sequential plan: no warning even for vaeac.
  future::plan("sequential")
  expect_no_warning(check_computability(make_internal("vaeac")))

  # multisession (serializing) with >1 worker: abort for vaeac, since torch objects are external
  # pointers that cannot be exported to separate R processes. Snapshot the exact error message.
  future::plan(future::multisession, workers = 2)
  expect_snapshot(check_computability(make_internal("vaeac")), error = TRUE)

  # A serializing plan is harmless when batching is explicitly sequential.
  expect_no_error(check_computability(make_internal("vaeac", vS_batching_method = "forloop")))

  # ...but not for a non-torch approach under the same plan.
  expect_no_warning(check_computability(make_internal("gaussian")))
})

test_that("logical arguments reject NA and vectors", {
  explain_lm <- function(...) {
    explain(
      testing = TRUE,
      model = model_lm_numeric,
      x_explain = x_explain_numeric,
      x_train = x_train_numeric,
      approach = "independence",
      phi0 = p0,
      seed = 1,
      ...
    )
  }

  expect_error(explain_lm(iterative = NA), "`iterative` must be `NULL` or a single logical")
  expect_error(explain_lm(iterative = c(TRUE, FALSE)), "`iterative` must be `NULL` or a single logical")
  expect_error(
    explain_lm(extra_computation_args = list(paired_shap_sampling = NA)),
    "`paired_shap_sampling` must be a single logical"
  )
  expect_error(
    explain_lm(extra_computation_args = list(semi_deterministic_sampling = c(TRUE, FALSE))),
    "`semi_deterministic_sampling` must be a single logical"
  )
  expect_error(
    explain(
      testing = NA, model = model_lm_numeric, x_explain = x_explain_numeric, x_train = x_train_numeric,
      approach = "independence", phi0 = p0, seed = 1
    ),
    "`testing` must be a single logical"
  )
})

test_that("a single feature gives an informative error", {
  model_one_feature <- lm(Ozone ~ Temp, data = data_complete)

  expect_error(
    explain(
      testing = TRUE,
      model = model_one_feature,
      x_explain = x_explain_numeric[, "Temp"],
      x_train = x_train_numeric[, "Temp"],
      approach = "independence",
      phi0 = p0,
      seed = 1
    ),
    "Only a single feature"
  )
})

test_that("y_explain with scope = 'local' gives a warning", {
  expect_warning(
    explain(
      testing = TRUE,
      model = model_lm_numeric,
      x_explain = x_explain_numeric,
      x_train = x_train_numeric,
      approach = "independence",
      phi0 = p0,
      seed = 1,
      y_explain = data_explain[[y_var_numeric]]
    ),
    "`y_explain` is only used when `scope = \"global\"`"
  )
})

test_that("summary of SAGE values uses SAGE wording", {
  explanation <- explain(
    testing = TRUE,
    model = model_lm_numeric,
    x_explain = x_explain_numeric,
    x_train = x_train_numeric,
    approach = "independence",
    phi0 = p0,
    seed = 1,
    scope = "global",
    y_explain = data_explain[[y_var_numeric]],
    verbose = NULL
  )

  printed <- cli::ansi_strip(cli::cli_fmt(print(summary(explanation))))
  expect_true(any(grepl("Summary of SAGE explanation", printed)))
  expect_true(any(grepl("Estimated SAGE values", printed)))
  expect_false(any(grepl("Shapley value", printed)))
})

test_that("survival ranger models give the intended error", {
  skip_if_not_installed("ranger")
  skip_if_not_installed("survival")

  model_surv <- ranger::ranger(
    survival::Surv(Ozone, Ozone_sub30) ~ Solar.R + Wind + Temp,
    data = data_complete,
    num.trees = 5
  )

  expect_error(model_checker(model_surv), "survival type of ranger models")
})

test_that("the timing summary includes setting up the approach", {
  explanation <- explain(
    model = model_lm_numeric,
    x_explain = x_explain_numeric,
    x_train = x_train_numeric,
    approach = "independence",
    phi0 = p0,
    seed = 1,
    verbose = NULL
  )

  expect_true("setup_approach" %in% names(explanation$timing$overall_timing_secs))
})
