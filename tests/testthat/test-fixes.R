skip_on_cran()

test_that("exact asymmetric weights agree with permissible permutations", {
  permutations <- function(x) {
    if (!length(x)) {
      return(list(integer(0)))
    }
    unlist(lapply(seq_along(x), function(i) {
      lapply(permutations(x[-i]), function(p) c(x[i], p))
    }), recursive = FALSE)
  }
  key <- function(x) paste(sort(x), collapse = " ")
  for (ordering in list(list(1, 2:3, 4), list(c(3, 1), c(4, 2)), as.list(4:1), list(1:4))) {
    coalitions <- rev(get_valid_causal_coalitions(ordering))
    keys <- vapply(coalitions, key, character(1))
    orders <- Filter(function(p) {
      component <- match(p, unlist(ordering))
      !is.unsorted(rep(seq_along(ordering), lengths(ordering))[component])
    }, permutations(1:4))
    expected <- matrix(0, 5, length(coalitions))
    expected[1, keys == ""] <- 1
    for (p in orders) {
      for (j in seq_along(p)) {
        before <- match(key(p[seq_len(j - 1)]), keys)
        after <- match(key(p[seq_len(j)]), keys)
        expected[p[j] + 1, before] <- expected[p[j] + 1, before] - 1 / length(orders)
        expected[p[j] + 1, after] <- expected[p[j] + 1, after] + 1 / length(orders)
      }
    }
    X <- data.table::data.table(coalitions = coalitions)
    expect_equal(weight_matrix_asymmetric(X, ordering), expected)
    expect_error(weight_matrix_asymmetric(X[-1], ordering), "Not all coalitions")
  }
})

test_that("asymmetric setup checks the coalition limits before enumerating the coalitions", {
  make_internal <- function(limit = NULL, nested = list(), ordering = list(1, 2:3, 4)) {
    list(parameters = list(
      asymmetric = TRUE, causal_ordering = ordering, max_n_coalitions = limit,
      iterative_args = nested, n_shapley_values = length(unlist(ordering)), n_features = length(unlist(ordering)),
      is_groupwise = FALSE, exact = TRUE, causal_sampling = FALSE, approach = "gaussian",
      extra_computation_args = list(vS_batching_method = "forloop")
    ))
  }
  # Long chains have few valid coalitions, so they should not get the warnings for all 2^n_features coalitions
  expect_no_warning(check_computability(check_and_set_asymmetric(make_internal(ordering = as.list(1:14)))))
  testthat::local_mocked_bindings(get_valid_causal_coalitions = function(...) stop("enumeration reached"))
  expect_error(check_and_set_asymmetric(make_internal(5)), "require all 6 valid")
  expect_error(check_and_set_asymmetric(make_internal(10, list(max_n_coalitions = 5))), "require all 6 valid")
  expect_error(check_and_set_asymmetric(make_internal(nested = list(max_n_coalitions = 1.5))), "single positive")
  expect_error(check_and_set_asymmetric(make_internal(ordering = list(1, 2:35))), "indexing limit")
  expect_warning(
    expect_error(check_and_set_asymmetric(make_internal(ordering = list(1, 2:14))), "enumeration reached"),
    "requires all 8193"
  )
})

test_that("asymmetric explanations use all valid coalitions, including groups", {
  x <- as.data.frame(matrix(sin(seq_len(600)^2), ncol = 6))
  y <- with(x, V1 + V2 * V3 + V4 * V5)
  model <- lm(y ~ . + V2:V3 + V4:V5, data = x)
  run <- function(...) {
    explain(
      model,
      x_train = x, x_explain = x[1:2, ], approach = "gaussian", phi0 = mean(y),
      asymmetric = TRUE, seed = 1, n_MC_samples = 10, verbose = NULL, testing = TRUE, ...
    )
  }
  ordering <- list(1, 2:3, 4:6)
  out <- run(causal_ordering = ordering, iterative = FALSE)
  expect_equal(nrow(out$internal$objects$X), 12)
  expect_equal(as.matrix(out$shapley_values_sd[, -"explain_id"]), matrix(0, 2, 7), ignore_attr = TRUE)
  expect_warning(
    iterative <- run(causal_ordering = ordering, iterative = TRUE),
    "Setting `iterative = FALSE`",
    fixed = TRUE
  )
  expect_equal(iterative$shapley_values_est, out$shapley_values_est)
  expect_false(iterative$internal$parameters$iterative)
  expect_length(iterative$internal$iter_list, 1)
  expect_warning(
    run(causal_ordering = ordering, extra_computation_args = list(compute_sd = TRUE)), "Setting `compute_sd = FALSE`",
    fixed = TRUE
  )

  grouped <- run(
    group = list(a = c("V1", "V6"), b = "V2", c = "V3", d = c("V4", "V5")),
    causal_ordering = list("a", c("b", "c"), "d"), confounding = c(FALSE, TRUE, FALSE)
  )
  v <- as.matrix(grouped$internal$output$dt_vS[, -"id_coalition"])
  # The first and last singleton components have only one possible marginal contribution
  expect_equal(grouped$shapley_values_est$a, as.numeric(v[2, ] - v[1, ]))
  expect_equal(grouped$shapley_values_est$d, as.numeric(v[6, ] - v[5, ]))
})

test_that("asymmetric explanations with a single component give symmetric Shapley values", {
  run <- function(asymmetric, ...) {
    explain(
      model_lm_numeric,
      x_train = x_train_numeric, x_explain = x_explain_numeric,
      approach = "gaussian", phi0 = p0, seed = 1, n_MC_samples = 5, verbose = NULL,
      testing = TRUE, asymmetric = asymmetric, ...
    )
  }
  for (confounding in list(NULL, TRUE)) {
    asym <- run(TRUE, causal_ordering = list(1:5), confounding = confounding, max_n_coalitions = 10)
    sym <- run(FALSE, confounding = confounding, max_n_coalitions = 10)
    expect_equal(asym$shapley_values_est, sym$shapley_values_est)
  }
  semi <- list(semi_deterministic_sampling = TRUE)
  # Before, the error said that paired_shap_sampling cannot be FALSE, which is its default for asymmetric values
  expect_error(
    run(TRUE, causal_ordering = list(1, 2:5), extra_computation_args = semi),
    "not supported for asymmetric Shapley values"
  )
  expect_error(run(TRUE, causal_ordering = list(integer(0), 1:5)), "empty components")
})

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

test_that("features named like internal objects give the same Shapley values", {
  skip_if_not_installed("party")
  rename_features <- function(dt, new_names) data.table::setnames(data.table::copy(dt), x_var_numeric, new_names)
  new_names <- c("model", "w0", "n_MC_samples", "S", "dt_Sbar_now_marginal_values")
  x_train_renamed <- rename_features(x_train_numeric, new_names)
  x_explain_renamed <- rename_features(x_explain_numeric, new_names)
  data_renamed <- rename_features(data_complete[, c(x_var_numeric, "Ozone"), with = FALSE], new_names)
  model_renamed <- lm(Ozone ~ ., data = data_renamed)

  approach_args <- list(
    list(approach = "independence"),
    list(approach = "ctree"),
    list(approach = "gaussian", causal_ordering = list(1, 2:3, 4:5), confounding = FALSE)
  )
  for (args in approach_args) {
    common_args <- c(args, list(testing = TRUE, phi0 = p0, seed = 1, n_MC_samples = 20, iterative = FALSE))
    explanation <- do.call(explain, c(
      list(model = model_lm_numeric, x_explain = x_explain_numeric, x_train = x_train_numeric), common_args
    ))
    explanation_renamed <- do.call(explain, c(
      list(model = model_renamed, x_explain = x_explain_renamed, x_train = x_train_renamed), common_args
    ))
    expect_equal(
      unname(as.matrix(explanation_renamed$shapley_values_est)),
      unname(as.matrix(explanation$shapley_values_est))
    )
  }
})

test_that("features named like internal columns give an informative error", {
  rename_features <- function(dt, new_names) data.table::setnames(data.table::copy(dt), x_var_numeric, new_names)
  for (case in list(c(name = "id", approach = "gaussian"), c(name = "mask_Wind", approach = "regression_surrogate"))) {
    new_names <- replace(x_var_numeric, 1, case[["name"]])
    data_renamed <- rename_features(data_complete[, c(x_var_numeric, "Ozone"), with = FALSE], new_names)
    expect_error(
      explain(
        testing = TRUE, model = lm(Ozone ~ ., data = data_renamed),
        x_explain = rename_features(x_explain_numeric, new_names),
        x_train = rename_features(x_train_numeric, new_names),
        approach = case[["approach"]], phi0 = p0, seed = 1
      ),
      "must not be named"
    )
  }
})
