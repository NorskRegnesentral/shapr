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
  ordering <- list(1, 2:3, 4)
  coalitions <- get_valid_causal_coalitions(ordering)
  values <- vapply(coalitions, function(s) as.numeric(all(2:3 %in% s)), numeric(1))
  expect_equal(
    as.vector(weight_matrix_asymmetric(data.table::data.table(coalitions = coalitions), ordering) %*% values),
    c(0, 0, 0.5, 0.5, 0)
  )
})

test_that("multi-component asymmetric setup rejects insufficient limits before enumeration", {
  make_internal <- function(limit = NULL, nested = list(), ordering = list(1, 2:3, 4)) {
    list(parameters = list(
      asymmetric = TRUE, causal_ordering = ordering, max_n_coalitions = limit,
      iterative_args = nested, n_shapley_values = length(unlist(ordering))
    ))
  }
  testthat::local_mocked_bindings(get_valid_causal_coalitions = function(...) stop("enumeration reached"))
  for (limit in c(1, 5)) {
    expect_error(check_and_set_asymmetric(make_internal(limit)), "require all 6 valid")
    expect_error(check_and_set_asymmetric(make_internal(10, list(max_n_coalitions = limit))), "require all 6 valid")
  }
  for (limit in list(NULL, NA_real_, Inf, c(6, 7), 1.5, "6")) {
    expect_error(
      check_and_set_asymmetric(make_internal(nested = list(max_n_coalitions = limit))),
      "single positive finite integer"
    )
  }
  expect_error(check_and_set_asymmetric(make_internal(10, ordering = list(1, 2:35))), "require all")
  expect_error(check_and_set_asymmetric(make_internal(ordering = list(1, 2:35))), "indexing limit")
  expect_warning(
    expect_error(check_and_set_asymmetric(make_internal(ordering = list(1, 2:14))), "enumeration reached"),
    "requires all 8193"
  )
})

test_that("multi-component asymmetric calls are exact including groups and SAGE", {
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
  out <- run(causal_ordering = ordering)
  expect_length(out$internal$iter_list, 1)
  expect_equal(nrow(out$internal$objects$X), 12)
  expect_equal(as.matrix(out$shapley_values_sd[, -"explain_id"]), matrix(0, 2, 7), ignore_attr = TRUE)
  expect_warning(
    iter <- run(causal_ordering = ordering, iterative = TRUE, extra_computation_args = list(compute_sd = FALSE)),
    "Setting `iterative = FALSE`",
    fixed = TRUE
  )
  expect_equal(iter$shapley_values_est, out$shapley_values_est)
  expect_warning(
    sd_out <- run(causal_ordering = ordering, extra_computation_args = list(compute_sd = TRUE)),
    "Setting `compute_sd = FALSE`",
    fixed = TRUE
  )
  expect_equal(sd_out$shapley_values_sd, out$shapley_values_sd)
  expect_error(run(causal_ordering = ordering, max_n_coalitions = 11), "require all 12")
  expect_error(run(causal_ordering = ordering, iterative_args = list(max_n_coalitions = 11)), "require all 12")
  for (limit in c(12, 20)) {
    limited <- run(
      causal_ordering = ordering, max_n_coalitions = limit,
      iterative_args = list(max_n_coalitions = limit, initial_n_coalitions = 3)
    )
    expect_equal(limited$shapley_values_est, out$shapley_values_est)
  }
  for (scope in c("local", "global")) {
    grouped <- run(
      group = list(a = c("V1", "V6"), b = "V2", c = "V3", d = c("V4", "V5")),
      causal_ordering = list("a", c("b", "c"), "d"), confounding = c(FALSE, TRUE, FALSE),
      scope = scope, y_explain = if (scope == "global") y[1:2] else NULL
    )
    v <- as.matrix(grouped$internal$output$dt_vS[, -"id_coalition"])
    if (scope == "global") v <- matrix(-apply(v, 1, function(pred) mean((y[1:2] - pred)^2)), ncol = 1)
    # The first and last singleton components have only one possible marginal contribution.
    expect_equal(grouped$shapley_values_est$a, as.numeric(v[2, ] - v[1, ]))
    expect_equal(grouped$shapley_values_est$d, as.numeric(v[6, ] - v[5, ]))
    expect_equal(
      rowSums(as.matrix(grouped$shapley_values_est[, -c("explain_id", "none")])),
      as.numeric(v[nrow(v), ] - v[1, ])
    )
  }
  expect_error(run(prev_shapr_object = out), "Recompute with `prev_shapr_object = NULL`", fixed = TRUE)
  saved <- tempfile(fileext = ".rds")
  on.exit(unlink(saved), add = TRUE)
  saveRDS(out$internal[c("parameters", "iter_list")], saved)
  expect_error(run(prev_shapr_object = saved), "Recompute with `prev_shapr_object = NULL`", fixed = TRUE)
  log_sage <- run(
    causal_ordering = ordering, scope = "global", y_explain = c(0, 1),
    predict_model = function(model, newdata) plogis(predict(model, newdata = newdata))
  )
  v <- as.matrix(log_sage$internal$output$dt_vS[, -"id_coalition"])
  losses <- apply(v, 1, function(pred) log_loss(c(0, 1), pred))
  expect_equal(sum(log_sage$shapley_values_est[, -c("explain_id", "none")]), losses[1] - losses[length(losses)])
  expect_equal(log_sage$shapley_values_est$V1, losses[1] - losses[2])
})

test_that("single-component asymmetric requests use the symmetric path", {
  run <- function(asymmetric, ...) {
    explain(
      model_lm_numeric,
      x_train = x_train_numeric, x_explain = x_explain_numeric,
      approach = "gaussian", phi0 = p0, seed = 1, n_MC_samples = 5, verbose = NULL,
      testing = TRUE, asymmetric = asymmetric, ...
    )
  }
  for (confounding in list(NULL, FALSE, TRUE)) {
    for (ordering in list(NULL, list(1:5))) {
      for (limit in c(10, 32)) {
        args <- list(causal_ordering = ordering, confounding = confounding, max_n_coalitions = limit)
        symmetric <- do.call(run, c(list(asymmetric = FALSE), args))
        unrestricted <- do.call(run, c(list(asymmetric = TRUE), args))
        expect_equal(unrestricted$shapley_values_est, symmetric$shapley_values_est)
        expect_equal(unrestricted$shapley_values_sd, symmetric$shapley_values_sd)
        expect_null(unrestricted$internal$objects$dt_valid_causal_coalitions)
      }
    }
  }
  semi <- list(semi_deterministic_sampling = TRUE)
  expect_equal(
    run(TRUE, max_n_coalitions = 16, extra_computation_args = semi)$shapley_values_est,
    run(FALSE, max_n_coalitions = 16, extra_computation_args = semi)$shapley_values_est
  )
  # Before, the error said that paired_shap_sampling cannot be FALSE, which is its default for asymmetric values
  expect_error(
    run(TRUE, causal_ordering = list(1, 2:5), extra_computation_args = semi),
    "not supported for asymmetric Shapley values"
  )
  expect_error(run(TRUE, causal_ordering = list(integer(0), 1:5)), "empty components")
  group <- list(a = c("Temp", "Month"), b = c("Wind", "Solar.R"), c = "Day")
  expect_equal(run(TRUE, group = group)$shapley_values_est, run(FALSE, group = group)$shapley_values_est)

  # The settings of the earlier run are not restored when continuing, so they are repeated
  same_settings <- list(
    extra_computation_args = list(paired_shap_sampling = FALSE), output_args = list(keep_samp_for_vS = TRUE)
  )
  previous <- do.call(run, c(list(FALSE, max_n_coalitions = 10), same_settings))
  continued <- do.call(run, c(list(FALSE, prev_shapr_object = previous, max_n_coalitions = 16), same_settings))
  # Asymmetric explanations with two or more components use all valid coalitions, so there is nothing to continue
  asymmetric_ex <- run(TRUE, causal_ordering = list(1, 2:5))
  expect_error(
    run(TRUE, causal_ordering = list(1, 2:5), prev_shapr_object = asymmetric_ex),
    "cannot be used for asymmetric explanations"
  )
  previous$internal$parameters$asymmetric <- TRUE
  legacy <- do.call(run, c(list(FALSE, prev_shapr_object = previous, max_n_coalitions = 16), same_settings))
  expect_equal(legacy$shapley_values_est, continued$shapley_values_est)
  testthat::local_mocked_bindings(get_valid_causal_coalitions = function(...) stop("enumeration reached"))
  expect_no_error(run(TRUE, max_n_coalitions = 10))
})

test_that("long asymmetric chains do not get unrestricted size warnings", {
  internal <- list(parameters = list(
    asymmetric = TRUE, causal_ordering = as.list(1:14), max_n_coalitions = NULL,
    iterative_args = list(), n_shapley_values = 14, n_features = 14, is_groupwise = FALSE,
    exact = TRUE, causal_sampling = FALSE, approach = "gaussian",
    extra_computation_args = list(vS_batching_method = "forloop")
  ))
  expect_no_warning(internal <- check_and_set_asymmetric(internal))
  expect_no_warning(check_computability(internal))
  expect_equal(nrow(internal$objects$dt_valid_causal_coalitions), 15)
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
