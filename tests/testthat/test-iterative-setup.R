test_that("iterative_args are respected", {
  ex <- explain(
    testing = TRUE,
    model = model_lm_numeric,
    x_explain = x_explain_numeric,
    x_train = x_train_numeric,
    approach = "independence",
    phi0 = p0,
    seed = 1,
    max_n_coalitions = 30,
    iterative_args = list(
      initial_n_coalitions = 6,
      convergence_tol = 0.0005,
      n_coal_next_iter_factor_vec = rep(10^(-6), 10),
      max_iter = 8
    ),
    iterative = TRUE
  )

  # Check that initial_n_coalitions is respected
  expect_equal(ex$internal$iter_list[[1]]$X[, .N], 6)

  # Check that max_iter is respected
  expect_equal(length(ex$internal$iter_list), 8)
  expect_true(ex$iterative_results$iter_info_dt[.N, converged_max_iter])
})


test_that("non-iterative estimation does not force exact for moderate n_features", {
  # Regression test: set_iterative_parameters() previously flipped to exact when
  # initial_n_coalitions >= n_shapley_values^2 (m^2) instead of the correct
  # >= 2^n_shapley_values (2^m). With m = 5 features that wrongly forced exact
  # (all 2^5 = 32 coalitions) whenever max_n_coalitions >= 25, even though fewer
  # were requested. Here 25 <= 30 < 32, so the bug would enumerate all 32.
  ex <- explain(
    testing = TRUE,
    model = model_lm_numeric,
    x_explain = x_explain_numeric,
    x_train = x_train_numeric,
    approach = "gaussian",
    phi0 = p0,
    seed = 1,
    max_n_coalitions = 30,
    iterative = FALSE
  )

  # 30 < 2^5 = 32, so estimation must stay in sampling mode (not exact) and use
  # at most the requested number of coalitions.
  expect_false(ex$internal$parameters$exact)
  expect_lte(ex$internal$iter_list[[length(ex$internal$iter_list)]]$X[, .N], 30)
})


test_that("vaeac in a combined approach forces non-iterative estimation with a single warning entry", {
  internal <- list(parameters = list(
    approach = c("gaussian", "vaeac", "vaeac", "ctree", "empirical"),
    iterative = TRUE,
    n_shapley_values = 6
  ))

  expect_warning(
    out <- check_and_set_iterative(internal),
    "is not supported for approach = vaeac. Setting iterative = FALSE.",
    fixed = TRUE
  )
  expect_false(out$parameters$iterative)

  internal$parameters$iterative <- NULL
  expect_no_warning(out <- check_and_set_iterative(internal))
  expect_false(out$parameters$iterative)
})


test_that("iterative feature wise and groupwise computations identical", {
  groups <- list(
    Solar.R = "Solar.R",
    Wind = "Wind",
    Temp = "Temp",
    Month = "Month",
    Day = "Day"
  )

  expl_feat <- explain(
    testing = TRUE,
    model = model_lm_numeric,
    x_explain = x_explain_numeric,
    x_train = x_train_numeric,
    approach = "gaussian",
    phi0 = p0,
    seed = 1,
    iterative_args = list(
      initial_n_coalitions = 5,
      convergence_tol = 0.1
    ),
    iterative = TRUE
  )


  expl_group <- explain(
    testing = TRUE,
    model = model_lm_numeric,
    x_explain = x_explain_numeric,
    x_train = x_train_numeric,
    approach = "gaussian",
    group = groups,
    phi0 = p0,
    seed = 1,
    iterative_args = list(
      initial_n_coalitions = 5,
      convergence_tol = 0.1
    ),
    iterative = TRUE
  )


  # Checking equality in the list with all final and intermediate results
  expect_equal(expl_feat$iter_results, expl_group$iter_results)
})

test_that("erroneous input: `min_n_batches`", {
  set.seed(123)

  # non-numeric 1
  expect_snapshot(
    {
      n_batches_non_numeric_1 <- "bla"
      explain(
        testing = TRUE,
        model = model_lm_numeric,
        x_explain = x_explain_numeric,
        x_train = x_train_numeric,
        approach = "independence",
        phi0 = p0,
        seed = 1,
        extra_computation_args = list(min_n_batches = n_batches_non_numeric_1)
      )
    },
    error = TRUE
  )

  # non-numeric 2
  expect_snapshot(
    {
      n_batches_non_numeric_2 <- TRUE
      explain(
        testing = TRUE,
        model = model_lm_numeric,
        x_explain = x_explain_numeric,
        x_train = x_train_numeric,
        approach = "independence",
        phi0 = p0,
        seed = 1,
        extra_computation_args = list(min_n_batches = n_batches_non_numeric_2)
      )
    },
    error = TRUE
  )

  # non-integer
  expect_snapshot(
    {
      n_batches_non_integer <- 10.5
      explain(
        testing = TRUE,
        model = model_lm_numeric,
        x_explain = x_explain_numeric,
        x_train = x_train_numeric,
        approach = "independence",
        phi0 = p0,
        seed = 1,
        extra_computation_args = list(min_n_batches = n_batches_non_integer)
      )
    },
    error = TRUE
  )

  # length > 1
  expect_snapshot(
    {
      n_batches_too_long <- c(1, 2)
      explain(
        testing = TRUE,
        model = model_lm_numeric,
        x_explain = x_explain_numeric,
        x_train = x_train_numeric,
        approach = "independence",
        phi0 = p0,
        seed = 1,
        extra_computation_args = list(min_n_batches = n_batches_too_long)
      )
    },
    error = TRUE
  )

  # NA-numeric
  expect_snapshot(
    {
      n_batches_is_NA <- as.numeric(NA)
      explain(
        testing = TRUE,
        model = model_lm_numeric,
        x_explain = x_explain_numeric,
        x_train = x_train_numeric,
        approach = "independence",
        phi0 = p0,
        seed = 1,
        extra_computation_args = list(min_n_batches = n_batches_is_NA)
      )
    },
    error = TRUE
  )

  # Non-positive
  expect_snapshot(
    {
      n_batches_non_positive <- 0
      explain(
        testing = TRUE,
        model = model_lm_numeric,
        x_explain = x_explain_numeric,
        x_train = x_train_numeric,
        approach = "independence",
        phi0 = p0,
        seed = 1,
        extra_computation_args = list(min_n_batches = n_batches_non_positive)
      )
    },
    error = TRUE
  )
})

test_that("different n_batches gives same/different shapley values for different approaches", {
  skip_if_not_installed("party")

  # approach "empirical" is seed independent
  explain.empirical_n_batches_5 <- explain(
    testing = TRUE,
    model = model_lm_numeric,
    x_explain = x_explain_numeric,
    x_train = x_train_numeric,
    approach = "empirical",
    phi0 = p0,
    seed = 1,
    extra_computation_args = list(min_n_batches = 5, max_batch_size = 10)
  )

  explain.empirical_n_batches_10 <- explain(
    testing = TRUE,
    model = model_lm_numeric,
    x_explain = x_explain_numeric,
    x_train = x_train_numeric,
    approach = "empirical",
    phi0 = p0,
    seed = 1,
    extra_computation_args = list(min_n_batches = 10, max_batch_size = 10)
  )

  # Difference in the objects (n_batches and related)
  expect_false(identical(
    explain.empirical_n_batches_5,
    explain.empirical_n_batches_10
  ))
  # Same Shapley values
  expect_equal(
    explain.empirical_n_batches_5$shapley_values_est,
    explain.empirical_n_batches_10$shapley_values_est
  )

  # approach "ctree" is seed dependent
  explain.ctree_n_batches_5 <- explain(
    testing = TRUE,
    model = model_lm_numeric,
    x_explain = x_explain_numeric,
    x_train = x_train_numeric,
    approach = "ctree",
    phi0 = p0,
    seed = 1,
    extra_computation_args = list(min_n_batches = 5, max_batch_size = 10)
  )

  explain.ctree_n_batches_10 <- explain(
    testing = TRUE,
    model = model_lm_numeric,
    x_explain = x_explain_numeric,
    x_train = x_train_numeric,
    approach = "ctree",
    phi0 = p0,
    seed = 1,
    extra_computation_args = list(min_n_batches = 10, max_batch_size = 10)
  )

  # Difference in the objects (n_batches and related)
  expect_false(identical(
    explain.ctree_n_batches_5,
    explain.ctree_n_batches_10
  ))
  # NEITHER same Shapley values
  expect_false(identical(
    explain.ctree_n_batches_5$shapley_values_est,
    explain.ctree_n_batches_10$shapley_values_est
  ))
})

# Tests producing output, but also other aspects below here
# These should be run on cran and are therefore placed here instead of in test-iterative-output.R


test_that("output_lm_numeric_independence_saving_and_cont_est", {
  # Full 8 iteration estimation to compare against
  # Sets seed on the outside + seed = NULL for reproducibility in two-step estimation
  set.seed(123)
  full <- explain(
    testing = TRUE,
    model = model_lm_numeric,
    x_explain = x_explain_numeric,
    x_train = x_train_numeric,
    approach = "independence",
    phi0 = p0,
    iterative_args = list(
      initial_n_coalitions = 10,
      convergence_tol = 0.001,
      n_coal_next_iter_factor_vec = rep(10^(-5), 10),
      max_iter = 8
    ),
    extra_computation_args = list(
      paired_shap_sampling = FALSE
    ),
    iterative = TRUE,
    seed = NULL,
    verbose = NULL
  )

  # Testing saving and continuation estimation
  # By setting the seed outside (+ seed= NULL), we should get identical objects when calling explain twice this way
  set.seed(123)
  e_init_object <- explain(
    testing = FALSE,
    model = model_lm_numeric,
    x_explain = x_explain_numeric,
    x_train = x_train_numeric,
    approach = "independence",
    phi0 = p0,
    iterative_args = list(
      initial_n_coalitions = 10,
      convergence_tol = 0.001,
      n_coal_next_iter_factor_vec = rep(10^(-5), 10),
      max_iter = 5
    ),
    extra_computation_args = list(
      paired_shap_sampling = FALSE
    ),
    iterative = TRUE,
    seed = NULL,
    verbose = NULL
  )

  # Continue estimation from the init object
  expect_snapshot_rds(
    e_cont_est_object <- explain(
      testing = TRUE,
      model = model_lm_numeric,
      x_explain = x_explain_numeric,
      x_train = x_train_numeric,
      approach = "independence",
      phi0 = p0,
      iterative_args = list(
        initial_n_coalitions = 10,
        convergence_tol = 0.001,
        n_coal_next_iter_factor_vec = rep(10^(-5), 10),
        max_iter = 8
      ),
      extra_computation_args = list(
        paired_shap_sampling = FALSE
      ),
      iterative = TRUE,
      verbose = NULL,
      prev_shapr_object = e_init_object,
      seed = NULL,
    ),
    "output_lm_numeric_independence_cont_est_object"
  )

  # Testing equality with the object being run in one go
  expect_equal(e_cont_est_object, full)


  # Same as above but using the saving_path instead of the shapr object itself #
  set.seed(123)
  e_init_path <- explain(
    testing = FALSE,
    model = model_lm_numeric,
    x_explain = x_explain_numeric,
    x_train = x_train_numeric,
    approach = "independence",
    phi0 = p0,
    iterative_args = list(
      initial_n_coalitions = 10,
      convergence_tol = 0.001,
      n_coal_next_iter_factor_vec = rep(10^(-5), 10),
      max_iter = 5
    ),
    extra_computation_args = list(
      paired_shap_sampling = FALSE
    ),
    iterative = TRUE,
    seed = NULL,
    verbose = NULL
  )

  # Continue estimation from the init object
  expect_snapshot_rds(
    e_cont_est_path <- explain(
      testing = TRUE,
      model = model_lm_numeric,
      x_explain = x_explain_numeric,
      x_train = x_train_numeric,
      approach = "independence",
      phi0 = p0,
      iterative_args = list(
        initial_n_coalitions = 10,
        convergence_tol = 0.001,
        n_coal_next_iter_factor_vec = rep(10^(-5), 10),
        max_iter = 8
      ),
      extra_computation_args = list(
        paired_shap_sampling = FALSE
      ),
      iterative = TRUE,
      verbose = NULL,
      prev_shapr_object = e_init_path$saving_path,
      seed = NULL
    ),
    "output_lm_numeric_independence_cont_est_path"
  )

  # Testing equality with the object being run in one go
  expect_equal(e_cont_est_path, full)
})


# Just checking that internal$output$dt_samp_for_vS  works for iterative
test_that("output_lm_numeric_independence_keep_samp_for_vS", {
  expect_snapshot_rds(
    (out <- explain(
      testing = TRUE,
      model = model_lm_numeric,
      x_explain = x_explain_numeric,
      x_train = x_train_numeric,
      approach = "independence",
      phi0 = p0,
      seed = 1,
      output_args = list(keep_samp_for_vS = TRUE),
      iterative = TRUE
    )),
    "output_lm_numeric_independence_keep_samp_for_vS"
  )

  expect_false(is.null(out$internal$output$dt_samp_for_vS))
})


test_that("output_verbose_suppressMessages", {
  # Test that the verbose argument works with suppressMessages
  expect_silent({
    suppressMessages({
      ex <- explain(
        testing = TRUE,
        model = model_lm_numeric,
        x_explain = x_explain_numeric,
        x_train = x_train_numeric,
        approach = "gaussian",
        phi0 = p0,
        seed = 1,
        iterative = TRUE,
        verbose = c("basic", "convergence", "shapley", "vS_details")
      )
    })
  })
})

test_that("output_verbose_NULL", {
  # Test that the verbose argument works with suppressMessages
  expect_silent({
    ex <- explain(
      testing = TRUE,
      model = model_lm_numeric,
      x_explain = x_explain_numeric,
      x_train = x_train_numeric,
      approach = "gaussian",
      phi0 = p0,
      seed = 1,
      iterative = TRUE,
      verbose = NULL
    )
  })
})


test_that("prev_shapr_object continues with the settings and data of the previous run", {
  # Without testing = TRUE, which removes the data fingerprint
  run <- function(x_explain = x_explain_numeric, x_train = x_train_numeric, verbose = NULL, ...) {
    explain(
      model = model_lm_numeric, x_explain = x_explain, x_train = x_train, approach = "gaussian",
      phi0 = p0, seed = 1, iterative = TRUE, verbose = verbose, ...
    )
  }
  iterative_args <- list(initial_n_coalitions = 6, fixed_n_coalitions_per_iter = 4, convergence_tol = 1e-10)
  ex_init <- run(
    n_MC_samples = 50, gaussian.mu = rep(1, 5), extra_computation_args = list(paired_shap_sampling = FALSE),
    iterative_args = c(iterative_args, max_iter = 1)
  )
  cont <- function(...) run(prev_shapr_object = ex_init, iterative_args = c(iterative_args, max_iter = 2), ...)

  # The settings of ex_init are used, and other values given in this call are ignored with a message
  messages <- testthat::capture_messages(
    ex_cont <- cont(
      n_MC_samples = 100, gaussian.mu = rep(0, 5), extra_computation_args = list(paired_shap_sampling = TRUE),
      verbose = "basic"
    )
  )
  expect_true(any(grepl("n_MC_samples.*extra_computation_args\\$paired_shap_sampling.*gaussian.mu", messages)))
  expect_equal(ex_cont$internal$parameters$n_MC_samples, 50)
  expect_equal(ex_cont$internal$parameters$gaussian.mu, rep(1, 5))
  expect_false(ex_cont$internal$parameters$extra_computation_args$paired_shap_sampling)
  expect_length(ex_cont$internal$iter_list, 2)

  # Only the arguments given in this call are named
  messages <- testthat::capture_messages(cont(verbose = "basic"))
  expect_false(any(grepl("so its values are used", messages)))

  # The v(S) list of ex_init is stored without the samples, so keep_samp_for_vS is restored too
  messages <- testthat::capture_messages(
    ex_keep <- cont(output_args = list(keep_samp_for_vS = TRUE), verbose = "basic")
  )
  expect_true(any(grepl("output_args\\$keep_samp_for_vS", messages)))
  expect_false(ex_keep$internal$parameters$output_args$keep_samp_for_vS)

  # Objects saved by older versions lack some settings and the data fingerprint
  ex_old <- ex_init
  ex_old$internal$parameters[c("scope", "data_fingerprint")] <- NULL
  ex_old$internal$parameters$extra_computation_args$semi_deterministic_sampling <- NULL
  expect_length(run(prev_shapr_object = ex_old, iterative_args = c(iterative_args, max_iter = 2))$internal$iter_list, 2)

  # Data of the same size but with other values are detected through the data fingerprint
  x_explain_other <- x_explain_numeric
  x_explain_other$Temp <- rev(x_explain_other$Temp)
  expect_error(
    run(prev_shapr_object = ex_init, x_explain = x_explain_other),
    "The data differ from those used for"
  )


  # The saved coalitions refer to the features by position, so the columns must be in the same order
  expect_error(
    run(prev_shapr_object = ex_init, x_explain = rev(x_explain_numeric), x_train = rev(x_train_numeric)),
    "The data differ from those used for"
  )
})

test_that("prev_shapr_object accepts repeated model objects as approach-specific arguments", {
  skip_if_not_installed("parsnip")
  run <- function(...) {
    explain(
      model = model_lm_numeric, x_explain = x_explain_numeric, x_train = x_train_numeric,
      approach = "regression_separate", regression.model = parsnip::linear_reg(), phi0 = p0, seed = 1,
      iterative = TRUE, verbose = NULL, ...
    )
  }
  iterative_args <- list(initial_n_coalitions = 6, fixed_n_coalitions_per_iter = 4, convergence_tol = 1e-10)
  ex_init <- run(iterative_args = c(iterative_args, max_iter = 1))
  ex_cont <- run(prev_shapr_object = ex_init, iterative_args = c(iterative_args, max_iter = 2))
  expect_length(ex_cont$internal$iter_list, 2)
})

test_that("prev_shapr_object continues forecast explanations with their groups", {
  run <- function(...) {
    explain_forecast(
      model = model_forecast_ARIMA_temp, y = data_arima[1:150, "Temp"], xreg = data_arima[, "Wind"],
      train_idx = 2:148, explain_idx = 149:150, explain_y_lags = 2, explain_xreg_lags = 2, horizon = 2,
      approach = "empirical", phi0 = p0_ar[1:2], seed = 1, verbose = NULL, ...
    )
  }
  group <- list(Temp = c("Temp.1", "Temp.2"), Wind = c("Wind.1", "Wind.2"), Wind_F = c("Wind.F1", "Wind.F2"))
  ex_init <- run(group_lags = FALSE, group = group, max_n_coalitions = 4)

  # group_lags and the group as given are restored
  ex_cont <- run(max_n_coalitions = 8, prev_shapr_object = ex_init)
  expect_false(ex_cont$internal$parameters$group_lags)
  expect_equal(ex_cont$internal$parameters$forecast_group, group)
  expect_length(ex_cont$internal$iter_list, 2)

  # Objects saved before the group as given was stored need the same group again
  ex_old <- ex_init
  ex_old$internal$parameters[c("forecast_group", "data_fingerprint")] <- NULL
  expect_length(run(group = group, max_n_coalitions = 8, prev_shapr_object = ex_old)$internal$iter_list, 2)
  expect_error(run(max_n_coalitions = 8, prev_shapr_object = ex_old), "The groups differ from those used for")

  # Without a group, a group given when continuing is ignored
  ex_no_group <- run(group_lags = FALSE, max_n_coalitions = 4)
  ex_cont <- run(group = group, max_n_coalitions = 20, prev_shapr_object = ex_no_group)
  expect_null(ex_cont$internal$parameters$forecast_group)
  expect_equal(ex_cont$internal$parameters$shap_names, ex_no_group$internal$parameters$shap_names)
})

test_that("prev_shapr_object checks the forecast histories", {
  # The model uses y[18] and y[19], which are not among the features
  run <- function(y = data_arima$Temp, ...) {
    explain_forecast(
      model = model_arima_temp, y = y, xreg = data_arima[, "Wind"], train_idx = 5:10, explain_idx = 20,
      explain_y_lags = 1, explain_xreg_lags = 1, horizon = 2, approach = "independence", phi0 = p0_ar[1:2],
      seed = 1, verbose = NULL, max_n_coalitions = 6, iterative = FALSE, ...
    )
  }
  ex_init <- run()
  y_other <- data_arima$Temp
  y_other[19] <- y_other[19] + 10
  expect_error(run(y = y_other, prev_shapr_object = ex_init), "The data differ from those used for")
})

test_that("direct continuation respects the coalition budget and compute_sd", {
  run <- function(iterative = FALSE, ...) {
    explain(
      model = model_lm_numeric, x_explain = x_explain_numeric, x_train = x_train_numeric,
      approach = "gaussian", phi0 = p0, seed = 1, iterative = iterative, verbose = NULL, ...
    )
  }
  n_coalitions_cont <- function(prev, max_n_coalitions) {
    ex <- run(max_n_coalitions = max_n_coalitions, prev_shapr_object = prev)
    return(ex$internal$iter_list[[2]]$n_coalitions)
  }
  ex_init <- run(max_n_coalitions = 10)
  expect_equal(n_coalitions_cont(ex_init, 20), 20)
  expect_equal(n_coalitions_cont(ex_init, 21), 20) # Rounded down to an even number with paired sampling
  ex_exact <- run(max_n_coalitions = 31, prev_shapr_object = ex_init)
  expect_equal(nrow(ex_exact$internal$objects$X), 32)
  expect_error(run(prev_shapr_object = ex_exact, iterative = TRUE), "All coalitions estimated")
  expect_error(n_coalitions_cont(ex_init, 10), "Maximum number of coalitions reached")

  ex_unpaired <- run(max_n_coalitions = 11, extra_computation_args = list(paired_shap_sampling = FALSE))
  expect_equal(n_coalitions_cont(ex_unpaired, 15), 15)

  ex_no_sd <- run(max_n_coalitions = 16, prev_shapr_object = ex_init, extra_computation_args = list(compute_sd = FALSE))
  expect_true(all(ex_no_sd$shapley_values_sd[, -"explain_id"] == 0))
  expect_error(run(prev_shapr_object = ex_no_sd, iterative = TRUE), "did not compute standard deviations")

  # The previous zeros are not evidence of convergence. A direct step can also turn estimation of SDs back on.
  ex_cont <- run(max_n_coalitions = 20, prev_shapr_object = ex_no_sd, iterative_args = list(convergence_tol = 1))
  expect_equal(nrow(ex_cont$internal$objects$X), 20)
  expect_true(any(ex_cont$shapley_values_sd[, -"explain_id"] > 0))
})

test_that("prev_shapr_object rejects explanations that do not support iteration", {
  run <- function(...) {
    explain(
      model = model_lm_numeric, x_explain = x_explain_numeric, x_train = x_train_numeric,
      approach = "gaussian", phi0 = p0, seed = 1, verbose = NULL, ...
    )
  }
  ex_asym <- run(n_MC_samples = 10, asymmetric = TRUE, causal_ordering = list(1:2, 3:5))
  expect_error(run(prev_shapr_object = ex_asym), "cannot be continued")

  # Check the saved approach, not the new call's approach, without requiring torch or fitting a surrogate.
  prev <- run(n_MC_samples = 10, max_n_coalitions = 10)
  prev$internal$parameters$approach <- "regression_surrogate"
  expect_error(run(prev_shapr_object = prev), "regression_surrogate.*cannot be continued")
  prev$internal$parameters$approach <- c("gaussian", "vaeac", "vaeac", "empirical")
  expect_error(run(prev_shapr_object = prev), "vaeac.*cannot be continued")
})

test_that("odd max_n_coalitions works with paired sampling", {
  # Paired sampling needs an even number of coalitions, so an odd max_n_coalitions is rounded down
  ex_non_iter <- explain(
    testing = TRUE,
    model = model_lm_numeric,
    x_explain = x_explain_numeric,
    x_train = x_train_numeric,
    approach = "independence",
    phi0 = p0,
    seed = 1,
    max_n_coalitions = 11,
    iterative = FALSE,
    verbose = NULL
  )
  expect_equal(ex_non_iter$internal$iter_list[[1]]$X[, .N], 10)

  # Before, the iterations repeated 18 coalitions until max_iter or overshot the maximum.
  # Given inside iterative_args, as that value is the one used by the iterative procedure.
  ex_iter <- explain(
    testing = TRUE,
    model = model_lm_numeric,
    x_explain = x_explain_numeric,
    x_train = x_train_numeric,
    approach = "independence",
    phi0 = p0,
    seed = 1,
    iterative_args = list(
      max_n_coalitions = 19, initial_n_coalitions = 10, fixed_n_coalitions_per_iter = 4, convergence_tol = 1e-10
    ),
    iterative = TRUE,
    verbose = NULL
  )
  expect_equal(sapply(ex_iter$internal$iter_list, function(x) x$X[, .N]), c(10, 14, 18))
})

test_that("an odd max_n_coalitions is rounded up if rounding down would go below the minimum", {
  # 4 groups have a minimum of min(10, 4 + 1) = 5 coalitions, so 4 would be too few
  for (max_n in c(3, 5)) {
    ex <- explain(
      testing = TRUE,
      model = model_lm_numeric,
      x_explain = x_explain_numeric,
      x_train = x_train_numeric,
      approach = "independence",
      phi0 = p0,
      seed = 1,
      group = list(A = c("Solar.R", "Wind"), B = "Temp", C = "Month", D = "Day"),
      max_n_coalitions = max_n,
      iterative = FALSE,
      verbose = NULL
    )
    expect_equal(ex$internal$iter_list[[1]]$X[, .N], 6)
  }
})

test_that("short iteration factor vectors reuse the last element, including on continuation", {
  run <- function(...) {
    explain(
      model = model_lm_numeric, x_explain = x_explain_numeric, x_train = x_train_numeric,
      approach = "independence", phi0 = p0, seed = 1, iterative = TRUE, verbose = NULL, ...
    )
  }
  ex <- run(iterative_args = list(
    initial_n_coalitions = 6, convergence_tol = 1e-10, n_coal_next_iter_factor_vec = c(0.1, 0.2), max_iter = 4
  ))
  expect_equal(sapply(ex$internal$iter_list, `[[`, "n_coal_next_iter_factor"), c(0.1, 0.2, 0.2, 0.2))

  # After 16 coalitions, add half of the remaining 16. The initial budget no longer applies.
  ex_cont <- run(prev_shapr_object = ex, iterative_args = list(
    initial_n_coalitions = 32, convergence_tol = 1e-10, n_coal_next_iter_factor_vec = c(0.1, 0.5), max_iter = 5
  ))
  expect_equal(nrow(ex_cont$internal$objects$X), 24)
  expect_true(any(ex_cont$shapley_values_sd[, -"explain_id"] > 0))
})

test_that("compute_sd = FALSE is rejected for iterative estimation", {
  expect_error(
    explain(
      testing = TRUE,
      model = model_lm_numeric,
      x_explain = x_explain_numeric,
      x_train = x_train_numeric,
      approach = "independence",
      phi0 = p0,
      seed = 1,
      iterative = TRUE,
      extra_computation_args = list(compute_sd = FALSE),
      verbose = NULL
    ),
    "cannot be used with `iterative = TRUE`"
  )
})

test_that("the default initial_n_coalitions uses the number of groups", {
  # 7 groups of 3 features: basing the default on the 21 features gave all 2^7 = 128 coalitions
  internal <- list(parameters = list(iterative = TRUE, n_features = 21, n_shapley_values = 7, max_n_coalitions = 128))
  expect_equal(get_iterative_args_default(internal)$initial_n_coalitions, 13)
})
