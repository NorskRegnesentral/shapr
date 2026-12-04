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

test_that("exact asymmetric Shapley values follow the definition for partial causal orderings", {
  # Reference weights from the permutation definition (as in weight_matrix_permutation() from PR #474):
  # average the marginal contributions over all orderings of the features that respect the causal ordering
  all_permutations <- function(v) {
    if (length(v) <= 1) {
      return(list(v))
    }
    unlist(lapply(seq_along(v), function(i) lapply(all_permutations(v[-i]), function(p) c(v[i], p))), FALSE)
  }
  valid_permutations <- function(causal_ordering) {
    component_of <- rep(seq_along(causal_ordering), lengths(causal_ordering))[order(unlist(causal_ordering))]
    perms <- all_permutations(seq_along(component_of))
    perms[!vapply(perms, function(p) is.unsorted(component_of[p]), logical(1))]
  }
  weight_matrix_permutation <- function(causal_ordering, coalitions) {
    keys <- vapply(coalitions, function(x) paste(sort(x), collapse = " "), character(1))
    m <- length(unlist(causal_ordering))
    perms <- valid_permutations(causal_ordering)
    W <- matrix(0, m + 1, length(coalitions))
    W[1, keys == ""] <- 1
    for (perm in perms) {
      for (j in seq_len(m)) {
        before <- perm[seq_len(which(perm == j) - 1)]
        id_with <- match(paste(sort(c(before, j)), collapse = " "), keys)
        id_without <- match(paste(sort(before), collapse = " "), keys)
        W[j + 1, id_with] <- W[j + 1, id_with] + 1 / length(perms)
        W[j + 1, id_without] <- W[j + 1, id_without] - 1 / length(perms)
      }
    }
    W
  }

  for (causal_ordering in list(list(1, 2:3, 4), list(1:2, 3:4), list(c(3, 1), 2, c(5, 4, 6)), list(1:4))) {
    coalitions <- get_valid_causal_coalitions(causal_ordering)
    X <- data.table::data.table(coalitions = coalitions)
    expect_equal(
      weight_matrix_asymmetric(X, causal_ordering),
      weight_matrix_permutation(causal_ordering, coalitions)
    )
  }

  # In explain(): with a partial causal ordering and interactions within a component, the first and last
  # features must get their exact marginal contributions
  model_interaction <- lm(Ozone ~ Solar.R * Wind * Temp + Month, data = data_complete)
  x_var <- c("Solar.R", "Wind", "Temp", "Month")
  explanation <- explain(
    testing = TRUE,
    model = model_interaction,
    x_explain = x_explain_numeric[, ..x_var],
    x_train = x_train_numeric[, ..x_var],
    approach = "gaussian",
    phi0 = p0,
    seed = 1,
    n_MC_samples = 100,
    asymmetric = TRUE,
    causal_ordering = list(1, 2:3, 4),
    verbose = NULL
  )
  dt_vS <- explanation$internal$output$dt_vS
  X <- explanation$internal$iter_list[[length(explanation$internal$iter_list)]]$X
  coal <- vapply(X$coalitions, paste, character(1), collapse = " ")
  v <- function(s) unlist(dt_vS[match(s, coal), -"id_coalition"])
  expect_equal(unname(unlist(explanation$shapley_values_est[, Solar.R])), unname(v("1") - v("")))
  expect_equal(unname(unlist(explanation$shapley_values_est[, Month])), unname(v("1 2 3 4") - v("1 2 3")))
})
