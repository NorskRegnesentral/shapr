#' @rdname predict_model
#' @export
predict_model.ar <- function(x, newdata, newreg, horizon, explain_idx = NULL, y = NULL, explain_lags = NULL, ...) {
  if (!requireNamespace("stats", quietly = TRUE)) {
    cli::cli_abort("The {.pkg stats} package is required for predicting stats models.")
  }

  # ar models have no regressors, so drop any xreg lag columns, which follow the y lags
  newdata <- as.matrix(newdata)
  n_y_lags <- if (is.null(explain_lags)) ncol(newdata) else explain_lags$y
  y_lags <- newdata[, seq_len(n_y_lags), drop = FALSE]

  # When explain_y_lags is smaller than the AR order, the older lags keep their observed values,
  # as in predict_model.Arima()
  ar_order <- x$order
  use_history <- n_y_lags < ar_order
  if (use_history) {
    if (is.null(y) || is.null(explain_idx)) {
      cli::cli_abort(c(
        "{.arg y} and {.arg explain_idx} are required when {.arg newdata} has fewer lags than the AR order.",
        "i" = "{.arg newdata} has {n_y_lags} lag{?s}, but the AR order is {ar_order}."
      ))
    }
    y <- as.matrix(y)[, 1]
  }

  pred_matrix <- t(vapply(seq_len(nrow(y_lags)), function(i) {
    y_hist <- rev(y_lags[i, ])
    if (use_history) {
      # Only the last ar_order observations affect the forecast
      y_window <- y[seq.int(max(1, explain_idx[i] - ar_order + 1), explain_idx[i])]
      y_window[seq.int(length.out = n_y_lags, to = length(y_window))] <- y_hist
      y_hist <- y_window
    }
    predict(x, y_hist, n.ahead = horizon, se.fit = FALSE)
  }, numeric(horizon)))
  if (horizon == 1) {
    pred_matrix <- matrix(pred_matrix, ncol = 1)
  }
  colnames(pred_matrix) <- paste0("p_hat", seq_len(horizon))
  as.data.frame(pred_matrix)
}

#' @rdname get_model_specs
#' @export
get_model_specs.ar <- function(x) {
  model_checker(x) # Checking if the model is supported

  feature_specs <- list()
  feature_specs$labels <- rep(NA, length(x$ar))
  m <- length(feature_specs$labels)

  feature_specs$classes <- rep("numeric", m)
  names(feature_specs$classes) <- feature_specs$labels
  feature_specs$factor_levels <- setNames(vector("list", m), feature_specs$labels)
  feature_specs$factor_levels[names(x$xlevels)] <- NULL

  return(feature_specs)
}

#' @rdname model_checker
#' @export
model_checker.ar <- function(x) {
  NULL
}
