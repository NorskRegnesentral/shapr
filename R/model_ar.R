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
  # predict.ar() needs a nonempty series, also for AR(0) models
  ar_order <- x$order
  window_length <- max(ar_order, 1)
  # Count the predictions from the rows of newdata, except for the table without columns or rows that shapr passes
  # when there are no y or xreg lags
  is_empty_placeholder <- ncol(newdata) == 0 && nrow(newdata) == 0 && !is.null(explain_idx)
  n_pred <- if (is_empty_placeholder) length(explain_idx) else nrow(newdata)
  # The history is only needed when there is something to predict
  use_history <- n_y_lags < window_length && n_pred > 0
  if (!is.null(y) && !is.null(explain_idx)) {
    n_obs <- NROW(y)
    if (!is.numeric(explain_idx) || any(!is.finite(explain_idx)) || any(explain_idx != round(explain_idx)) ||
      any(explain_idx < 1) || any(explain_idx > n_obs)) {
      cli::cli_abort(paste(
        "{.arg explain_idx} must contain positive whole numbers no larger than the number of observations in",
        "{.arg y} ({n_obs})."
      ))
    }
  }
  if (use_history) {
    if (is.null(y) || is.null(explain_idx)) {
      cli::cli_abort(c(
        "{.arg y} and {.arg explain_idx} are required when {.arg newdata} has fewer lags than the AR order.",
        "i" = "{.arg newdata} has {n_y_lags} lag{?s}, but the AR order is {ar_order}."
      ))
    }
    if (nrow(newdata) > 0 && length(explain_idx) != nrow(newdata)) {
      cli::cli_abort("{.arg explain_idx} must have one value per row of {.arg newdata}.")
    }
    if (any(explain_idx < window_length)) {
      cli::cli_abort(c(
        "{.arg explain_idx} must be at least {window_length} when {.arg newdata} has fewer lags than the AR order.",
        "i" = "Otherwise there are too few observations before {.arg explain_idx} to forecast from."
      ))
    }
    y <- as.matrix(y)[, 1]
  }

  pred_matrix <- t(vapply(seq_len(n_pred), function(i) {
    y_hist <- if (n_y_lags > 0) rev(y_lags[i, ]) else numeric(0)
    if (use_history) {
      # Only the last ar_order observations affect the forecast
      y_window <- y[seq.int(explain_idx[i] - window_length + 1, explain_idx[i])]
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
  if (x$order == 0) {
    cli::cli_abort(c(
      "The {.cls ar} model has order 0, so its forecasts do not depend on the lags of {.arg y}.",
      "i" = "There is nothing to explain."
    ))
  }
  return(NULL)
}
