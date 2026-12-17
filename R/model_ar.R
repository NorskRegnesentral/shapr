#' @rdname predict_model
#' @export
predict_model.ar <- function(x, newdata, newreg, horizon, explain_idx = NULL, y = NULL, explain_lags = NULL, ...) {
  newdata <- as.matrix(newdata)
  # With no lag columns, shapr passes a 0 x 0 table even when there are forecasts to make.
  n_pred <- if (nrow(newdata) == 0 && ncol(newdata) == 0) length(explain_idx) else nrow(newdata)
  n_y_lags <- if (is.null(explain_lags)) ncol(newdata) else explain_lags$y
  window_length <- max(x$order, 1L) # predict.ar() needs a nonempty series even for AR(0)

  if (!is.null(y) && !is.null(explain_idx)) {
    if (!is.numeric(explain_idx) || any(!is.finite(explain_idx)) || any(explain_idx != round(explain_idx)) ||
      any(explain_idx < 1 | explain_idx > NROW(y))) {
      cli::cli_abort("{.arg explain_idx} must contain positive whole numbers no larger than {NROW(y)}.")
    }
  }
  if (n_y_lags < window_length && n_pred > 0) {
    if (is.null(y) || is.null(explain_idx)) {
      cli::cli_abort("Supply {.arg y} and {.arg explain_idx} when {.arg newdata} has fewer lags than the AR order.")
    }
    if (length(explain_idx) != n_pred) {
      cli::cli_abort("{.arg explain_idx} must have one value per row of {.arg newdata}.")
    }
    if (any(explain_idx < window_length)) {
      cli::cli_abort("{.arg explain_idx} must be at least {window_length} to supply the missing AR lags.")
    }
    y <- as.matrix(y)[, 1]
  }

  # Use only the y lags in chronological order, ignoring any trailing xreg columns.
  lag_cols <- rev(seq_len(n_y_lags))
  prediction <- matrix(NA_real_, n_pred, horizon)
  for (i in seq_len(n_pred)) {
    history <- if (n_y_lags > 0) newdata[i, lag_cols] else numeric(0)
    if (n_y_lags < window_length) {
      first <- explain_idx[i] - window_length + 1
      last <- explain_idx[i] - n_y_lags
      history <- c(y[first:last], history)
    }
    prediction[i, ] <- stats::predict(x, history, n.ahead = horizon, se.fit = FALSE)
  }
  colnames(prediction) <- paste0("p_hat", seq_len(horizon))
  return(as.data.frame(prediction))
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
