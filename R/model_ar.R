#' @rdname predict_model
#' @export
predict_model.ar <- function(x, newdata, newreg, horizon, explain_idx, y, ...) {
  if (!requireNamespace("stats", quietly = TRUE)) {
    cli::cli_abort("The {.pkg stats} package is required for predicting stats models.")
  }

  # Replace the explained lags at the end of the observed series, so that lags beyond explain_y_lags
  # (when it is smaller than the AR order) keep their observed values, as in predict_model.Arima()
  newdata <- as.matrix(newdata)
  pred_matrix <- t(vapply(seq_len(nrow(newdata)), function(i) {
    y_hist <- y[seq_len(explain_idx[i])]
    y_hist[seq.int(length.out = ncol(newdata), to = length(y_hist))] <- rev(newdata[i, ])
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
