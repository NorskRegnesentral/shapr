#' @rdname predict_model
#' @export
predict_model.glm <- function(x, newdata, ...) {
  if (!requireNamespace("stats", quietly = TRUE)) {
    cli::cli_abort("The {.pkg stats} package is required for predicting stats models.")
  }

  if (x$family[[1]] == "binomial") {
    predict(x, as.data.frame(newdata), type = "response")
  } else {
    predict(x, as.data.frame(newdata))
  }
}

#' @rdname get_model_specs
#' @export
get_model_specs.glm <- function(x) {
  model_checker(x) # Checking if the model is supported

  return(get_formula_model_specs(x))
}

#' @rdname model_checker
#' @export
model_checker.glm <- function(x) {
  NULL
}
