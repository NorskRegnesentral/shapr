#' @rdname predict_model
#' @export
predict_model.glm <- function(x, newdata, ...) {
  if (!requireNamespace("stats", quietly = TRUE)) {
    cli::cli_abort("The {.pkg stats} package is required for predicting stats models.")
  }

  predict(x, as.data.frame(newdata), type = "response")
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

#' @rdname predict_model
#' @export
predict_model.negbin <- function(x, newdata, ...) {
  predict_model.glm(x, newdata, ...)
}

#' @rdname get_model_specs
#' @export
get_model_specs.negbin <- function(x) {
  get_model_specs.glm(x)
}
