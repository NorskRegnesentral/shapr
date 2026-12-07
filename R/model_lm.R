#' @rdname predict_model
#' @export
predict_model.lm <- function(x, newdata, ...) {
  if (!requireNamespace("stats", quietly = TRUE)) {
    cli::cli_abort("The {.pkg stats} package is required for predicting stats models.")
  }

  predict(x, as.data.frame(newdata))
}

#' @rdname get_model_specs
#' @export
get_model_specs.lm <- function(x) {
  model_checker(x) # Checking if the model is supported

  return(get_formula_model_specs(x))
}

#' Get the Feature Specifications of a Formula-Based Model
#'
#' Shared by [get_model_specs()] for `lm`, `glm` and `gam` models.
#'
#' @param x A fitted model with a formula, `terms` with a `dataClasses` attribute, and `xlevels`.
#'
#' @details
#' The labels are the variables in the formula. A variable used only inside a transformation
#' (e.g. `log(x)`, `I(x^2)`, `factor(x)` or `s(x)`) has no class of its own in the model,
#' so its class is `NA`, and shapr then uses the class and factor levels from the data.
#'
#' @return A list with the elements `labels`, `classes` and `factor_levels`.
#'
#' @keywords internal
get_formula_model_specs <- function(x) {
  labels <- all.vars(formula(x))[-1]
  data_classes <- attr(x$terms, "dataClasses")
  xlevels <- x$xlevels[intersect(names(x$xlevels), labels)]

  feature_specs <- list()
  feature_specs$labels <- labels
  feature_specs$classes <- setNames(unname(data_classes[labels]), labels)
  feature_specs$factor_levels <- setNames(vector("list", length(labels)), labels)
  feature_specs$factor_levels[names(xlevels)] <- xlevels

  return(feature_specs)
}


#' @rdname model_checker
#' @export
model_checker.lm <- function(x) {
  NULL
}
