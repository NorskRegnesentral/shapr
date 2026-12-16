#' @rdname predict_model
#' @export
predict_model.gam <- function(x, newdata, ...) {
  if (!requireNamespace("mgcv", quietly = TRUE)) {
    cli::cli_abort("The {.pkg mgcv} package is required for predicting `gam` models.")
  }

  # These families have no single response-scale score per row from the features alone: Cox PH needs an evaluation
  # time, gfam needs a family index, and ocat and multinom give one column per category. Use the link scale instead.
  link_family_prefixes <- c("Cox PH", "Ordered Categorical", "multinom", "gfam")
  link_family <- any(startsWith(x$family$family, link_family_prefixes))
  type <- if (link_family) "link" else "response"
  as.vector(predict(x, as.data.frame(newdata), type = type))
}

#' @rdname get_model_specs
#' @export
get_model_specs.gam <- function(x) {
  model_checker(x) # Checking if the model is supported

  return(get_formula_model_specs(x))
}

#' @rdname model_checker
#' @export
model_checker.gam <- function(x) {
  NULL
}

#' @rdname predict_model
#' @export
predict_model.bam <- function(x, newdata, ...) {
  predict_model.gam(x, newdata, ...)
}

#' @rdname get_model_specs
#' @export
get_model_specs.bam <- function(x) {
  get_model_specs.gam(x)
}
