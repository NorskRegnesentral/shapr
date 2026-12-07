#' @rdname predict_model
#' @export
predict_model.workflow <- function(x, newdata, ...) {
  if (!requireNamespace("workflows", quietly = TRUE)) {
    cli::cli_abort("The {.pkg workflows} package is required for predicting `workflows` models.")
  }
  newdata <- as.data.frame(newdata)

  # shapr handles ordered factors as plain factors, but workflows require the fitted column types
  template <- x$pre$mold$blueprint$ptypes$predictors
  for (col in intersect(names(template)[vapply(template, is.ordered, logical(1))], names(newdata))) {
    newdata[[col]] <- factor(newdata[[col]], levels = levels(template[[col]]), ordered = TRUE)
  }

  predict(x, newdata)$.pred
}

#' @rdname get_model_specs
#' @export
get_model_specs.workflow <- function(x) {
  model_checker(x) # Checking if the model is supported

  # The blueprint's predictor prototype holds the original predictor columns, whether the workflow
  # uses a recipe, a formula or variables
  template <- x$pre$mold$blueprint$ptypes$predictors
  if (is.null(template)) {
    cli::cli_abort("The workflow must be fitted.")
  }

  feature_specs <- list()
  feature_specs$labels <- colnames(template)
  # vapply and lapply keep one element per feature, also for ordered factors (two classes) and for
  # factors with equal numbers of levels (where sapply would return a matrix)
  feature_specs$classes <- vapply(template, function(col) class(col)[1], character(1))
  feature_specs$classes[feature_specs$classes == "integer"] <- "numeric" # Integers to numerics, see `get_data_specs()`
  feature_specs$factor_levels <- lapply(template, levels)

  return(feature_specs)
}

#' @rdname model_checker
#' @export
model_checker.workflow <- function(x) {
  if (x$fit$actions$model$spec$mode != "regression") {
    cli::cli_abort("Only models with `mode = 'regression'` are supported.")
  }
  return(NULL)
}
