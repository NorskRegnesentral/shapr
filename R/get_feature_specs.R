#' Get feature specifications from the model
#'
#' @inheritParams explain
#' @keywords internal
get_feature_specs <- function(get_model_specs, model, predict_model = NULL) {
  # Check that get_model_specs is a proper function (R + Python)
  # Extract natively supported functions for get_model_specs if they exist and are not passed (R only)
  # Apply get_model_specs to model and check that it provides the right output format (R and Python)
  # Return feature_specs (R and py)

  model_class <- NULL # due to NSE

  supported_models <- get_supported_models()

  model_class0 <- get_native_model_class(model, supported_models[get_model_specs == TRUE, model_class])
  # With a custom predict_model, only use the specs of the model's own class, as the specs of a parent class
  # may not fit the model (e.g. rms::ols inherits from lm). The checks are then disabled, as before.
  if (!is.null(predict_model) && !identical(model_class0, class(model)[1])) model_class0 <- NA_character_
  # Likewise when the native predict_model comes from a subclass of the class with the specs, e.g. a user-defined
  # predict_model.foo() for a model of class c("foo", "lm"), as it may expect other features than the lm specs
  predict_class0 <- get_native_model_class(model, supported_models[predict_model == TRUE, model_class])
  if (is.null(predict_model) && !is.na(model_class0) && !is.na(predict_class0) &&
    match(predict_class0, class(model)) < match(model_class0, class(model))) {
    model_class0 <- NA_character_
  }

  # get_model_specs
  if (!is.function(get_model_specs) &&
    !is.null(get_model_specs) &&
    !is.na(get_model_specs)) {
    cli::cli_abort("`get_model_specs` must be NULL, NA, or a function.")
    # NA is used to avoid using internally defined get_model_specs where this is
    # defined and not valid for the specified model
  }

  # Get native get_model_specs if not passed and available
  inherited_specs <- FALSE
  if (is.null(get_model_specs)) {
    if (!is.na(model_class0)) {
      get_model_specs <- utils::getS3method("get_model_specs", model_class0)
      inherited_specs <- model_class0 != class(model)[1]
    } else {
      # The checks are disabled in the check_data function
    }
  }

  # Get feature_specs from the model object by get_model_specs(model)
  if (is.function(get_model_specs)) {
    # Tests the get_model_specs function
    feature_specs <- tryCatch(get_model_specs(model), error = errorfun)

    # The specs of a parent class may not fit the model (e.g. classes named by transformed terms), so then disable
    # the checks instead of giving an error. Unsupported model types are still caught by model_checker() in
    # get_predict_model().
    if (inherited_specs && !consistent_feature_specs(feature_specs)) {
      return(NULL)
    }

    if (class(feature_specs)[1] == "error") {
      cli::cli_abort(paste0(
        "The `get_model_specs` function for class `", class(model)[1], "` is invalid. ",
        "See the 'Advanced usage' section of ",
        "{.vignette shapr::general_usage} vignette ",
        "for more information on running shapr with custom models. ",
        "Note that `get_model_specs` is not required (can be set to NULL) ",
        "unless you require consistency checks between model and data. ",
        "A basic function test threw the following error: ", as.character(feature_specs[[1]])
      ))
    }

    if (!(is.list(feature_specs) &&
      length(feature_specs) == 3 &&
      all(names(feature_specs) == c("labels", "classes", "factor_levels")))) {
      cli::cli_abort(
        paste0(
          "The `get_model_specs` function for class `", class(model)[1],
          "` does not return a list of length 3 with elements \"labels\", \"classes\", and \"factor_levels\". ",
          "See the 'Advanced usage' section of ",
          "{.vignette shapr::general_usage} vignette ",
          "for more information on running shapr with custom models and the required output format of get_model_specs."
        )
      )
    }

    # Convert ordered factors to factors to avoid issues with the check_data function
    feature_specs$classes[feature_specs$classes == "ordered"] <- "factor"
  } else {
    feature_specs <- NULL
  }


  return(feature_specs)
}

#' Check That Feature Specifications Are Consistent
#'
#' @param feature_specs The output of a `get_model_specs` function.
#'
#' @return `TRUE` if `feature_specs` is a list with `labels`, `classes` and `factor_levels` that passes
#' `check_feature_specs()`, where `classes` and `factor_levels` are named by the labels.
#'
#' @keywords internal
consistent_feature_specs <- function(feature_specs) {
  is.list(feature_specs) && !inherits(feature_specs, "error") &&
    identical(names(feature_specs), c("labels", "classes", "factor_levels")) &&
    # The same requirements as in setup, which would otherwise abort instead of falling back to the data
    !inherits(tryCatch(check_feature_specs(feature_specs), error = function(e) e), "error") &&
    setequal(names(feature_specs$classes), feature_specs$labels) &&
    setequal(names(feature_specs$factor_levels), feature_specs$labels)
}
