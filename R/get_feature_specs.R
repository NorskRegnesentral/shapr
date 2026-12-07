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

  # Use the first supported class, so subclasses (e.g. bam from gam, negbin from glm) are supported.
  # Multi-response lm models (mlm) are not, as the lm methods assume a single response.
  model_class0 <- intersect(class(model), supported_models[get_model_specs == TRUE, model_class])[1]
  if (inherits(model, "mlm")) model_class0 <- NA_character_
  # With a custom predict_model, only use the specs of the model's own class, as the specs of a parent class
  # may not fit the model (e.g. rms::ols inherits from lm). The checks are then disabled, as before.
  if (!is.null(predict_model) && !identical(model_class0, class(model)[1])) model_class0 <- NA_character_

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
      get_model_specs <- get(paste0("get_model_specs.", model_class0))
      inherited_specs <- model_class0 != class(model)[1]
    } else {
      # The checks are disabled in the check_data function
    }
  }

  # Get feature_specs from the model object by get_model_specs(model)
  if (is.function(get_model_specs)) {
    # Tests the get_model_specs function
    feature_specs <- tryCatch(get_model_specs(model), error = errorfun)

    # The specs of a parent class may not fit the model, so then disable the checks instead of giving an error
    valid_specs <- is.list(feature_specs) && !inherits(feature_specs, "error") && length(feature_specs) == 3 &&
      all(names(feature_specs) == c("labels", "classes", "factor_levels"))
    if (inherited_specs && !valid_specs) {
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
