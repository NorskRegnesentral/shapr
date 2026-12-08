#' Get predict_model function
#'
#' @inheritParams default_doc_internal
#' @keywords internal
get_predict_model <- function(predict_model, model) {
  # Check that predict_model is a proper function (R + Python)
  # Extract natively supported functions for predict_model if they exist and are not passed (R only)
  # Check that predict_model provides the right output format (R and Python)
  # Return the predict_model to use subsequently (R only)

  supported_models <- get_supported_models()

  model_class0 <- get_native_model_class(model, supported_models[predict_model == TRUE, model_class])

  # Check predict_model
  if (!(is.function(predict_model)) &&
    !(is.null(predict_model))) {
    cli::cli_abort("`predict_model` must be NULL or a function.")
  }

  # Get native predict_model if not passed and available
  if (is.null(predict_model)) {
    if (!is.na(model_class0)) {
      # Check that the model is supported, also when get_model_specs is skipped (NA) or user-supplied.
      # Only classes with their own checker are checked, as e.g. a user-defined predict_model.my_model()
      # has no checker and would otherwise get the error of model_checker.default()
      has_checker <- vapply(class(model), function(cl) {
        !is.null(utils::getS3method("model_checker", cl, optional = TRUE))
      }, logical(1))
      if (any(has_checker)) model_checker(model)
      predict_model <- get(paste0("predict_model.", model_class0))
      if (model_class0 != class(model)[1]) {
        attr(predict_model, "inherited_from") <- model_class0 # Used to explain errors in test_predict_model()
      }
    } else {
      cli::cli_abort(
        paste0(
          "You passed a model to {.fn shapr::explain} that is not natively supported ",
          "and did not supply a 'predict_model' function to {.fn shapr::explain}. ",
          "See the documentation of {.fn shapr::explain} or the ",
          "{.vignette shapr::general_usage} vignette for more information on how to run shapr with custom models."
        )
      )
    }
  }
  return(predict_model)
}

#' Model testing function
#'
#' @inheritParams default_doc_internal
#' @keywords internal
test_predict_model <- function(x_test, predict_model, model, internal) {
  # Test prediction with sample data
  if (!is.null(internal$parameters$type) && internal$parameters$type == "forecast") {
    tmp <- tryCatch(predict_model(
      x = model,
      newdata = x_test[, .SD, .SDcols = seq_len(internal$data$n_endo), drop = FALSE],
      newreg = x_test[, .SD,
        .SDcols = seq_len(ncol(x_test) - internal$data$n_endo) + internal$data$n_endo,
        drop = FALSE
      ],
      horizon = internal$parameters$horizon,
      explain_idx = rep(internal$parameters$explain_idx[1], 2),
      y = internal$data$y,
      xreg = internal$data$xreg,
      explain_lags = internal$parameters$explain_lags,
    ), error = errorfun)
  } else {
    tmp <- tryCatch(predict_model(model, x_test), error = errorfun)
  }
  if (class(tmp)[1] == "error") {
    cli::cli_abort(paste0(
      "The predict_model function for class `", class(model)[1], "` is invalid. ",
      "See the 'Advanced usage' section of ",
      "{.vignette shapr::general_usage} vignette ",
      "for more information on running shapr with custom models. ",
      "A basic function test threw the following error: ", as.character(tmp[[1]]),
      inherited_predict_model_hint(predict_model, model)
    ))
  }


  if (!((all(sapply(tmp, is.numeric))) &&
    (length(tmp) == 2 || (!is.null(dim(tmp)) && nrow(tmp) == 2 && ncol(tmp) == internal$parameters$output_size)))) {
    cli::cli_abort(
      paste0(
        "The predict_model function for class `", class(model)[1],
        "` does not return a numeric output of the desired length ",
        "for single output models or a data.table of the correct ",
        "dimensions for a multiple output model. ",
        "See the 'Advanced usage' section of ",
        "{.vignette shapr::general_usage} vignette ",
        "for more information on running shapr with custom models."
      )
    )
  }
}

#' Get the Natively Supported Class of a Model
#'
#' Uses the first supported class, so subclasses (e.g. `bam` from `gam`, `negbin` from `glm`) are supported.
#'
#' @param model A model object.
#' @param supported_classes Character vector. The classes with a native method.
#'
#' @return The class whose native method to use, or `NA` if the model is not natively supported.
#' Multi-response `lm` models (`mlm`) are not supported, as the `lm` methods assume a single response,
#' and `fc_model` only covers ARIMA models from the `forecast` package (not e.g. `forecast::ets()`).
#'
#' @keywords internal
get_native_model_class <- function(model, supported_classes) {
  model_class <- intersect(class(model), supported_classes)[1]
  if (inherits(model, "mlm") || (identical(model_class, "fc_model") && !inherits(model, "Arima"))) {
    model_class <- NA_character_
  }
  return(model_class)
}

#' Explain That a Parent Class's predict_model Was Used
#'
#' @param predict_model Function. The predict_model in use.
#' @param model A model object.
#'
#' @return A sentence for an error message, or an empty string if `predict_model` is not inherited from a parent
#' class of `model`.
#'
#' @keywords internal
inherited_predict_model_hint <- function(predict_model, model) {
  parent_class <- attr(predict_model, "inherited_from")
  if (is.null(parent_class)) {
    return("")
  }
  return(paste0(
    " Note: shapr used its `predict_model` method for class `", parent_class, "`, which `", class(model)[1],
    "` inherits from. Supply your own `predict_model` if that method does not work for this model."
  ))
}
