# Test that all supported model classes work with explain/explain_forecast
# These are simple smoke tests to ensure upstream package changes don't break shapr

# lm model (stats - always available)
test_that("lm model works with explain", {
  # Fit model
  data_train <- cbind(Ozone = y_train_reg, x_train_reg)
  model <- lm(Ozone ~ ., data = data_train)

  # Run explain
  explanation <- explain(
    model = model,
    x_explain = x_explain_reg,
    x_train = x_train_reg,
    approach = "independence",
    phi0 = phi0_reg,
    seed = 123,
    verbose = NULL
  )

  # Basic checks
  expect_s3_class(explanation, "shapr")
  expect_equal(nrow(explanation$shapley_values_est), 2)
  expect_equal(ncol(explanation$shapley_values_est), 4) # 2 features + none
})


# glm model - regression (stats - always available)
test_that("glm model works with explain (gaussian)", {
  # Fit model
  data_train <- cbind(Ozone = y_train_reg, x_train_reg)
  model <- glm(Ozone ~ ., data = data_train, family = gaussian())

  # Run explain
  explanation <- explain(
    model = model,
    x_explain = x_explain_reg,
    x_train = x_train_reg,
    approach = "independence",
    phi0 = phi0_reg,
    seed = 123,
    verbose = NULL
  )

  # Basic checks
  expect_s3_class(explanation, "shapr")
  expect_equal(nrow(explanation$shapley_values_est), 2)
  expect_equal(ncol(explanation$shapley_values_est), 4)
})


# glm model - classification (stats - always available)
test_that("glm model works with explain (binomial)", {
  # Fit model
  data_train <- cbind(Ozone_binary = y_train_class, x_train_class)
  model <- glm(Ozone_binary ~ ., data = data_train, family = binomial())

  # Run explain
  explanation <- explain(
    model = model,
    x_explain = x_explain_class,
    x_train = x_train_class,
    approach = "independence",
    phi0 = phi0_class,
    seed = 123,
    verbose = NULL
  )

  # Basic checks
  expect_s3_class(explanation, "shapr")
  expect_equal(nrow(explanation$shapley_values_est), 2)
  expect_equal(ncol(explanation$shapley_values_est), 4)
})


# ar model (stats)
test_that("ar model works with explain_forecast", {
  skip_if_not_installed("forecast") # For prediction

  # Fit AR model
  model <- ar(y_ts, order.max = 2, method = "ols")
  model$n_ahead <- 1

  # Run explain_forecast
  explanation <- explain_forecast(
    model = model,
    y = y_ts,
    train_idx = train_idx_ts,
    explain_idx = explain_idx_ts,
    explain_y_lags = 2,
    horizon = 1,
    approach = "independence",
    phi0 = phi0_ts,
    seed = 123,
    group_lags = FALSE,
    verbose = NULL
  )

  # Basic checks
  expect_s3_class(explanation, "shapr")
  expect_equal(nrow(explanation$shapley_values_est), 2)
})

# Arima model (stats)
test_that("Arima (stats) model works with explain_forecast", {
  skip_if_not_installed("forecast") # For prediction

  # Fit AR model
  model <- arima(y_ts, order = c(2, 1, 0))
  model$n_ahead <- 1

  # Run explain_forecast
  explanation <- explain_forecast(
    model = model,
    y = y_ts,
    train_idx = train_idx_ts,
    explain_idx = explain_idx_ts,
    explain_y_lags = 2,
    horizon = 1,
    approach = "independence",
    phi0 = phi0_ts,
    seed = 123,
    group_lags = FALSE,
    verbose = NULL
  )

  # Basic checks
  expect_s3_class(explanation, "shapr")
  expect_equal(nrow(explanation$shapley_values_est), 2)
})

# Arima model (forecast)
test_that("Arima (forecast) model works with explain_forecast", {
  skip_if_not_installed("forecast")

  # Fit AR model
  model <- forecast::Arima(y_ts, order = c(2, 1, 0))
  model$n_ahead <- 1

  # Run explain_forecast
  explanation <- explain_forecast(
    model = model,
    y = y_ts,
    train_idx = train_idx_ts,
    explain_idx = explain_idx_ts,
    explain_y_lags = 2,
    horizon = 1,
    approach = "independence",
    phi0 = phi0_ts,
    seed = 123,
    group_lags = FALSE,
    verbose = NULL
  )

  # Basic checks
  expect_s3_class(explanation, "shapr")
  expect_equal(nrow(explanation$shapley_values_est), 2)
})

# ranger model - regression (conditional)
test_that("ranger model works with explain (regression)", {
  skip_if_not_installed("ranger")

  # Fit model
  data_train <- cbind(Ozone = y_train_reg, x_train_reg)
  model <- ranger::ranger(Ozone ~ ., data = data_train, num.trees = 50)

  # Run explain
  explanation <- explain(
    model = model,
    x_explain = x_explain_reg,
    x_train = x_train_reg,
    approach = "independence",
    phi0 = phi0_reg,
    seed = 123,
    verbose = NULL
  )

  # Basic checks
  expect_s3_class(explanation, "shapr")
  expect_equal(nrow(explanation$shapley_values_est), 2)
  expect_equal(ncol(explanation$shapley_values_est), 4)
})


# ranger model - classification (conditional)
test_that("ranger model works with explain (probability)", {
  skip_if_not_installed("ranger")

  # Fit model with probability = TRUE
  data_train <- cbind(Ozone_binary = y_train_class, x_train_class)
  model <- ranger::ranger(Ozone_binary ~ ., data = data_train, num.trees = 50, probability = TRUE)

  # Run explain
  explanation <- explain(
    model = model,
    x_explain = x_explain_class,
    x_train = x_train_class,
    approach = "independence",
    phi0 = phi0_class,
    seed = 123,
    verbose = NULL
  )

  # Basic checks
  expect_s3_class(explanation, "shapr")
  expect_equal(nrow(explanation$shapley_values_est), 2)
  expect_equal(ncol(explanation$shapley_values_est), 4)
})


# xgboost model - regression (conditional)
test_that("xgb.train model works with explain (regression)", {
  skip_if_not_installed("xgboost")

  # Fit model
  dtrain <- xgboost::xgb.DMatrix(x_train_reg, label = y_train_reg)
  model <- xgboost::xgb.train(
    data = dtrain,
    nrounds = 10,
    verbose = 0,
    params = list(
      objective = "reg:squarederror",
      verbosity = 0
    )
  )

  # Run explain
  explanation <- explain(
    model = model,
    x_explain = x_explain_reg,
    x_train = x_train_reg,
    approach = "independence",
    phi0 = phi0_reg,
    seed = 123,
    verbose = NULL
  )

  # Basic checks
  expect_s3_class(explanation, "shapr")
  expect_equal(nrow(explanation$shapley_values_est), 2)
  expect_equal(ncol(explanation$shapley_values_est), 4)
})


# xgboost model - classification (conditional)
test_that("xgb.train model works with explain (binary classification)", {
  skip_if_not_installed("xgboost")

  # Fit model
  dtrain <- xgboost::xgb.DMatrix(x_train_class, label = as.numeric(y_train_class) - 1)
  model <- xgboost::xgb.train(
    data = dtrain,
    nrounds = 10,
    params = list(
      objective = "binary:logistic", # equivalent to "binary:logistic"
      verbosity = 0
    )
  )

  # Run explain
  explanation <- explain(
    model = model,
    x_explain = x_explain_class,
    x_train = x_train_class,
    approach = "independence",
    phi0 = phi0_class,
    seed = 123,
    verbose = NULL
  )

  # Basic checks
  expect_s3_class(explanation, "shapr")
  expect_equal(nrow(explanation$shapley_values_est), 2)
  expect_equal(ncol(explanation$shapley_values_est), 4)
})


# xgboost wrapper - regression (conditional)
test_that("xgboost wrapper works with explain (regression)", {
  skip_if_not_installed("xgboost")

  # Fit model using xgboost() wrapper
  model <- xgboost::xgboost(
    x = x_train_reg,
    y = y_train_reg,
    nrounds = 10,
    verbosity = 0,
    objective = "reg:squarederror"
  )

  # Run explain
  explanation <- explain(
    model = model,
    x_explain = x_explain_reg,
    x_train = x_train_reg,
    approach = "independence",
    phi0 = phi0_reg,
    seed = 123,
    verbose = NULL
  )

  # Basic checks
  expect_s3_class(explanation, "shapr")
  expect_equal(nrow(explanation$shapley_values_est), 2)
  expect_equal(ncol(explanation$shapley_values_est), 4)
})


# xgboost wrapper - classification (conditional)
test_that("xgboost wrapper works with explain (binary classification)", {
  skip_if_not_installed("xgboost")

  # Fit model using xgboost() wrapper
  model <- xgboost::xgboost(
    x = x_train_class,
    y = y_train_class,
    nrounds = 10,
    verbosity = 0,
    objective = "binary:logistic"
  )

  # Run explain
  explanation <- explain(
    model = model,
    x_explain = x_explain_class,
    x_train = x_train_class,
    approach = "independence",
    phi0 = phi0_class,
    seed = 123,
    verbose = NULL
  )

  # Basic checks
  expect_s3_class(explanation, "shapr")
  expect_equal(nrow(explanation$shapley_values_est), 2)
  expect_equal(ncol(explanation$shapley_values_est), 4)
})


# mgcv gam model (conditional)
test_that("mgcv gam model works with explain", {
  skip_if_not_installed("mgcv")

  # Fit model
  data_train <- cbind(Ozone = y_train_reg, x_train_reg)
  model <- mgcv::gam(Ozone ~ s(Solar.R) + Wind, data = data_train)

  # Run explain
  explanation <- explain(
    model = model,
    x_explain = x_explain_reg,
    x_train = x_train_reg,
    approach = "independence",
    phi0 = phi0_reg,
    seed = 123,
    verbose = NULL
  )

  # Basic checks
  expect_s3_class(explanation, "shapr")
  expect_equal(nrow(explanation$shapley_values_est), 2)
  expect_equal(ncol(explanation$shapley_values_est), 4)
})


# workflows (tidymodels) model (conditional)
test_that("workflows model works with explain", {
  skip_if_not_installed("workflows")
  skip_if_not_installed("parsnip")
  skip_if_not_installed("recipes")

  # Build workflow
  data_train <- cbind(Ozone = y_train_reg, x_train_reg)
  recipe <- recipes::recipe(Ozone ~ ., data = data_train)
  lm_model <- parsnip::linear_reg() |>
    parsnip::set_engine("lm") |>
    parsnip::set_mode("regression")

  model <- workflows::workflow() |>
    workflows::add_recipe(recipe) |>
    workflows::add_model(lm_model) |>
    parsnip::fit(data = data_train)

  # Run explain
  explanation <- explain(
    model = model,
    x_explain = x_explain_reg,
    x_train = x_train_reg,
    approach = "independence",
    phi0 = phi0_reg,
    seed = 123,
    verbose = NULL
  )

  # Basic checks
  expect_s3_class(explanation, "shapr")
  expect_equal(nrow(explanation$shapley_values_est), 2)
  expect_equal(ncol(explanation$shapley_values_est), 4)
})

test_that("lm, glm and gam with transformed terms work with explain", {
  skip_if_not_installed("mgcv")
  data_train <- cbind(Ozone = y_train_reg, x_train_reg)
  models <- list(
    lm = lm(Ozone ~ log(Solar.R) + I(Wind^2), data = data_train),
    lm_raw_and_transformed = lm(Ozone ~ Solar.R + Wind + I(Wind^2), data = data_train),
    glm = glm(Ozone ~ log(Solar.R) + poly(Wind, 2), data = data_train),
    gam = mgcv::gam(Ozone ~ log(Solar.R) + s(Wind, k = 5), data = data_train)
  )
  for (model in models) {
    # Before, the model classes were named by term (e.g. log(Solar.R)), which gave an error
    explanation <- explain(
      model, x_explain_reg, x_train_reg,
      approach = "independence", phi0 = phi0_reg, seed = 123, verbose = NULL
    )
    expect_equal(unname(explanation$pred_explain), as.vector(predict(model, x_explain_reg)))
  }

  # A feature used only inside a transformation gets class NA, so the class from the data is used
  specs <- get_model_specs(models$lm)
  expect_equal(specs$labels, c("Solar.R", "Wind"))
  expect_equal(specs$classes, c(Solar.R = NA_character_, Wind = NA_character_))
})

test_that("factor() terms in lm give one factor level entry per feature", {
  data_train <- data.table::copy(data_reg)[1:30]
  data_train[, Month := as.character(Month)]
  model <- lm(Ozone ~ Wind + factor(Month), data = data_train)
  specs <- get_model_specs(model)
  expect_named(specs$factor_levels, c("Wind", "Month"))
  expect_named(specs$classes, c("Wind", "Month"))
})

test_that("workflows without a recipe and with factor features work with explain", {
  skip_if_not_installed("workflows")
  skip_if_not_installed("parsnip")
  skip_if_not_installed("recipes")

  data_fac <- data.table::copy(data_reg)[1:32]
  data_fac[, Month_o := factor(Month, ordered = TRUE)]
  data_fac[, Day_f := factor(Day %% 3)]
  data_fac[, Week_f := factor((Day %/% 10) %% 3)]
  data_train <- data_fac[1:30]
  lm_spec <- parsnip::linear_reg()
  recipe_workflow <- function(formula) {
    workflows::add_recipe(workflows::workflow(), recipes::recipe(formula, data = data_train))
  }

  cases <- list(
    formula = list(
      workflow = workflows::add_formula(workflows::workflow(), Ozone ~ Solar.R + Wind),
      x_var = c("Solar.R", "Wind")
    ),
    variables = list(
      workflow = workflows::add_variables(workflows::workflow(), outcomes = Ozone, predictors = c(Solar.R, Wind)),
      x_var = c("Solar.R", "Wind")
    ),
    # Before, the class of an ordered factor was c("ordered", "factor"), which gave a list of classes
    ordered_factor = list(
      workflow = recipe_workflow(Ozone ~ Wind + Month_o),
      x_var = c("Wind", "Month_o")
    ),
    # Before, factors with equal numbers of levels gave a matrix of factor levels
    equal_level_factors = list(
      workflow = recipe_workflow(Ozone ~ Day_f + Week_f),
      x_var = c("Day_f", "Week_f")
    )
  )
  for (case in cases) {
    model <- parsnip::fit(workflows::add_model(case$workflow, lm_spec), data = data_train)
    x_train <- data_train[, case$x_var, with = FALSE]
    x_explain <- data_fac[31:32, case$x_var, with = FALSE]
    explanation <- explain(
      model, x_explain, x_train,
      approach = "independence", phi0 = phi0_reg, seed = 123, verbose = NULL
    )
    expect_equal(unname(explanation$pred_explain), predict(model, x_explain)$.pred)
  }
})

test_that("glm and gam are explained on the response scale for all families", {
  skip_if_not_installed("mgcv")
  data_train <- cbind(Ozone = y_train_reg, x_train_reg)
  models <- list(
    glm = glm(Ozone ~ ., data = data_train, family = poisson()),
    gam = mgcv::gam(Ozone ~ s(Solar.R) + Wind, data = data_train, family = poisson())
  )
  for (model in models) {
    explanation <- explain(
      model, x_explain_reg, x_train_reg,
      approach = "independence", phi0 = phi0_reg, seed = 123, verbose = NULL
    )
    # Before, non-binomial families were explained on the link scale (log counts here)
    expect_equal(unname(explanation$pred_explain), as.vector(predict(model, x_explain_reg, type = "response")))
  }
})

test_that("ocat, Cox PH and multinom gams are explained on the link scale", {
  skip_if_not_installed("mgcv")
  data_train <- cbind(Ozone = y_train_reg, x_train_reg)
  data_train$Ozone_cat <- cut(data_train$Ozone, 3, labels = FALSE)
  data_train$Ozone_bin <- as.integer(data_train$Ozone_cat > 1)
  models <- list(
    # type = "response" gives one probability per category
    ocat = mgcv::gam(Ozone_cat ~ s(Solar.R) + Wind, data = data_train, family = mgcv::ocat(R = 3)),
    # type = "response" needs an evaluation time
    cox = mgcv::gam(Ozone ~ s(Solar.R) + Wind, data = data_train, family = mgcv::cox.ph()),
    # type = "response" gives two probabilities per row
    multinom = mgcv::gam(list(Ozone_bin ~ s(Solar.R) + Wind), data = data_train, family = mgcv::multinom(K = 1))
  )
  for (model in models) {
    expect_equal(predict_model(model, x_explain_reg), as.vector(predict(model, x_explain_reg, type = "link")))
  }
})

test_that("subclasses of supported models are supported", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("MASS")
  data_train <- cbind(Ozone = y_train_reg, x_train_reg)
  models <- list(
    bam = mgcv::bam(Ozone ~ s(Solar.R) + Wind, data = data_train), # class c("bam", "gam", ...)
    negbin = MASS::glm.nb(Ozone ~ ., data = data_train) # class c("negbin", "glm", ...)
  )
  for (model in models) {
    explanation <- explain(
      model, x_explain_reg, x_train_reg,
      approach = "independence", phi0 = phi0_reg, seed = 123, verbose = NULL
    )
    expect_equal(unname(explanation$pred_explain), as.vector(predict(model, x_explain_reg, type = "response")))
  }
})

test_that("multi-response lm models work with a custom predict_model", {
  data_train <- cbind(Ozone = y_train_reg, Temp = data_reg[1:30, Temp], x_train_reg)
  model <- lm(cbind(Ozone, Temp) ~ Solar.R + Wind, data = data_train)
  predict_ozone <- function(x, newdata) predict(x, as.data.frame(newdata))[, "Ozone"]
  # The lm methods must not be used for mlm models, as their response is not a single column
  explanation <- explain(
    model, x_explain_reg, x_train_reg,
    approach = "independence", phi0 = phi0_reg, seed = 123, predict_model = predict_ozone, verbose = NULL
  )
  expect_equal(unname(explanation$pred_explain), unname(predict_ozone(model, x_explain_reg)))
  # A user-defined predict_model.mlm() is used, instead of rejecting mlm models
  assign("predict_model.mlm", predict_ozone, envir = globalenv())
  on.exit(rm("predict_model.mlm", envir = globalenv()))
  expect_identical(get_native_model_class(model, c("mlm", "lm")), "mlm")
  explanation_mlm <- explain(
    model, x_explain_reg, x_train_reg,
    approach = "independence", phi0 = phi0_reg, seed = 123, get_model_specs = NA, verbose = NULL
  )
  expect_equal(unname(explanation_mlm$pred_explain), unname(predict_ozone(model, x_explain_reg)))
})

test_that("models inheriting from lm work with a custom predict_model", {
  data_train <- cbind(Ozone = y_train_reg, x_train_reg)
  fit <- lm(Ozone ~ Solar.R + Wind, data = data_train)
  # Like e.g. rms::ols, which inherits from lm but is not a regular lm object
  model <- structure(list(coefficients = coef(fit)), class = c("my_model", "lm"))
  predict_my_model <- function(x, newdata) {
    as.vector(cbind(1, as.matrix(newdata)) %*% x$coefficients)
  }
  explanation <- explain(
    model, x_explain_reg, x_train_reg,
    approach = "independence", phi0 = phi0_reg, seed = 123, predict_model = predict_my_model, verbose = NULL
  )
  expect_equal(unname(explanation$pred_explain), unname(predict(fit, x_explain_reg)))
})

test_that("forecast models other than ARIMA are not treated as natively supported", {
  skip_if_not_installed("forecast")
  model <- forecast::ets(data_arima$Temp[1:150])
  skip_if_not(inherits(model, "fc_model"))
  # Before, ets models (class c("fc_model", "ets")) were sent to the Arima methods
  expect_true(is.na(get_native_model_class(model, c("fc_model", "Arima"))))
  expect_error(
    explain_forecast(
      model = model, y = data_arima[1:150, "Temp"], train_idx = 3:148, explain_idx = 149:150,
      explain_y_lags = 2, horizon = 1, approach = "independence", phi0 = 77, seed = 1, group_lags = FALSE,
      verbose = NULL
    ),
    "not natively supported"
  )
})

test_that("ar models of order 0 give a clear error", {
  set.seed(1)
  y <- data.table::data.table(y = rnorm(120))
  model <- ar(y$y, order.max = 3) # AIC picks order 0 for white noise
  skip_if_not(model$order == 0)
  expect_error(
    explain_forecast(
      model = model, y = y, train_idx = 3:110, explain_idx = 111:112, explain_y_lags = 2, horizon = 2,
      approach = "independence", phi0 = c(0, 0), seed = 1, verbose = NULL
    ),
    "order 0"
  )
})

test_that("predict_model.ar() checks explain_idx and handles empty newdata", {
  model <- ar(data_arima$Temp[1:150], order.max = 2, aic = FALSE)
  y <- data_arima[1:150, "Temp"]
  predict_ar <- function(newdata, explain_idx, n_lags = ncol(newdata)) {
    predict_model(model,
      newdata = newdata, newreg = NULL, horizon = 1, explain_idx = explain_idx, y = y,
      explain_lags = list(y = n_lags, xreg = 0)
    )
  }
  # Beyond y, also when all lags are given, and fractional indices
  expect_error(predict_ar(matrix(c(70, 71), 2, 1), c(149, 200)), "whole numbers no larger than")
  expect_error(predict_ar(matrix(70, 2, 2), c(149, 200)), "whole numbers no larger than")
  expect_error(predict_ar(matrix(c(70, 71), 2, 1), c(145.5, 149)), "whole numbers no larger than")
  # A table with lag columns but no rows gives no predictions; one without columns uses explain_idx
  expect_equal(nrow(predict_ar(matrix(numeric(0), 0, 2), 10)), 0)
  expect_equal(nrow(predict_ar(matrix(numeric(0), 0, 0), c(10, 20), n_lags = 0)), 2)
  # An empty batch with fewer lags than the AR order needs no history
  expect_equal(nrow(predict_model(model, newdata = matrix(numeric(0), 0, 1), newreg = NULL, horizon = 1)), 0)
})

test_that("explain_forecast() gives an error when a y column is named like a horizon group", {
  skip_if_not_installed("forecast")
  y <- data_arima[1:150, "Temp"]
  data.table::setnames(y, "Wind.1")
  xreg <- data_arima[1:152, "Wind"]
  model <- forecast::Arima(y$Wind.1, order = c(2, 0, 0), xreg = as.matrix(xreg[1:150]))
  expect_error(
    explain_forecast(
      model = model, y = y, xreg = xreg, train_idx = 3:148, explain_idx = 149:150,
      explain_y_lags = 2, explain_xreg_lags = 1, horizon = 2, approach = "independence", phi0 = c(77, 77),
      seed = 1, group_lags = TRUE, verbose = NULL
    ),
    "followed by a horizon"
  )
})

test_that("regressors named like the horizon groups of other regressors keep their groups", {
  x <- cbind(Wind = 1:5, Wind.1 = 6:10)
  # Wind has a lag group, Wind.1 has no lags
  setup <- reg_forecast_setup(x, horizon = 2, group = list(Temp = "Temp.1", Wind = "Wind.1"))
  expect_named(setup$group, c("Temp", "Wind.1", "Wind.2", "Wind.1.1", "Wind.1.2"))
  expect_equal(setup$group$Wind.1, c("Wind.1", "Wind.F1"))
  expect_true(all(unlist(setup$horizon_group) %in% names(setup$group)))
})

test_that("user-defined predict_model methods for subclasses do not get the parent's specs", {
  data_train <- cbind(Ozone = y_train_reg, x_train_reg)
  names(data_train) <- c("Ozone", "a", "b")
  fit <- lm(Ozone ~ a + b, data = data_train)
  model <- fit
  class(model) <- c("my_lm_sub", class(fit))
  # The predict method renames the features, so the lm specs (a, b) do not fit x_train
  assign("predict_model.my_lm_sub", function(x, newdata) {
    predict(fit, setNames(as.data.frame(newdata), c("a", "b")))
  }, envir = globalenv())
  on.exit(rm("predict_model.my_lm_sub", envir = globalenv()))
  expect_null(get_feature_specs(NULL, model))
  explanation <- explain(
    model, x_explain_reg, x_train_reg,
    approach = "independence", phi0 = phi0_reg, seed = 123, verbose = NULL
  )
  expected <- predict(fit, setNames(as.data.frame(x_explain_reg), c("a", "b")))
  expect_equal(unname(explanation$pred_explain), unname(expected))
})

test_that("a parent's model checker does not apply when a subclass has its own predict_model", {
  skip_if_not_installed("ranger")
  data_train <- cbind(Ozone = y_train_reg, x_train_reg)
  data_train$Ozone_cat <- factor(cut(data_train$Ozone, 3, labels = FALSE))
  model <- ranger::ranger(Ozone_cat ~ Solar.R + Wind, data = data_train, probability = TRUE, num.trees = 10)
  class(model) <- c("my_ranger_prob", class(model))
  # Explains the probability of the first class of a three-class forest, which model_checker.ranger() rejects
  assign("predict_model.my_ranger_prob", function(x, newdata) {
    predict(x, as.data.frame(newdata))$predictions[, 1]
  }, envir = globalenv())
  on.exit(rm("predict_model.my_ranger_prob", envir = globalenv()))
  explanation <- explain(
    model, x_explain_reg, x_train_reg,
    approach = "independence", phi0 = 0.5, seed = 123, get_model_specs = NA, verbose = NULL
  )
  expect_length(explanation$pred_explain, 2)
})

test_that("user-defined predict_model methods work without a model checker", {
  data_train <- cbind(Ozone = y_train_reg, x_train_reg)
  fit <- lm(Ozone ~ Solar.R + Wind, data = data_train)
  model <- structure(list(fit = fit), class = "my_unchecked")
  assign("predict_model.my_unchecked", function(x, newdata) predict(x$fit, newdata), envir = globalenv())
  on.exit(rm("predict_model.my_unchecked", envir = globalenv()))
  explanation <- explain(
    model, x_explain_reg, x_train_reg,
    approach = "independence", phi0 = phi0_reg, seed = 123, get_model_specs = NA, verbose = NULL
  )
  expect_equal(unname(explanation$pred_explain), unname(predict(fit, x_explain_reg)))
})

test_that("explain_forecast() gives an error when xreg has a column named as y", {
  skip_if_not_installed("forecast")
  xreg <- data_arima[1:152, "Wind"]
  data.table::setnames(xreg, "Temp")
  model <- forecast::Arima(data_arima$Temp[1:150], order = c(2, 0, 0), xreg = as.matrix(xreg[1:150]))
  expect_error(
    explain_forecast(
      model = model, y = data_arima[1:150, "Temp"], xreg = xreg, train_idx = 3:148, explain_idx = 149:150,
      explain_y_lags = 2, explain_xreg_lags = 1, horizon = 2, approach = "independence", phi0 = c(77, 77),
      seed = 1, verbose = NULL
    ),
    "must differ from those of"
  )
  # Without lags of the xreg column and without grouping of the lags, the names do not clash either
  xreg_wind <- data_arima[1:152, "Wind"]
  model_wind <- forecast::Arima(data_arima$Temp[1:150], order = c(2, 0, 0), xreg = as.matrix(xreg_wind[1:150]))
  expect_no_error(
    explain_forecast(
      model = model_wind, y = data_arima[1:150, "Temp"], xreg = xreg, train_idx = 3:148, explain_idx = 149:150,
      explain_y_lags = 2, explain_xreg_lags = 0, horizon = 2, approach = "independence", phi0 = c(77, 77),
      seed = 1, group_lags = FALSE, verbose = NULL
    )
  )
  # Without lags of y, the names cannot clash
  expect_no_error(
    explain_forecast(
      model = model, y = data_arima[1:150, "Temp"], xreg = xreg, train_idx = 3:148, explain_idx = 149:150,
      explain_y_lags = 0, explain_xreg_lags = 2, horizon = 2, approach = "independence", phi0 = c(77, 77),
      seed = 1, group_lags = FALSE, verbose = NULL
    )
  )
})

test_that("the model checker of a parent class still applies to subclasses", {
  skip_if_not_installed("ranger")
  data_train <- cbind(Ozone = y_train_reg, x_train_reg)
  data_train$Ozone_cat <- factor(cut(data_train$Ozone, 3, labels = FALSE))
  model <- ranger::ranger(Ozone_cat ~ Solar.R + Wind, data = data_train, probability = TRUE, num.trees = 10)
  class(model) <- c("my_ranger", class(model))
  # Three-class probability forests are not supported, also when the model is a subclass of ranger,
  # and also when get_model_specs is skipped
  expect_error(
    explain(model, x_explain_reg, x_train_reg, approach = "independence", phi0 = 0.5, seed = 123, verbose = NULL),
    "multi-classification"
  )
  expect_error(
    explain(model, x_explain_reg, x_train_reg,
      approach = "independence", phi0 = 0.5, seed = 123, get_model_specs = NA, verbose = NULL
    ),
    "multi-classification"
  )
})

test_that("subclasses fall back to no feature checks when the parent class's specs do not fit", {
  data_train <- cbind(Ozone = y_train_reg, x_train_reg)
  model <- lm(Ozone ~ Solar.R + Wind, data = data_train)
  # Without the dataClasses of the terms, the lm specs give an error, but predict.lm() still works
  attr(model$terms, "dataClasses") <- NULL
  class(model) <- c("my_lm", class(model))
  expect_null(get_feature_specs(NULL, model))
  explanation <- explain(
    model, x_explain_reg, x_train_reg,
    approach = "independence", phi0 = phi0_reg, seed = 123, verbose = NULL
  )
  expect_equal(unname(explanation$pred_explain), unname(predict(model, x_explain_reg)))
})

test_that("errors from a parent class's predict_model say that it was inherited", {
  model <- structure(list(), class = c("my_glm", "glm", "lm"))
  expect_error(
    explain(model, x_explain_reg, x_train_reg,
      approach = "independence", phi0 = phi0_reg, seed = 123, get_model_specs = NA, verbose = NULL
    ),
    "which `my_glm` inherits from"
  )
})
