skip_if_not_installed("forecast")

test_that("error with custom model without providing predict_model", {
  set.seed(123)


  expect_snapshot(
    {
      # Custom model with no predict_model
      model_custom_arima_temp <- model_arima_temp
      class(model_custom_arima_temp) <- "whatever"

      explain_forecast(
        testing = TRUE,
        model = model_custom_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = data_arima[, "Wind"],
        train_idx = 2:148,
        explain_idx = 149:150,
        explain_y_lags = 2,
        explain_xreg_lags = 2,
        horizon = 3,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )
})


test_that("erroneous input: `x_train/x_explain`", {
  set.seed(123)

  expect_snapshot(
    {
      # not vector or one-column data.table/matrix
      y_wrong_format <- data_arima[, c("Temp", "Wind")]

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = y_wrong_format,
        xreg = data_arima[, "Wind"],
        train_idx = 2:148,
        explain_idx = 149:150,
        explain_y_lags = 2,
        explain_xreg_lags = 2,
        horizon = 3,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )

  expect_snapshot(
    {
      # not correct dimension
      xreg_wrong_format <- data_arima[, c("Temp", "Wind")]

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = xreg_wrong_format,
        train_idx = 2:148,
        explain_idx = 149:150,
        explain_y_lags = 2,
        explain_xreg_lags = 2,
        horizon = 3,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )

  expect_snapshot(
    {
      # missing column names x_train
      xreg_no_column_names <- data_arima[, "Wind"]
      names(xreg_no_column_names) <- NULL

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = xreg_no_column_names,
        train_idx = 2:148,
        explain_idx = 149:150,
        explain_y_lags = 2,
        explain_xreg_lags = 2,
        horizon = 3,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )
})

test_that("erroneous input: `model`", {
  # R versions earlier than 4.3 gives assigns the error to the internal function instead of the explain_forecast,
  # and therefore marks this as an error (which it is not)
  Rversion_number <- as.numeric(paste0(R.version$major, R.version$minor))
  skip_if_not(Rversion_number >= 43)
  set.seed(123)

  expect_snapshot(
    {
      # no model passed
      explain_forecast(
        testing = TRUE,
        y = data_arima[1:150, "Temp"],
        xreg = data_arima[, "Wind"],
        train_idx = 2:148,
        explain_idx = 149:150,
        explain_y_lags = 2,
        explain_xreg_lags = 2,
        horizon = 3,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )
})


test_that("erroneous input: `phi0`", {
  set.seed(123)

  expect_snapshot(
    {
      # incorrect length
      p0_wrong_length <- p0_ar[1:2]

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = data_arima[, "Wind"],
        train_idx = 2:148,
        explain_idx = 149:150,
        explain_y_lags = 2,
        explain_xreg_lags = 2,
        horizon = 3,
        approach = "independence",
        phi0 = p0_wrong_length,
        seed = 1
      )
    },
    error = TRUE
  )
})

test_that("erroneous input: `max_n_coalitions`", {
  set.seed(123)

  expect_snapshot(
    {
      # Too low max_n_coalitions (smaller than # features)
      horizon <- 3
      explain_y_lags <- 2
      explain_xreg_lags <- 2

      n_coalitions <- horizon + explain_y_lags + explain_xreg_lags - 1

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = data_arima[, "Wind"],
        train_idx = 2:148,
        explain_idx = 149:150,
        explain_y_lags = explain_y_lags,
        explain_xreg_lags = explain_xreg_lags,
        horizon = horizon,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1,
        max_n_coalitions = n_coalitions,
        group_lags = FALSE,
        iterative_args = list("initial_n_coalitions" = 20)
      )
    },
    error = TRUE
  )


  expect_snapshot({
    # Too low n_coalitions (smaller than # groups)
    horizon <- 3
    explain_y_lags <- 2
    explain_xreg_lags <- 2

    n_coalitions <- 1 + 1

    explain_forecast(
      testing = TRUE,
      model = model_arima_temp,
      y = data_arima[1:150, "Temp"],
      xreg = data_arima[, "Wind"],
      train_idx = 2:148,
      explain_idx = 149:150,
      explain_y_lags = explain_y_lags,
      explain_xreg_lags = explain_xreg_lags,
      horizon = horizon,
      approach = "independence",
      phi0 = p0_ar,
      seed = 1,
      max_n_coalitions = n_coalitions,
      group_lags = TRUE
    )
  })
})


test_that("erroneous input: `train_idx`", {
  set.seed(123)

  expect_snapshot(
    {
      # train_idx too short length
      train_idx_too_short <- 2

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = data_arima[, "Wind"],
        train_idx = train_idx_too_short,
        explain_idx = 149:150,
        explain_y_lags = 2,
        explain_xreg_lags = 2,
        horizon = 3,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )


  expect_snapshot(
    {
      # train_idx not containing integers
      train_idx_not_integer <- c(3:5) + 0.1

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = data_arima[, "Wind"],
        train_idx = train_idx_not_integer,
        explain_idx = 149:150,
        explain_y_lags = 2,
        explain_xreg_lags = 2,
        horizon = 3,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )

  expect_snapshot(
    {
      # train_idx being out of range
      train_idx_out_of_range <- 1:5

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = data_arima[, "Wind"],
        train_idx = train_idx_out_of_range,
        explain_idx = 149:150,
        explain_y_lags = 2,
        explain_xreg_lags = 2,
        horizon = 3,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )
})

test_that("erroneous input: `explain_idx`", {
  set.seed(123)

  expect_snapshot(
    {
      # explain_idx not containing integers
      explain_idx_not_integer <- c(3:5) + 0.1

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = data_arima[, "Wind"],
        train_idx = 2:148,
        explain_idx = explain_idx_not_integer,
        explain_y_lags = 2,
        explain_xreg_lags = 2,
        horizon = 3,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )

  expect_snapshot(
    {
      # explain_idx being out of range
      explain_idx_out_of_range <- 1:5

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = data_arima[, "Wind"],
        train_idx = 2:148,
        explain_idx = explain_idx_out_of_range,
        explain_y_lags = 2,
        explain_xreg_lags = 2,
        horizon = 3,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )
})

test_that("erroneous input: `explain_y_lags`", {
  set.seed(123)

  expect_snapshot(
    {
      # explain_y_lags not positive
      explain_y_lags_negative <- -1

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = data_arima[, "Wind"],
        train_idx = 2:148,
        explain_idx = 149:150,
        explain_y_lags = explain_y_lags_negative,
        explain_xreg_lags = 2,
        horizon = 3,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )

  expect_snapshot(
    {
      # explain_y_lags not integer valued
      explain_y_lags_not_integer <- 2.1

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = data_arima[, "Wind"],
        train_idx = 2:148,
        explain_idx = 149:150,
        explain_y_lags = explain_y_lags_not_integer,
        explain_xreg_lags = 2,
        horizon = 3,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )

  expect_snapshot(
    {
      # explain_y_lags more than single integer
      explain_y_lags_more_than_one <- c(1, 2)

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = data_arima[, "Wind"],
        train_idx = 2:148,
        explain_idx = 149:150,
        explain_y_lags = explain_y_lags_more_than_one,
        explain_xreg_lags = 2,
        horizon = 3,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )


  expect_snapshot(
    {
      # explain_y_lags is zero for model without xreg
      explain_y_lags_zero <- 0

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp_noxreg,
        y = data_arima[1:150, "Temp"],
        train_idx = 2:148,
        explain_idx = 149:150,
        explain_y_lags = 0,
        horizon = 3,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )
})


test_that("erroneous input: `explain_x_lags`", {
  set.seed(123)

  expect_snapshot(
    {
      # explain_xreg_lags not positive
      explain_xreg_lags_negative <- -2

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = data_arima[, "Wind"],
        train_idx = 2:148,
        explain_idx = 149:150,
        explain_y_lags = 2,
        explain_xreg_lags = explain_xreg_lags_negative,
        horizon = 3,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )

  expect_snapshot(
    {
      # explain_xreg_lags not integer valued
      explain_xreg_lags_not_integer <- 2.1

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = data_arima[, "Wind"],
        train_idx = 2:148,
        explain_idx = 149:150,
        explain_y_lags = 2,
        explain_xreg_lags = explain_xreg_lags_not_integer,
        horizon = 3,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )

  expect_snapshot(
    {
      # explain_x_lags wrong length
      explain_x_lags_wrong_length <- c(1, 2) # only 1 xreg variable defined

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = data_arima[, "Wind"],
        train_idx = 2:148,
        explain_idx = 149:150,
        explain_y_lags = 2,
        explain_xreg_lags = explain_x_lags_wrong_length,
        horizon = 3,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )
})

test_that("erroneous input: `horizon`", {
  set.seed(123)

  expect_snapshot(
    {
      # horizon not positive
      horizon_negative <- -2

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = data_arima[, "Wind"],
        train_idx = 2:148,
        explain_idx = 149:150,
        explain_y_lags = 2,
        explain_xreg_lags = 2,
        horizon = horizon_negative,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )

  expect_snapshot(
    {
      # horizon not integer valued
      horizon_not_integer <- 2.1

      explain_forecast(
        testing = TRUE,
        model = model_arima_temp,
        y = data_arima[1:150, "Temp"],
        xreg = data_arima[, "Wind"],
        train_idx = 2:148,
        explain_idx = 149:150,
        explain_y_lags = 2,
        explain_xreg_lags = 2,
        horizon = horizon_not_integer,
        approach = "independence",
        phi0 = p0_ar,
        seed = 1
      )
    },
    error = TRUE
  )
})


test_that("Forecast data setup produces expected results", {
  mock_y <- matrix(1:100, 100, dimnames = list(NULL, "Y1"))
  mock_xreg <- matrix(101:205, 105, dimnames = list(NULL, "X1"))

  formatted_data <- get_data_forecast(
    mock_y,
    mock_xreg,
    train_idx = 2:99,
    explain_idx = 100,
    explain_y_lags = 2,
    explain_xreg_lags = 2,
    horizon = 5
  )

  # Y1 lag 1, Y2 lag 2, X1 lag 1, X1 lag 2, X1 f1, f2, ... f5.
  x_explain <- c(100, 99, 200, 199, 201, 202, 203, 204, 205)
  expect_equal(x_explain, as.numeric(formatted_data$x_explain))

  # The data is just linearly increasing, idx 99 should be idx 100 - 1 at each value.
  expect_equal(x_explain - 1, as.numeric(formatted_data$x_train[98, ]))
})


# Tests producing output, but also other aspects below here
# These should be run on cran and are therefore placed here instead of in test-forecast-output.R


test_that("ARIMA gives the same output with different horizons", {
  h3 <- explain_forecast(
    testing = TRUE,
    model = model_arima_temp,
    y = data_arima[1:150, "Temp"],
    xreg = data_arima[, "Wind"],
    train_idx = 2:148,
    explain_idx = 149:150,
    explain_y_lags = 2,
    explain_xreg_lags = 2,
    horizon = 3,
    approach = "empirical",
    phi0 = p0_ar[1:3],
    seed = 1,
    group_lags = FALSE,
    max_n_coalitions = 200,
    iterative = FALSE
  )


  h2 <- explain_forecast(
    testing = TRUE,
    model = model_arima_temp,
    y = data_arima[1:150, "Temp"],
    xreg = data_arima[, "Wind"],
    train_idx = 2:148,
    explain_idx = 149:150,
    explain_y_lags = 2,
    explain_xreg_lags = 2,
    horizon = 2,
    approach = "empirical",
    phi0 = p0_ar[1:2],
    seed = 1,
    group_lags = FALSE,
    max_n_coalitions = 100,
    iterative = FALSE
  )

  h1 <- explain_forecast(
    testing = TRUE,
    model = model_arima_temp,
    y = data_arima[1:150, "Temp"],
    xreg = data_arima[, "Wind"],
    train_idx = 2:148,
    explain_idx = 149:150,
    explain_y_lags = 2,
    explain_xreg_lags = 2,
    horizon = 1,
    approach = "empirical",
    phi0 = p0_ar[1],
    seed = 1,
    group_lags = FALSE,
    max_n_coalitions = 50,
    iterative = FALSE
  )

  cols_horizon1 <- h2$internal$objects$cols_per_horizon[[1]]
  expect_equal(
    h2$shapley_values_est[horizon == 1, ..cols_horizon1],
    h1$shapley_values_est[horizon == 1, ..cols_horizon1]
  )

  expect_equal(
    h3$shapley_values_est[horizon == 1, ..cols_horizon1],
    h1$shapley_values_est[horizon == 1, ..cols_horizon1]
  )

  cols_horizon2 <- h2$internal$objects$cols_per_horizon[[2]]
  expect_equal(
    h3$shapley_values_est[horizon == 2, ..cols_horizon2],
    h2$shapley_values_est[horizon == 2, ..cols_horizon2]
  )
})

test_that("ARIMA gives the same output with different horizons with grouping", {
  h3 <- explain_forecast(
    testing = TRUE,
    model = model_arima_temp,
    y = data_arima[1:150, "Temp"],
    xreg = data_arima[, "Wind"],
    train_idx = 2:148,
    explain_idx = 149:150,
    explain_y_lags = 2,
    explain_xreg_lags = 2,
    horizon = 3,
    approach = "empirical",
    phi0 = p0_ar[1:3],
    seed = 1,
    group_lags = TRUE,
    max_n_coalitions = 50,
    iterative = FALSE
  )


  h2 <- explain_forecast(
    testing = TRUE,
    model = model_arima_temp,
    y = data_arima[1:150, "Temp"],
    xreg = data_arima[, "Wind"],
    train_idx = 2:148,
    explain_idx = 149:150,
    explain_y_lags = 2,
    explain_xreg_lags = 2,
    horizon = 2,
    approach = "empirical",
    phi0 = p0_ar[1:2],
    seed = 1,
    group_lags = TRUE,
    max_n_coalitions = 50,
    iterative = FALSE
  )

  h1 <- explain_forecast(
    testing = TRUE,
    model = model_arima_temp,
    y = data_arima[1:150, "Temp"],
    xreg = data_arima[, "Wind"],
    train_idx = 2:148,
    explain_idx = 149:150,
    explain_y_lags = 2,
    explain_xreg_lags = 2,
    horizon = 1,
    approach = "empirical",
    phi0 = p0_ar[1],
    seed = 1,
    group_lags = TRUE,
    max_n_coalitions = 50,
    iterative = FALSE
  )

  expect_equal(
    h2$shapley_values_est[horizon == 1],
    h1$shapley_values_est[horizon == 1]
  )

  expect_equal(
    h3$shapley_values_est[horizon == 1],
    h1$shapley_values_est[horizon == 1]
  )

  expect_equal(
    h3$shapley_values_est[horizon == 2],
    h2$shapley_values_est[horizon == 2]
  )
})

test_that("Arima forecasts match the fitted model at every horizon without xreg", {
  y <- data_arima$Temp[1:150]
  actual <- predict_model(
    model_arima_temp_noxreg, data.frame(Temp.1 = y[150], Temp.2 = y[149]),
    newreg = matrix(numeric(), 1, 0), horizon = 3, explain_idx = 150, explain_lags = list(y = 2, xreg = integer()),
    y = y, xreg = matrix(numeric(), 150, 0)
  )
  expected <- stats::predict(model_arima_temp_noxreg, n.ahead = 3)$pred
  expect_equal(as.numeric(actual[1, ]), as.numeric(expected))
})

test_that("Arima forecasts use the supplied xreg history at every horizon", {
  y <- data_arima$Temp[1:150]
  xreg <- as.matrix(data_arima[, .(Wind, Solar.R, Ozone)])
  future_xreg <- xreg[151:153, , drop = FALSE]
  actual <- predict_model(
    model_arima_temp2, data.frame(Temp.1 = y[150], Temp.2 = y[149], Wind.1 = 20, Wind.2 = 5, Ozone.1 = 80),
    newreg = matrix(future_xreg, nrow = 1), horizon = 3, explain_idx = 150,
    explain_lags = list(y = 2, xreg = c(2, 0, 1)), y = y, xreg = xreg
  )

  history <- xreg[1:150, , drop = FALSE]
  history[149:150, "Wind"] <- c(5, 20)
  history[150, "Ozone"] <- 80
  refit <- forecast::Arima(y, model = model_arima_temp2, xreg = history)
  expected <- stats::predict(refit, newxreg = future_xreg, n.ahead = 3)$pred
  expect_equal(as.numeric(actual[1, ]), as.numeric(expected))
})

test_that("ar forecasts use the observed lags beyond explain_y_lags", {
  model <- ar(data_arima$Temp, order.max = 3, aic = FALSE)
  explanation <- explain_forecast(
    testing = TRUE,
    model = model,
    y = data_arima[, "Temp"],
    train_idx = 4:140,
    explain_idx = 145:146,
    explain_y_lags = 2, # Smaller than the AR order
    horizon = 1,
    approach = "independence",
    phi0 = mean(data_arima$Temp),
    seed = 1,
    group_lags = FALSE,
    verbose = NULL
  )
  pred_full_history <- sapply(145:146, function(i) predict(model, data_arima$Temp[seq_len(i)], n.ahead = 1)$pred[1])
  expect_equal(unname(explanation$pred_explain), pred_full_history)
})

test_that("group_lags = TRUE works with xreg without lags", {
  explanation <- explain_forecast(
    testing = TRUE,
    model = model_arima_temp2,
    y = data_arima[1:150, "Temp"],
    xreg = data_arima[, c("Wind", "Solar.R", "Ozone")],
    train_idx = 3:148,
    explain_idx = 149:150,
    explain_y_lags = 2,
    explain_xreg_lags = c(0, 2, 1), # Before, the first xreg (no lags) had no name and gave an error
    horizon = 2,
    approach = "independence",
    phi0 = rep(mean(data_arima$Temp), 2),
    seed = 1,
    group_lags = TRUE,
    verbose = NULL
  )
  expect_named(explanation$shapley_values_est, c("explain_idx", "horizon", "none", "Temp", "Wind", "Solar.R", "Ozone"))
})

test_that("ar forecasts ignore xreg lags and work without y when all lags are given", {
  model <- ar(data_arima$Temp, order.max = 3, aic = FALSE)
  explanation <- explain_forecast(
    testing = TRUE,
    model = model,
    y = data_arima[, "Temp"],
    xreg = data_arima[, "Wind"],
    train_idx = 4:140,
    explain_idx = 145:146,
    explain_y_lags = 2,
    explain_xreg_lags = 2, # The xreg lag columns follow the y lags and must not be used as y lags
    horizon = 1,
    approach = "independence",
    phi0 = mean(data_arima$Temp),
    seed = 1,
    group_lags = FALSE,
    verbose = NULL
  )
  pred_full_history <- sapply(145:146, function(i) predict(model, data_arima$Temp[seq_len(i)], n.ahead = 1)$pred[1])
  expect_equal(unname(explanation$pred_explain), pred_full_history)

  newdata <- data.frame(lag1 = c(80, 81), lag2 = c(79, 78), lag3 = c(77, 76))
  pred_direct <- sapply(1:2, function(i) predict(model, unname(rev(unlist(newdata[i, ]))), n.ahead = 1)$pred[1])
  expect_equal(predict_model(model, newdata, NULL, 1)$p_hat1, unname(pred_direct))
  expect_error(predict_model(model, newdata[, 1:2], NULL, 1), "fewer lags than the AR order")
  expect_error(
    predict_model(model, newdata[, 1:2], NULL, 1, explain_idx = c(2, 2), y = data_arima$Temp),
    "must be at least 3"
  )
  expect_error(
    predict_model(model, newdata[, 1:2], NULL, 1, explain_idx = 145, y = data_arima$Temp),
    "one value per row"
  )
  # Fewer lags than the AR order: the supplied lags replace the latest observations, and older lags are observed
  short_lags <- data.frame(lag1 = c(80, 60), lag2 = c(79, 70))
  y_temp <- data_arima$Temp
  pred_short <- predict_model(model, short_lags, NULL, 1, explain_idx = c(145, 146), y = y_temp)$p_hat1
  expect_equal(pred_short, c(
    predict(model, c(y_temp[143], 79, 80), n.ahead = 1)$pred[1],
    predict(model, c(y_temp[144], 70, 60), n.ahead = 1)$pred[1]
  ))
  # All lags given, so a single explain_idx does not drop rows
  expect_length(predict_model(model, newdata, NULL, 1, explain_idx = 145)$p_hat1, 2)
  # A table without columns but with rows still gives one forecast per row
  expect_error(
    predict_model(model, data.frame(row.names = 1:2), NULL, 1, explain_idx = 145, y = data_arima$Temp),
    "one value per row"
  )
  # Only xreg lag columns: one forecast per row, and explain_idx must match the rows
  xreg_lags_only <- data.frame(Wind.1 = c(7, 8), Wind.2 = c(9, 10))
  expect_length(
    predict_model(model, xreg_lags_only, NULL, 1,
      explain_idx = c(145, 146), y = data_arima$Temp, explain_lags = list(y = 0, xreg = 2)
    )$p_hat1,
    2
  )
  expect_error(
    predict_model(model, xreg_lags_only, NULL, 1,
      explain_idx = 145, y = data_arima$Temp, explain_lags = list(y = 0, xreg = 2)
    ),
    "one value per row"
  )
})

test_that("ar forecasts work without y lags", {
  model <- ar(data_arima$Temp, order.max = 3, aic = FALSE)
  explanation <- explain_forecast(
    testing = TRUE,
    model = model,
    y = data_arima[, "Temp"],
    xreg = data_arima[, c("Wind", "Solar.R")],
    train_idx = 4:140,
    explain_idx = 145:146,
    explain_y_lags = 0,
    explain_xreg_lags = c(0, 0),
    horizon = 1,
    approach = "independence",
    phi0 = mean(data_arima$Temp),
    seed = 1,
    verbose = NULL
  )
  pred_full_history <- sapply(145:146, function(i) predict(model, data_arima$Temp[seq_len(i)], n.ahead = 1)$pred[1])
  expect_equal(unname(explanation$pred_explain), pred_full_history)
})

test_that("explain_forecast() gives an error when a regressor or group has a reserved output name", {
  for (reserved_name in c("none", "iter", "horizon", "explain_idx")) {
    xreg <- data_arima[, "Wind"]
    data.table::setnames(xreg, reserved_name)
    expect_error(
      explain_forecast(
        testing = TRUE, model = model_arima_temp, y = data_arima[1:150, "Temp"], xreg = xreg,
        train_idx = 2:148, explain_idx = 149:150, explain_y_lags = 2, explain_xreg_lags = 2, horizon = 3,
        approach = "independence", phi0 = p0_ar, seed = 1
      ),
      "must not be named"
    )
  }
})

test_that("group_lags = FALSE gives the same Shapley values for each feature when the xreg columns are reordered", {
  explain_xreg_order <- function(xreg_names) {
    xreg <- data_arima[, ..xreg_names]
    model <- arima(data_arima$Temp[1:150], c(1, 0, 0), xreg = as.matrix(xreg[1:150]))
    explanation <- explain_forecast(
      testing = TRUE, model = model, y = data_arima[1:150, "Temp"], xreg = xreg, train_idx = 2:148,
      explain_idx = 149:150, explain_y_lags = 1, explain_xreg_lags = c(1, 1), horizon = 1,
      approach = "independence", phi0 = 77, group_lags = FALSE, seed = 1
    )
    return(explanation$shapley_values_est)
  }
  # The data has all lags before the forecasts, while each regressor's lags and forecasts are listed together in its
  # groups. The labels must follow the data order, so reordering the regressors must not change any feature's value.
  shap_wind_first <- explain_xreg_order(c("Wind", "Solar.R"))
  shap_solar_first <- explain_xreg_order(c("Solar.R", "Wind"))
  expect_equal(shap_solar_first[, names(shap_wind_first), with = FALSE], shap_wind_first)
})
