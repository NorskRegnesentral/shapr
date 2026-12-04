# forecast_output_ar_numeric

    Code
      print({
        out <- code
      }, digits = digits)
    Message
      
      -- Starting `shapr::explain_forecast()` ----------------------------------------
      i Feature names extracted from the model contain `NA`.
        Consistency checks between model and data are therefore disabled.
      i `max_n_coalitions` is `NULL` or larger than `2^n_features = 4`, and is
        therefore set to `2^n_features = 4`.
      
      -- Explanation overview --
      
      * Model class: <ar>
      * v(S) estimation class: Monte Carlo integration
      * Approach: empirical
      * Procedure: Non-iterative
      * Number of Monte Carlo integration samples: 1000
      * Number of feature-wise Shapley values: 2
      * Number of observations to explain: 2
      
      -- Main computation started --
      
      i Using 4 of 4 coalitions. 
      i Coalitions split into 2 batches (mean 2 per batch). 
      v `shapr::explain_forecast()` finished.
    Output
         explain_idx horizon  none  Temp.1  Temp.2
               <int>   <int> <num>   <num>   <num>
      1:         152       1 77.88 -0.3972 -1.3912
      2:         153       1 77.88 -6.6177 -0.1835
      3:         152       2 77.88 -0.3285 -1.2034
      4:         153       2 77.88 -6.0208 -0.3371
      5:         152       3 77.88 -0.2915 -1.0552
      6:         153       3 77.88 -5.2122 -0.2553

# forecast_output_arima_numeric

    Code
      print({
        out <- code
      }, digits = digits)
    Message
      
      -- Starting `shapr::explain_forecast()` ----------------------------------------
      i Feature names extracted from the model contain `NA`.
        Consistency checks between model and data are therefore disabled.
      i `max_n_coalitions` is `NULL` or larger than `2^n_features = 128`, and is
        therefore set to `2^n_features = 128`.
      
      -- Explanation overview --
      
      * Model class: <Arima>
      * v(S) estimation class: Monte Carlo integration
      * Approach: empirical
      * Procedure: Non-iterative
      * Number of Monte Carlo integration samples: 1000
      * Number of feature-wise Shapley values: 7
      * Number of observations to explain: 2
      
      -- Main computation started --
      
      i Using 128 of 128 coalitions. 
      i Coalitions split into 13 batches (mean 9.8 per batch). 
      v `shapr::explain_forecast()` finished.
    Output
         explain_idx horizon  none  Temp.1 Temp.2   Wind.1   Wind.2 Wind.F1 Wind.F2
               <int>   <int> <num>   <num>  <num>    <num>    <num>   <num>   <num>
      1:         149       1 77.88 -0.7924 -5.003  0.34640 -2.37907 -2.6796      NA
      2:         150       1 77.88  1.0369 -3.296 -2.25284  0.37801 -1.5010      NA
      3:         149       2 77.88  0.3088 -4.952 -0.41806 -2.35768 -2.3724 -1.0934
      4:         150       2 77.88  1.4800 -2.478 -2.19276  0.13498 -0.7660  0.3457
      5:         149       3 77.88 -1.2244 -4.845  0.06853 -1.05529 -2.0098 -0.2220
      6:         150       3 77.88  1.5603 -2.649 -1.75341  0.03939 -0.8108 -0.2669
         Wind.F3
           <num>
      1:      NA
      2:      NA
      3:      NA
      4:      NA
      5:  0.5625
      6: -0.7950

# forecast_output_arima_numeric_iterative

    Code
      print({
        out <- code
      }, digits = digits)
    Message
      
      -- Starting `shapr::explain_forecast()` ----------------------------------------
      i Feature names extracted from the model contain `NA`.
        Consistency checks between model and data are therefore disabled.
      
      -- Explanation overview --
      
      * Model class: <Arima>
      * v(S) estimation class: Monte Carlo integration
      * Approach: empirical
      * Procedure: Iterative
      * Number of Monte Carlo integration samples: 1000
      * Number of feature-wise Shapley values: 9
      * Number of observations to explain: 2
      
      -- Iterative computation started --
      
      -- Iteration 1 -----------------------------------------------------------------
      i Using 10 of 512 coalitions, 10 new. 
      i Coalitions split into 10 batches (mean 1 per batch). 
      
      -- Iteration 2 -----------------------------------------------------------------
      i Using 60 of 512 coalitions, 50 new. 
      i Coalitions split into 10 batches (mean 5 per batch). 
      
      -- Iteration 3 -----------------------------------------------------------------
      i Using 150 of 512 coalitions, 90 new. 
      i Coalitions split into 10 batches (mean 9 per batch). 
      v `shapr::explain_forecast()` finished.
    Output
         explain_idx horizon  none Temp.1  Temp.2 Temp.3  Wind.1  Wind.2   Wind.3
               <int>   <int> <num>  <num>   <num>  <num>   <num>   <num>    <num>
      1:         149       1 77.88 -3.154 -4.1294 -1.466  0.9467 -1.1520  0.25552
      2:         150       1 77.88  3.537 -0.6275 -4.671 -1.5979  0.4027 -2.16160
      3:         149       2 77.88 -2.985 -4.0251 -1.412  0.6519 -2.0672  0.95052
      4:         150       2 77.88  3.553 -1.0967 -5.039 -1.9076  0.3212 -1.43565
      5:         149       3 77.88 -3.596 -4.0262 -1.933  1.2059 -0.6935  0.06201
      6:         150       3 77.88  3.021 -0.6705 -5.587 -1.1826  0.4744 -1.16816
         Wind.F1   Wind.F2 Wind.F3
           <num>     <num>   <num>
      1: -1.8091        NA      NA
      2: -0.5169        NA      NA
      3: -1.9239 -0.073652      NA
      4:  0.7315  1.397546      NA
      5: -1.7908  0.382136  1.6643
      6: -0.1576 -0.006805  0.6008

# forecast_output_arima_numeric_iterative_groups

    Code
      print({
        out <- code
      }, digits = digits)
    Message
      
      -- Starting `shapr::explain_forecast()` ----------------------------------------
      i Feature names extracted from the model contain `NA`.
        Consistency checks between model and data are therefore disabled.
      i `max_n_coalitions` is `NULL` or larger than `2^n_groups = 16`, and is
        therefore set to `2^n_groups = 16`.
      
      -- Explanation overview --
      
      * Model class: <Arima>
      * v(S) estimation class: Monte Carlo integration
      * Approach: empirical
      * Procedure: Iterative
      * Number of Monte Carlo integration samples: 1000
      * Number of group-wise Shapley values: 4
      * Number of observations to explain: 2
      
      -- Iterative computation started --
      
      -- Iteration 1 -----------------------------------------------------------------
      i Using 10 of 16 coalitions, 10 new. 
      i Coalitions split into 10 batches (mean 1 per batch). 
      
      -- Iteration 2 -----------------------------------------------------------------
      i Using 12 of 16 coalitions, 2 new. 
      i Coalitions split into 2 batches (mean 1 per batch). 
      
      -- Iteration 3 -----------------------------------------------------------------
      i Using 14 of 16 coalitions, 2 new. 
      i Coalitions split into 2 batches (mean 1 per batch). 
      
      -- Iteration 4 -----------------------------------------------------------------
      i Using 16 of 16 coalitions, 2 new. 
      i Coalitions split into 2 batches (mean 1 per batch). 
      v `shapr::explain_forecast()` finished.
    Output
         explain_idx horizon  none   Temp    Wind Solar.R  Ozone
               <int>   <int> <num>  <num>   <num>   <num>  <num>
      1:         149       1 77.88 -4.888 -3.4773  0.2053 -1.121
      2:         150       1 77.88 -2.568 -3.0838  2.0196 -1.536
      3:         149       2 77.88 -6.056 -4.1414  2.5549 -2.391
      4:         150       2 77.88 -3.319  0.6609  1.0484 -2.734
      5:         149       3 77.88 -7.590  0.6542  0.8067 -3.081
      6:         150       3 77.88 -3.343 -1.1716  3.1121 -2.526

# forecast_output_arima_numeric_no_xreg

    Code
      print({
        out <- code
      }, digits = digits)
    Message
      
      -- Starting `shapr::explain_forecast()` ----------------------------------------
      i Feature names extracted from the model contain `NA`.
        Consistency checks between model and data are therefore disabled.
      i `max_n_coalitions` is `NULL` or larger than `2^n_features = 4`, and is
        therefore set to `2^n_features = 4`.
      
      -- Explanation overview --
      
      * Model class: <Arima>
      * v(S) estimation class: Monte Carlo integration
      * Approach: empirical
      * Procedure: Non-iterative
      * Number of Monte Carlo integration samples: 1000
      * Number of feature-wise Shapley values: 2
      * Number of observations to explain: 2
      
      -- Main computation started --
      
      i Using 4 of 4 coalitions. 
      i Coalitions split into 2 batches (mean 2 per batch). 
      v `shapr::explain_forecast()` finished.
    Output
         explain_idx horizon  none  Temp.1 Temp.2
               <int>   <int> <num>   <num>  <num>
      1:         149       1 77.88 -1.7273 -7.033
      2:         150       1 77.88 -0.2229 -4.492
      3:         149       2 77.88 -1.7273 -7.033
      4:         150       2 77.88 -0.2229 -4.492
      5:         149       3 77.88 -1.7273 -7.033
      6:         150       3 77.88 -0.2229 -4.492

# forecast_output_forecast_ARIMA_group_numeric

    Code
      print({
        out <- code
      }, digits = digits)
    Message
      
      -- Starting `shapr::explain_forecast()` ----------------------------------------
      i Feature names extracted from the model contain `NA`.
        Consistency checks between model and data are therefore disabled.
      i `max_n_coalitions` is `NULL` or larger than `2^n_groups = 4`, and is
        therefore set to `2^n_groups = 4`.
      
      -- Explanation overview --
      
      * Model class: <fc_model>
      * v(S) estimation class: Monte Carlo integration
      * Approach: empirical
      * Procedure: Non-iterative
      * Number of Monte Carlo integration samples: 1000
      * Number of group-wise Shapley values: 2
      * Number of observations to explain: 2
      
      -- Main computation started --
      
      i Using 4 of 4 coalitions. 
      i Coalitions split into 4 batches (mean 1 per batch). 
      v `shapr::explain_forecast()` finished.
    Output
         explain_idx horizon  none    Temp   Wind
               <int>   <int> <num>   <num>  <num>
      1:         149       1 77.88 -5.0952 -5.412
      2:         150       1 77.88 -1.7857 -3.850
      3:         149       2 77.88 -3.4712 -7.413
      4:         150       2 77.88 -0.5991 -2.877
      5:         149       3 77.88 -6.3104 -2.415
      6:         150       3 77.88 -1.5547 -3.121

# forecast_output_arima_numeric_no_lags

    Code
      print({
        out <- code
      }, digits = digits)
    Message
      
      -- Starting `shapr::explain_forecast()` ----------------------------------------
      i Feature names extracted from the model contain `NA`.
        Consistency checks between model and data are therefore disabled.
      i `max_n_coalitions` is `NULL` or larger than `2^n_features = 8`, and is
        therefore set to `2^n_features = 8`.
      
      -- Explanation overview --
      
      * Model class: <Arima>
      * v(S) estimation class: Monte Carlo integration
      * Approach: independence
      * Procedure: Non-iterative
      * Number of Monte Carlo integration samples: 1000
      * Number of feature-wise Shapley values: 3
      * Number of observations to explain: 2
      
      -- Main computation started --
      
      i Using 8 of 8 coalitions. 
      i Coalitions split into 5 batches (mean 1.6 per batch). 
      v `shapr::explain_forecast()` finished.
    Output
         explain_idx horizon  none Wind.F1 Wind.F2 Wind.F3
               <int>   <int> <num>   <num>   <num>   <num>
      1:         149       1 77.88 -10.507      NA      NA
      2:         150       1 77.88  -5.635      NA      NA
      3:         149       2 77.88  -4.696  -6.189      NA
      4:         150       2 77.88  -2.071  -1.405      NA
      5:         149       3 77.88  -3.133  -3.133   -2.46
      6:         150       3 77.88  -1.383  -1.383   -1.91

# forecast_output_forecast_ARIMA_manual_group_numeric

    Code
      print({
        out <- code
      }, digits = digits)
    Message
      
      -- Starting `shapr::explain_forecast()` ----------------------------------------
      i Feature names extracted from the model contain `NA`.
        Consistency checks between model and data are therefore disabled.
      i `max_n_coalitions` is `NULL` or larger than `2^n_groups = 4`, and is
        therefore set to `2^n_groups = 4`.
      
      -- Explanation overview --
      
      * Model class: <fc_model>
      * v(S) estimation class: Monte Carlo integration
      * Approach: empirical
      * Procedure: Non-iterative
      * Number of Monte Carlo integration samples: 1000
      * Number of group-wise Shapley values: 2
      * Feature groups: Temp: {"Temp.1", "Temp.2"}; Wind.1: {"Wind.1", "Wind.2",
      "Wind.F1"}; Wind.2: {"Wind.1", "Wind.2", "Wind.F1", "Wind.F2"}
      * Number of observations to explain: 2
      
      -- Main computation started --
      
      i Using 4 of 4 coalitions. 
      i Coalitions split into 4 batches (mean 1 per batch). 
      v `shapr::explain_forecast()` finished.
    Output
         explain_idx horizon  none    Temp   Wind
               <int>   <int> <num>   <num>  <num>
      1:         149       1 77.88 -5.0952 -5.412
      2:         150       1 77.88 -1.7857 -3.850
      3:         149       2 77.88 -3.4712 -7.413
      4:         150       2 77.88 -0.5991 -2.877

# forecast_output_forecast_ARIMA_manual_group_numeric2

    Code
      print({
        out <- code
      }, digits = digits)
    Message
      
      -- Starting `shapr::explain_forecast()` ----------------------------------------
      i Feature names extracted from the model contain `NA`.
        Consistency checks between model and data are therefore disabled.
      i `max_n_coalitions` is `NULL` or larger than `2^n_groups = 4`, and is
        therefore set to `2^n_groups = 4`.
      
      -- Explanation overview --
      
      * Model class: <fc_model>
      * v(S) estimation class: Monte Carlo integration
      * Approach: empirical
      * Procedure: Non-iterative
      * Number of Monte Carlo integration samples: 1000
      * Number of group-wise Shapley values: 2
      * Feature groups: Group1.1: {"Wind.1", "Temp.1"}; Group1.2: {"Wind.1",
      "Temp.1", "Wind.F2"}; Group2: {"Wind.2", "Temp.2", "Wind.F1"}
      * Number of observations to explain: 2
      
      -- Main computation started --
      
      i Using 4 of 4 coalitions. 
      i Coalitions split into 4 batches (mean 1 per batch). 
      v `shapr::explain_forecast()` finished.
    Output
         explain_idx horizon  none   Group1 Group2
               <int>   <int> <num>    <num>  <num>
      1:         149       1 77.88 -2.85372 -7.654
      2:         150       1 77.88 -0.04031 -5.595
      3:         149       2 77.88 -2.44141 -8.443
      4:         150       2 77.88  1.22861 -4.705

