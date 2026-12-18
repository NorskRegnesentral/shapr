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
         explain_idx horizon  none  Temp.1 Temp.2   Wind.1  Wind.2 Wind.F1  Wind.F2
               <int>   <int> <num>   <num>  <num>    <num>   <num>   <num>    <num>
      1:         149       1 77.88 -0.7924 -5.003  0.34640 -2.3791 -2.6796       NA
      2:         150       1 77.88  1.0369 -3.296 -2.25284  0.3780 -1.5010       NA
      3:         149       2 77.88  0.1819 -6.486  0.02875 -2.1173 -2.2187 -0.98751
      4:         150       2 77.88  1.4425 -3.424 -2.05773  0.3766 -0.6899  0.31749
      5:         149       3 77.88 -1.1845 -5.810  0.33957 -1.0271 -2.0524 -0.07118
      6:         150       3 77.88  1.8803 -3.121 -1.66963  0.3270 -0.6954 -0.14871
         Wind.F3
           <num>
      1:      NA
      2:      NA
      3:      NA
      4:      NA
      5:  0.7505
      6: -0.5320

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
         explain_idx horizon  none Temp.1  Temp.2 Temp.3  Wind.1   Wind.2  Wind.3
               <int>   <int> <num>  <num>   <num>  <num>   <num>    <num>   <num>
      1:         149       1 77.88 -3.154 -4.1294 -1.466  0.9467 -1.15197  0.2555
      2:         150       1 77.88  3.537 -0.6275 -4.671 -1.5979  0.40269 -2.1616
      3:         149       2 77.88 -2.576 -5.4187 -1.372  0.8544 -1.78301  0.7963
      4:         150       2 77.88  3.255 -1.5089 -4.509 -1.9970 -0.02784 -1.3696
      5:         149       3 77.88 -3.785 -4.6665 -1.641  1.3047 -0.48013  0.1171
      6:         150       3 77.88  3.156 -0.8580 -4.522 -1.2621  0.31453 -1.2665
         Wind.F1  Wind.F2 Wind.F3
           <num>    <num>   <num>
      1: -1.8091       NA      NA
      2: -0.5169       NA      NA
      3: -1.8181 -0.28125      NA
      4:  0.6817  1.44160      NA
      5: -1.7941  0.18338  1.7066
      6: -0.1817 -0.05957  0.7199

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
      3:         149       2 77.88 -6.944 -3.5739  2.6725 -2.661
      4:         150       2 77.88 -3.344  0.4077  0.9050 -2.732
      5:         149       3 77.88 -7.800  0.6461  0.8661 -3.248
      6:         150       3 77.88 -2.682 -1.2744  3.0107 -2.543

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
         explain_idx horizon  none   Temp.1 Temp.2
               <int>   <int> <num>    <num>  <num>
      1:         149       1 77.88 -1.72731 -7.033
      2:         150       1 77.88 -0.22292 -4.492
      3:         149       2 77.88 -1.98586 -8.084
      4:         150       2 77.88 -0.06592 -5.013
      5:         149       3 77.88 -1.64712 -7.804
      6:         150       3 77.88  0.44217 -4.533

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
      3:         149       2 77.88 -4.4466 -7.153
      4:         150       2 77.88 -0.9695 -3.065
      5:         149       3 77.88 -6.9276 -2.128
      6:         150       3 77.88 -1.1614 -2.798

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
      3:         149       2 77.88  -5.053  -6.546      NA
      4:         150       2 77.88  -2.350  -1.684      NA
      5:         149       3 77.88  -3.243  -3.243  -2.570
      6:         150       3 77.88  -1.144  -1.144  -1.671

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
      3:         149       2 77.88 -4.4466 -7.153
      4:         150       2 77.88 -0.9695 -3.065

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
      3:         149       2 77.88 -2.13279 -9.466
      4:         150       2 77.88  1.60868 -5.643

# forecast_output_forecast_ARIMA_sampled_unpaired_numeric

    Code
      print({
        out <- code
      }, digits = digits)
    Message
      
      -- Starting `shapr::explain_forecast()` ----------------------------------------
      i Feature names extracted from the model contain `NA`.
        Consistency checks between model and data are therefore disabled.
      
      -- Explanation overview --
      
      * Model class: <fc_model>
      * v(S) estimation class: Monte Carlo integration
      * Approach: empirical
      * Procedure: Non-iterative
      * Number of Monte Carlo integration samples: 1000
      * Number of feature-wise Shapley values: 6
      * Number of observations to explain: 2
      
      -- Main computation started --
      
      i Using 20 of 64 coalitions. 
      i Coalitions split into 10 batches (mean 2 per batch). 
      v `shapr::explain_forecast()` finished.
    Output
         explain_idx horizon  none  Temp.1 Temp.2  Wind.1  Wind.2 Wind.F1 Wind.F2
               <int>   <int> <num>   <num>  <num>   <num>   <num>   <num>   <num>
      1:         149       1 77.88 -0.6795 -5.065  2.0966 -4.2816  -2.578      NA
      2:         150       1 77.88  0.6354 -2.580 -2.5245  0.4595  -1.626      NA
      3:         149       2 77.88 -1.9483 -3.863  2.3928 -2.3765  -5.099 -0.7053
      4:         150       2 77.88  0.5703 -2.947 -0.1521  0.1709  -1.431 -0.2461

