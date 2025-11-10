# graph_lead_lag()-simulate autoregressive processes AR(2) with coefficients 0.85 and -0.6858

    Code
      set.seed(33)
      ar_2_ts <- arima.sim(list(ar = c(0.85, -0.6858)), n = 300)
      ar_2_df <- RtsaPkg::tsObj_to_dt(ar_2_ts)
      str(ar_2_df)
    Output
      Classes 'data.table' and 'data.frame':	300 obs. of  2 variables:
       $ time : Date, format: "0001-01-01" "0002-01-01" ...
       $ value: num  -0.3834 0.5137 0.2109 -0.0356 -0.1714 ...
       - attr(*, ".internal.selfref")=<externalptr> 
    Code
      a_plot_2 <- RtsaPkg::graph_lead_lag(df = ar_2_df, time_col = "time", value_col = "value",
        direction = "lead", title = "Value(t) vs Value(t+k) for Simulated AR(2)",
        show_fit = TRUE)

