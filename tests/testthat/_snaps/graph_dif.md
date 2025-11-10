# graph_dif()-datasets::AirPassengers

    Code
      AirPassengers_dt <- RtsaPkg::tsObj_to_dt(datasets::AirPassengers)
      a_plot <- RtsaPkg::graph_dif(df = AirPassengers_dt, time_col = "time",
        value_col = "value", title = "AirPassengers Series Differences at lag = 1",
        show_obs = TRUE, show_pts = FALSE)

