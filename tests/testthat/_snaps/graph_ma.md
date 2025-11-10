# graph_ma()-graph moving average using the Spencer 15-point weighted

    Code
      birth_dt <- RtsaPkg::tsObj_to_dt(astsa::birth)
      a_plot_2 <- RtsaPkg::graph_ma(df = birth_dt, time_col = "time", value_col = "value",
        ma_type = "spe", overlap = FALSE, title = "Spencer Moving Average of US Births",
        y_title = "Number", x_major_breaks = seq(as.Date("1948-01-01"), as.Date(
          "1979-01-01"), "5 year"), x_date_labels = "%Y", show_pts = FALSE,
        show_observe = FALSE)

