test_that("graph_acf() namespaces", {
  expect_true(requireNamespace("ggplot2", quietly = TRUE))
  expect_true(requireNamespace("RplotterPkg", quietly = TRUE))
  expect_true(requireNamespace("vdiffr", quietly = TRUE))
})

test_that("graph_acf() significant autoregression at lags 1 and 2 ", {
  expect_snapshot({
    set.seed(33)
    ar_2 <- arima.sim(list(ar = c(0.65, 0.3)), n = 1000)
    ar_2_df <- RtsaPkg::tsObj_to_dt(ar_2)

    a_plot <- RtsaPkg::graph_acf(
      df = ar_2_df,
      time_col = "time",
      value_col = "value",
      max_lag = 12,
      confid_level = 1.96,
      title = "Autocorrelations of Simulated ARIMA(2,0,0) Series",
      caption = "Observed time series",
      bold_y = 0.0,
      line_width = 0.6,
      line_color = "brown"
    )
  })
  expect_true(is.ggplot(a_plot))
  vdiffr::expect_doppelganger("graph_acf()", a_plot)
  expect_no_error(ggplot_build(a_plot))
})
