test_that("graph_acf() namespaces", {
  expect_true(requireNamespace("ggplot2", quietly = TRUE))
  expect_true(requireNamespace("RplotterPkg", quietly = TRUE))
  expect_true(requireNamespace("vdiffr", quietly = TRUE))
})

# test_that("graph_lead_lag()-simulate autoregressive processes AR(1) with coefficients 0.85", {
#   expect_snapshot({
#     set.seed(33)
#     # simulate autoregressive processes AR(1) with coefficients 0.85
#     # use the defaults of the function where direction is "lag" and
#     # lags are n_vector = c(1,2,3,4)
#     ar_1_ts <- arima.sim(list(ar = 0.85), n = 300)
#     ar_1_df <- RtsaPkg::tsObj_to_dt(ar_1_ts)
#     str(ar_1_df)
#     a_plot_1 <- RtsaPkg::graph_lead_lag(
#       df = ar_1_df,
#       time_col = "time",
#       value_col = "value",
#       title = "Value(t) vs Value(t-k) for Simulated AR(1)",
#       show_fit = TRUE
#     )
#   })
#   expect_true(is.ggplot(a_plot_1))
#   vdiffr::expect_doppelganger("graph_lead_lag()", a_plot_1)
#   expect_no_error(ggplot_build(a_plot_1))
# })

test_that("graph_lead_lag()-simulate autoregressive processes AR(2) with coefficients 0.85 and -0.6858",{
  expect_snapshot({
    set.seed(33)
    # simulate autoregressive processes AR(2) with coefficients 0.85 and -0.6858
    # set the direction to "lead" and use default leads n_vector = c(1,2,3,4)
    ar_2_ts <- arima.sim(list(ar = c(0.85, -0.6858)), n = 300)
    ar_2_df <- RtsaPkg::tsObj_to_dt(ar_2_ts)
    str(ar_2_df)
    a_plot_2 <- RtsaPkg::graph_lead_lag(
      df = ar_2_df,
      time_col = "time",
      value_col = "value",
      direction = "lead",
      title = "Value(t) vs Value(t+k) for Simulated AR(2)",
      show_fit = TRUE
    )
  })
  expect_true(is.ggplot(a_plot_2))
  vdiffr::expect_doppelganger("graph_lead_lag()", a_plot_2)
  expect_no_error(ggplot_build(a_plot_2))
})
