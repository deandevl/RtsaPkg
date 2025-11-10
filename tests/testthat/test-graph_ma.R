test_that("graph_ma() namespaces", {
  expect_true(requireNamespace("ggplot2", quietly = TRUE))
  expect_true(requireNamespace("RplotterPkg", quietly = TRUE))
  expect_true(requireNamespace("vdiffr", quietly = TRUE))
})

# test_that("graph_ma()-graph moving average of a simple series using a window length = 3",{
#   expect_snapshot({
#     simple_series <- data.frame(
#       dates = seq(as.Date("1990-01-01"), length = 10, by= "year"),
#       values = seq(1,10,1)
#     )
#     a_plot <- RtsaPkg::graph_ma(
#       df = simple_series,
#       time_col = "dates",
#       value_col = "values",
#       ma_type = "sma",
#       window_n = 3,
#       title = "Simple MA",
#       ma_caption = "Simple moving average with window order = 3",
#       ob_caption = "Observed series values = 1 to 10",
#       overlap = FALSE
#     )
#   })
#   expect_true(is.ggplot(a_plot))
#   vdiffr::expect_doppelganger("graph_ma()", a_plot)
#   expect_no_error(ggplot_build(a_plot))
# })

test_that("graph_ma()-graph moving average using the Spencer 15-point weighted",{
  expect_snapshot({
    birth_dt <- RtsaPkg::tsObj_to_dt(astsa::birth)
    a_plot_2 <- RtsaPkg::graph_ma(
      df = birth_dt,
      time_col = "time",
      value_col = "value",
      ma_type = "spe",
      overlap = FALSE,
      title = "Spencer Moving Average of US Births",
      y_title = "Number",
      x_major_breaks = seq(as.Date("1948-01-01"), as.Date("1979-01-01"), "5 year"),
      x_date_labels = "%Y",
      show_pts = FALSE,
      show_observe = FALSE
    )
  })
  expect_true(is.ggplot(a_plot_2))
  vdiffr::expect_doppelganger("graph_ma()", a_plot_2)
  expect_no_error(ggplot_build(a_plot_2))
})
