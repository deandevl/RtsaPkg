test_that("graph_acf() namespaces", {
  expect_true(requireNamespace("ggplot2", quietly = TRUE))
  expect_true(requireNamespace("RplotterPkg", quietly = TRUE))
  expect_true(requireNamespace("vdiffr", quietly = TRUE))
})

test_that("graph_decompose() AirPassengers data set", {
  expect_snapshot({
    # plot the observed AirPassengers data set and its time series components
    a_plot <- RtsaPkg::graph_decompose(
      series_ts = datasets::AirPassengers,
      type_comp = "multiplicative",
      title = "AirPassengers Data Set",
      x_title = "Year"
    )
  })
  expect_true(is.ggplot(a_plot))
  vdiffr::expect_doppelganger("graph_decompose()", a_plot)
  expect_no_error(ggplot_build(a_plot))
})
