test_that("graph_acf() namespaces", {
  expect_true(requireNamespace("ggplot2", quietly = TRUE))
  expect_true(requireNamespace("RplotterPkg", quietly = TRUE))
  expect_true(requireNamespace("vdiffr", quietly = TRUE))
})

test_that("graph_dif()-datasets::AirPassengers", {
  expect_snapshot({
    AirPassengers_dt <- RtsaPkg::tsObj_to_dt(datasets::AirPassengers)

    a_plot <- RtsaPkg::graph_dif(
      df = AirPassengers_dt,
      time_col = "time",
      value_col = "value",
      title = "AirPassengers Series Differences at lag = 1",
      show_obs = TRUE,
      show_pts = FALSE
    )
  })
  expect_true(is.ggplot(a_plot))
  vdiffr::expect_doppelganger("graph_dif()", a_plot)
  expect_no_error(ggplot_build(a_plot))
})
