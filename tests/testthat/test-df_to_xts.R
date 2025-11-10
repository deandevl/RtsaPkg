test_that("df_to_xts() namespaces", {
  expect_true(requireNamespace("data.table", quietly = TRUE))
  expect_true(requireNamespace("xts", quietly = TRUE))
})

test_that("df_to_xts() erie_level", {
  expect_snapshot({
    erie_levels_xts <- RtsaPkg::df_to_xts(
      df = RtsaPkg::erie_levels,
      date_time_col = "date",
      data_cols = c("id", "level")
    )
    str(erie_levels_xts)
  })
})
