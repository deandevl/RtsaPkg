test_that("get_series_info() - Information on chicken prices 'ts' single variable time series", {
  expect_snapshot({
    chicken_ts_prices_info_lst <- RtsaPkg::get_series_info(series = astsa::chicken, n_obser = NULL)
    chicken_ts_prices_info_lst
  })
})

test_that("get_series_info() - Information on a multivariate time series with 260 daily closing prices sampled per year",{
  expect_snapshot({
    EURO_Stock_Market_info_lst <- RtsaPkg::get_series_info(series = datasets::EuStockMarkets)
    EURO_Stock_Market_info_lst
  })
})
