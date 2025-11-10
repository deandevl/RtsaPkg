test_that("get_series_data()-Get the data of a ts time object", {
  expect_snapshot({
    chicken_ts_data_v <- RtsaPkg::get_series_data(series = astsa::chicken)
    str(chicken_ts_data_v)
  })
})

test_that("get_series_data()-Get the data from a multiple time series of measurements on blood",{
  expect_snapshot({
    blood_mts_data_mt <- RtsaPkg::get_series_data(series = astsa::blood)
    head(blood_mts_data_mt)
  })
})
