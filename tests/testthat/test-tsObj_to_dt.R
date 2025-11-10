test_that("tsObj_to_dt() namespaces", {
  expect_true(requireNamespace("tsbox", quietly = TRUE))
})

test_that("tsObj_to_dt()-datasets::AirPassengers", {
  expect_snapshot({
    airpass_dt <- RtsaPkg::tsObj_to_dt(datasets::AirPassengers)
    str(airpass_dt)
  })
})

test_that("tsObj_to_dt()-datasets::EuStockMarkets mts multi-series", {
  expect_snapshot({
    eustockmarket_dt <- RtsaPkg::tsObj_to_dt(datasets::EuStockMarkets)
    str(eustockmarket_dt)
  })
})
