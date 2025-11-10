test_that("get_series_time()-Date time component of monthly live births from 1948 to 1979", {
  expect_snapshot({
    birth_time_Date <- RtsaPkg::get_series_time(series = astsa::birth)
    class(birth_time_Date)
    str(birth_time_Date)
  })
})

test_that("get_series_time()-yearmon time component of monthly live births from 1948 to 1979", {
  expect_snapshot({
    birth_time_yearmon <- RtsaPkg::get_series_time(
      series = astsa::birth, time_class = "yearmon")
    class(birth_time_yearmon)
    str(birth_time_yearmon)
  })
})
