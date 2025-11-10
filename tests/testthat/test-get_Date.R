test_that("get_Date - input in ISO 8601 format", {
  expect_snapshot({
    my_date_1 <- RtsaPkg::get_Date(date_vals = "2020-03-12")
    my_date_1
    class(my_date_1)
  })
})

test_that("get_Date - input not in ISO 8601 format", {
  expect_snapshot({
    my_date_2 <- RtsaPkg::get_Date(
      date_vals = "January 21, 2017",
      date_format = "%B %d, %Y"
    )
    my_date_2
    class(my_date_2)
  })
})

test_that("get_Date - A vector of character string dates to be converted", {
  expect_snapshot({
    my_dates_v <- c("2018-01-01", "2018-02-01", "2018-03-01", "2018-04-01")
    my_dates <- RtsaPkg::get_Date(my_dates_v)
    print(my_dates)
    class(my_dates[[3]])
  })
})
