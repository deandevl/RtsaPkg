test_that("get_POSIXct - simple single time conversion that does follow ISO 8601 format", {
  expect_snapshot({
    my_time_1 <- RtsaPkg::get_POSIXct("2020-03-12 22:03:28")
    my_time_1
    class(my_time_1)
  })
})

test_that("get_POSIXct - simple single time conversion that does not follow ISO 8601 format",{
  expect_snapshot({
    my_time_2 <- RtsaPkg::get_POSIXct("Monday, January 21, 2017 11:59:59 PM",
      time_format = "%A, %B %d, %Y %I:%M:%S %p")
    my_time_2
    class(my_time_2)
  })
})

test_that("get_POSIXct - data set that contains a mixture of time", {
  expect_snapshot({
    texas_electric_times <- RtsaPkg::get_POSIXct(time_vals = RtsaPkg::texas_electric$date)
    str(texas_electric_times)
  })
})

test_that("get_POSIXct - convert IBM stocks 'TIME' column to POSIXct",{
  expect_snapshot({
    ibm_time <- RtsaPkg::get_POSIXct(
      time_vals = RtsaPkg::trade_ibm$TIME,
      time_format = "%I:%M:%S",
      time_origin = "1970-01-01"
    )
    str(ibm_time)
  })
})
