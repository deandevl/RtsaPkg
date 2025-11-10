# get_Date - input in ISO 8601 format

    Code
      my_date_1 <- RtsaPkg::get_Date(date_vals = "2020-03-12")
      my_date_1
    Output
      [1] "2020-03-12"
    Code
      class(my_date_1)
    Output
      [1] "Date"

# get_Date - input not in ISO 8601 format

    Code
      my_date_2 <- RtsaPkg::get_Date(date_vals = "January 21, 2017", date_format = "%B %d, %Y")
      my_date_2
    Output
      [1] "2017-01-21"
    Code
      class(my_date_2)
    Output
      [1] "Date"

# get_Date - A vector of character string dates to be converted

    Code
      my_dates_v <- c("2018-01-01", "2018-02-01", "2018-03-01", "2018-04-01")
      my_dates <- RtsaPkg::get_Date(my_dates_v)
      print(my_dates)
    Output
      [1] "2018-01-01" "2018-02-01" "2018-03-01" "2018-04-01"
    Code
      class(my_dates[[3]])
    Output
      [1] "Date"

