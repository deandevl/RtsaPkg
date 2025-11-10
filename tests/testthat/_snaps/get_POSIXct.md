# get_POSIXct - simple single time conversion that does follow ISO 8601 format

    Code
      my_time_1 <- RtsaPkg::get_POSIXct("2020-03-12 22:03:28")
      my_time_1
    Output
      [1] "2020-03-12 22:03:28 EDT"
    Code
      class(my_time_1)
    Output
      [1] "POSIXct" "POSIXt" 

# get_POSIXct - simple single time conversion that does not follow ISO 8601 format

    Code
      my_time_2 <- RtsaPkg::get_POSIXct("Monday, January 21, 2017 11:59:59 PM",
        time_format = "%A, %B %d, %Y %I:%M:%S %p")
      my_time_2
    Output
      [1] "2017-01-21 23:59:59 EST"
    Code
      class(my_time_2)
    Output
      [1] "POSIXct" "POSIXt" 

# get_POSIXct - data set that contains a mixture of time

    Code
      texas_electric_times <- RtsaPkg::get_POSIXct(time_vals = RtsaPkg::texas_electric$
        date)
      str(texas_electric_times)
    Output
       POSIXct[1:1393], format: "2021-01-01" "2021-01-01" "2021-01-01" "2021-01-01" "2021-01-01" ...

# get_POSIXct - convert IBM stocks 'TIME' column to POSIXct

    Code
      ibm_time <- RtsaPkg::get_POSIXct(time_vals = RtsaPkg::trade_ibm$TIME,
      time_format = "%I:%M:%S", time_origin = "1970-01-01")
      str(ibm_time)
    Output
       POSIXct[1:98], format: "2025-11-09 08:00:00" "2025-11-09 08:01:13" "2025-11-09 08:01:21" ...

