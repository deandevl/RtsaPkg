# get_series_time()-Date time component of monthly live births from 1948 to 1979

    Code
      birth_time_Date <- RtsaPkg::get_series_time(series = astsa::birth)
      class(birth_time_Date)
    Output
      [1] "Date"
    Code
      str(birth_time_Date)
    Output
       Date[1:373], format: "1948-01-01" "1948-02-01" "1948-03-01" "1948-04-01" "1948-05-01" ...

# get_series_time()-yearmon time component of monthly live births from 1948 to 1979

    Code
      birth_time_yearmon <- RtsaPkg::get_series_time(series = astsa::birth,
      time_class = "yearmon")
      class(birth_time_yearmon)
    Output
      [1] "yearmon"
    Code
      str(birth_time_yearmon)
    Output
       'yearmon' num [1:373] Jan 1948 Feb 1948 Mar 1948 Apr 1948 ...

