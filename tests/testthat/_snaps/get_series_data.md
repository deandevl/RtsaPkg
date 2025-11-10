# get_series_data()-Get the data of a ts time object

    Code
      chicken_ts_data_v <- RtsaPkg::get_series_data(series = astsa::chicken)
      str(chicken_ts_data_v)
    Output
       num [1:180] 65.6 66.5 65.7 64.3 63.2 ...

# get_series_data()-Get the data from a multiple time series of measurements on blood

    Code
      blood_mts_data_mt <- RtsaPkg::get_series_data(series = astsa::blood)
      head(blood_mts_data_mt)
    Output
             WBC   PLT  HCT
      [1,] 2.332 4.470 30.0
      [2,] 1.887 4.334 30.0
      [3,] 2.079 4.093 28.5
      [4,] 1.820 4.602 34.5
      [5,] 1.820 4.410 34.0
      [6,] 1.529 4.322 32.0

