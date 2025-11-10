# tsObj_to_dt()-datasets::AirPassengers

    Code
      airpass_dt <- RtsaPkg::tsObj_to_dt(datasets::AirPassengers)
      str(airpass_dt)
    Output
      Classes 'data.table' and 'data.frame':	144 obs. of  2 variables:
       $ time : Date, format: "1949-01-01" "1949-02-01" ...
       $ value: num  112 118 132 129 121 135 148 148 136 119 ...
       - attr(*, ".internal.selfref")=<externalptr> 

# tsObj_to_dt()-datasets::EuStockMarkets mts multi-series

    Code
      eustockmarket_dt <- RtsaPkg::tsObj_to_dt(datasets::EuStockMarkets)
      str(eustockmarket_dt)
    Output
      Classes 'data.table' and 'data.frame':	7440 obs. of  3 variables:
       $ id   : chr  "DAX" "DAX" "DAX" "DAX" ...
       $ time : POSIXct, format: "1991-06-30 22:18:27" "1991-07-02 08:01:32" ...
       $ value: num  1629 1614 1607 1621 1618 ...
       - attr(*, ".internal.selfref")=<externalptr> 

