# get_series_info() - Information on chicken prices 'ts' single variable time series

    Code
      chicken_ts_prices_info_lst <- RtsaPkg::get_series_info(series = astsa::chicken,
      n_obser = NULL)
      chicken_ts_prices_info_lst
    Output
      $data
          cycle     time     x
          <num>    <num>  <ts>
       1:     8 2001.583 65.58
       2:     9 2001.667 66.48
       3:    10 2001.750 65.70
       4:    11 2001.833 64.33
       5:    12 2001.917 63.23
       6:     1 2002.000 62.94
       7:     2 2002.083 62.92
       8:     3 2002.167 62.73
       9:     4 2002.250 62.50
      10:     5 2002.333 63.35
      11:     6 2002.417 63.80
      12:     7 2002.500 64.21
      13:     8 2002.583 64.11
      
      $stats
                   name  class      delta  start    end  freq length  nvar
                 <char> <char>      <num> <char> <char> <num>  <int> <num>
      1: astsa::chicken     ts 0.08333333 2001 8 2016 7    12    180     1
      

# get_series_info() - Information on a multivariate time series with 260 daily closing prices sampled per year

    Code
      EURO_Stock_Market_info_lst <- RtsaPkg::get_series_info(series = datasets::EuStockMarkets)
      EURO_Stock_Market_info_lst
    Output
      $data
          cycle     time     DAX    SMI    CAC   FTSE
          <num>    <num>   <num>  <num>  <num>  <num>
       1:   130 1991.496 1628.75 1678.1 1772.8 2443.6
       2:   131 1991.500 1613.63 1688.5 1750.5 2460.2
       3:   132 1991.504 1606.51 1678.6 1718.0 2448.2
       4:   133 1991.508 1621.04 1684.1 1708.1 2470.4
       5:   134 1991.512 1618.16 1686.6 1723.1 2484.7
       6:   135 1991.515 1610.61 1671.6 1714.3 2466.8
       7:   136 1991.519 1630.75 1682.9 1734.5 2487.9
       8:   137 1991.523 1640.17 1703.6 1757.4 2508.4
       9:   138 1991.527 1635.47 1697.5 1754.0 2510.5
      10:   139 1991.531 1645.89 1716.3 1754.3 2497.4
      11:   140 1991.535 1647.84 1723.8 1759.8 2532.5
      12:   141 1991.538 1638.35 1730.5 1755.5 2556.8
      13:   142 1991.542 1629.93 1727.4 1758.1 2561.0
      
      $stats
                             name  class       delta    start      end  freq length
                           <char> <char>       <num>   <char>   <char> <num>  <int>
      1: datasets::EuStockMarkets    mts 0.003846154 1991 130 1998 169   260   1860
          nvar
         <int>
      1:     4
      

