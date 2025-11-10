# df_to_xts() erie_level

    Code
      erie_levels_xts <- RtsaPkg::df_to_xts(df = RtsaPkg::erie_levels, date_time_col = "date",
      data_cols = c("id", "level"))
      str(erie_levels_xts)
    Output
      An xts object on 2025-10-01 / 2025-10-31 containing: 
        Data:    double [31, 2]
        Columns: id, level
        Index:   Date [31] (TZ: "UTC")

