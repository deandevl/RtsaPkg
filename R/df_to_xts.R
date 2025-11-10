#' Function converts a data.frame to an xts time object
#'
#' The data.frame must have a time based Date or POSIXct column along
#'  with one or more data columns. Function returns an \code{xts} time object.
#'
#' @param df A data.frame containing time/Date column and data column(s)
#' @param  date_time_col The column name from \code{df} that is formatted either as time (such as POSIXct) or Date.
#' @param data_cols A string or vector string containing the name(s) of data columns from \code{df}.
#'
#' @return An \code{xts} time series object
#'
#' @examples
#' library(RtsaPkg)
#' library(data.table)
#' library(xts)
#' erie_levels_xts <- RtsaPkg::df_to_xts(
#'   df = RtsaPkg::erie_levels,
#'   date_time_col = "date",
#'   data_cols = c("id", "level")
#' )
#' str(erie_levels_xts)
#'
#' @importFrom data.table as.data.table
#' @importFrom xts xts
#'
#' @export

df_to_xts <- function(df, date_time_col, data_cols){
  dt <- data.table::as.data.table(df)
  the_data <- dt[,data_cols, with = FALSE]
  the_time_date <- dt[,date_time_col, with = FALSE]
  v_time_date <- the_time_date[[date_time_col]]

  return_xts <- xts::xts(the_data, order.by = v_time_date)
  return(return_xts)
}
