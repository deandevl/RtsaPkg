#' Retrieve the observations of a ts/zoo/xts time series object
#'
#' @description Function will retrieve the data of a
#'  \code{ts},\code{zoo} or \code{xts} object.
#'
#' @param series Either a \code{ts},\code{zoo} or \code{xts} time object.
#'
#' @return A numeric/character vector of observations
#'
#' @examples
#' # Get the data of a ts time object.
#' chicken_ts_data_v <- RtsaPkg::get_series_data(series = astsa::chicken)
#' str(chicken_ts_data_v)
#'
#' # Get the data from a multiple time series of measurements on blood
#' blood_mts_data_mt <- RtsaPkg::get_series_data(series = astsa::blood)
#' head(blood_mts_data_mt)
#'
#' @importFrom  zoo coredata is.zoo
#' @importFrom xts is.xts
#'
#' @export
get_series_data <- function(series = NULL){
  if(!stats::is.ts(series) & !xts::is.xts(series) & !zoo::is.zoo(series)){
    stop("Argument must be 'ts', 'zoo', or 'xts' time series object.")
  }
  return(zoo::coredata(series))
}
