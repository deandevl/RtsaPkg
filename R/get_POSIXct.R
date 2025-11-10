#' Function creates a POSIXct time object(s) for representing calendar
#' dates and times
#'
#' The function is just a simple wrapper around the
#'  \code{base::as.POSIXct()} as a reminder of the arguments required
#'  to implement the base function.
#'
#' @param time_vals A vector/object as character in date-time format or
#'  a numeric in seconds.
#' @param time_format A character string that defines the format of
#'   \code{time_vals} if different from the ISO 8601 format. The format
#'   string should follow the format string for \code{base::strptime()}.
#' @param time_origin A character string that sets the origin/start date
#'  for calculating the internal elapsed seconds representation of the time.
#'  The default in R is January 1, 1970.
#'
#' @return A POSIXct time object
#'
#' @examples
#' library(RtsaPkg)
#' # Simple single time conversion.
#' my_time_1 <- RtsaPkg::get_POSIXct("2020-03-12 22:03:28")
#' class(my_time_1)
#'
#' # Simple single time conversion that does not follow
#' #   ISO 8601 format. Setting the time_format parameter.
#' my_time_2 <- RtsaPkg::get_POSIXct("Monday, January 21, 2017 11:59:59 PM",
#'   time_format = "%A, %B %d, %Y %I:%M:%S %p")
#' class(my_time_2)
#'
#' # Convert to POSIXct for a data set that contains a mixture of time
#' # The date column alternates between Date and hourly Date-Time
#' # Data set is Texas demand for electricity
#' texas_electric_times <- RtsaPkg::get_POSIXct(time_vals = RtsaPkg::texas_electric$date)
#'
#' # Read in IBM stock market data
#' # Convert "TIME" column to POSIXct
#' ibm_time <- RtsaPkg::get_POSIXct(
#'  time_vals = RtsaPkg::trade_ibm$TIME,
#'  time_format = "%I:%M:%S",
#'  time_origin = "1970-01-01"
#' )
#'
#' @export
get_POSIXct <- function(time_vals = NULL, time_format = NULL, time_origin = NULL){
  try_formats <- c("%Y-%m-%d %H:%M:%S", "%Y/%m/%d %H:%M:%S","%Y-%m-%d %H:%M", "%Y/%m/%d %H:%M",
                   "%Y-%m-%d", "%Y:%m:%d")
  if(is.null(time_origin)){
    time_origin <- "1970-01-01"
  }
  if(!is.null(time_format)){
    times <- as.POSIXct(x = time_vals, format = time_format, origin = time_origin)
  }else{
    times <- as.POSIXct(x = time_vals, tryFormats = try_formats, origin = time_origin)
  }
  return(times)
}
