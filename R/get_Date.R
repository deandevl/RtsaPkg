#' Function creates Date time object(s) for representing calendar dates
#'
#' The function is just a simple wrapper around the
#'  \code{base::as.Date()} as a reminder of the arguments required
#'  to implement the base function. Provides a list of "try out"
#'  formats.
#'
#' @param date_vals A character string or vector of character
#'   strings of time in the assumed ISO 8601 format of "YYYY-mm-dd".
#' @param date_format A character string that defines the format of
#'   \code{date_vals} if different from the ISO 8601 format. The format
#'   string should follow the format string for \code{base::strptime()}.
#'
#' @return A Date object(s)
#'
#' @examples
#' library(RtsaPkg)
#' # Simple single date string to Date class conversion that follows
#' #  the ISO 8601 format.
#' my_date_1 <- RtsaPkg::get_Date(date_vals = "2020-03-12")
#' print(my_date_1)
#' class(my_date_1)
#'
#' # Simple single date string to Date class conversion that
#' #  does not follow ISO 8601 format. The date_format parameter
#' #  is specified.
#' my_date_2 <- RtsaPkg::get_Date(
#'  date_vals = "January 21, 2017",
#'  date_format = "%B %d, %Y"
#' )
#' print(my_date_2)
#'
#' # A vector of character string dates to be converted.
#' my_dates_v <- c("2018-01-01", "2018-02-01", "2018-03-01", "2018-04-01")
#' my_dates <- RtsaPkg::get_Date(my_dates_v)
#' print(my_dates)
#' class(my_dates[[3]])
#'
#' @export
get_Date <- function(date_vals = NULL, date_format = NULL){
  try_formats <- c("%Y-%m-%d", "%Y:%m:%d", "%Y/%m/%d", "%m/%d/%Y", "%m:%d:%Y")
  if(!is.null(date_format)){
    dates <- as.Date(x = date_vals, format = date_format)
  }else {
    dates <- as.Date(x = date_vals, tryFormats = try_formats)
  }
  return(dates)
}
