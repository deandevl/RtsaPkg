#' @title erie_levels data frame
#'
#' @description
#' Data are measurements of Lake Erie water levels for the month
#'   of October, 2025.
#'
#' \tabular{ll}{
#'   \strong{day} \tab Doy of the month in October, 2025 as a string. \cr
#'   \strong{id} \tab A numeric id for each day. \cr
#'   \strong{level} \tab Level of Lake Erie. \cr
#'   \strong{date} \tab Day of the month in Date format.
#' }
#' @source \url{https://erie.uslakes.info/Level/Calendar/2025/10/}
"erie_levels"

#' @title texas_electric data frame
#'
#' @description
#' Data set is Texas demand for electricity.
#' The date column alternates between Date and hourly Date-Time
#'
#' \tabular{ll}{
#'   \strong{id} \tab Observation id. \cr
#'   \strong{name} \tab Observation label \cr
#'   \strong{date} \tab Observation time string \cr
#'   \strong{value} \tab Observation's electric usage \cr
#' }
"texas_electric"

#' @title trade_ibm data frame
#'
#' @description
#' IBM stock market data
#'
#' \tabular{ll}{
#'   \strong{TIME} \tab Observation time string \cr
#'   \strong{PRICE} \tab Observation stock price \cr
#'   \strong{G127}  \tab numeric \cr
#'   \strong{CORR} \tab numeric \cr
#'   \strong{COND} \tab character \cr
#'   \strong{EX} \tab character \cr
#'   \strong{SIZE} \tab numeric \cr
#' }
"trade_ibm"

