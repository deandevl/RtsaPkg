library(usethis)
library(data.table)
library(here)

# Read in IBM stock market data
data_path <- file.path(here::here(), "data-raw", "trade_ibm.csv")
trade_ibm <- data.table::fread(data_path)
usethis::use_data(trade_ibm, overwrite = TRUE)
