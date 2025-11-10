library(usethis)
library(data.table)
library(here)

data_path <- file.path(here::here(), "data-raw", "eriedata.txt")
erie_levels <- data.table::fread(data_path) |>
  _[, `:=`(id = seq(1,31,1), date = as.Date(day, tryFormats = "Date"))]
usethis::use_data(erie_levels, overwrite = TRUE)
