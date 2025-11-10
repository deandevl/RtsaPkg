library(usethis)
library(data.table)
library(here)

# Convert to POSIXct for a data set that contains a mixture of time
# The date column alternates between Date and hourly Date-Time
# Data set is Texas demand for electricity
data_path <- file.path(here::here(), "data-raw", "texas-electric-demand.csv")
texas_electric <- data.table::fread(data_path)
usethis::use_data(texas_electric, overwrite = TRUE)
