# all history into data/raw the first time, after that only what is new

library(dplyr)
library(lubridate)
source("R/data.R")

start <- as_datetime("2025-03-01 00:00:00")
show <- \(name, x) cat(name, nrow(x), "rows,", format(min(x$time)), "to", format(max(x$time)), "\n")
for (s in c("imbalance", "realtime", "forecasts")) show(s, update_cache(s, start, back = days(2)))
show("spot", update_cache("spot", Sys.time() - days(3), back = days(2)))
show("weather", update_cache("weather", start - days(60), back = days(3)))
