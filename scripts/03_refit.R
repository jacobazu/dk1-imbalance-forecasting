# weekly: the models on the year before, to models/models.rds. the live run only loads them

library(dplyr)
library(tidyr)
library(lubridate)
library(xgboost)
source("R/holidays.R")
source("R/data.R")
source("R/features.R")
source("R/models.R")

now <- if (nzchar(Sys.getenv("NOW"))) ymd_hm(Sys.getenv("NOW"), tz = "UTC") else Sys.time()
imb <- update_cache("imbalance", "2025-03-01", back = days(2))
q <- make_quarters(imb, spot_series(imb, update_cache("spot", now - days(3), back = days(1))),
                   update_cache("weather", "2025-01-01", back = days(3)), dk_holidays(2025:2030)$date)
issues <- seq(floor_date(now, "15 min") - days(365) - hours(1), floor_date(now, "15 min") - hours(1), by = "15 min")
d <- make_rows(q, make_state(q, imb), update_cache("realtime", "2025-03-01", back = hours(2)),
               update_cache("forecasts", "2025-03-01", back = days(2)), issues, live_lag_dir, live_lag_px)
train <- d[complete.cases(d[, input_cols]) & !is.na(d$dir) & d$time < now - minutes(60), ]
m <- fit_all(train, as.integer(as_date(now)))
m$fitted_at <- now
m$rows <- nrow(train)
dir.create("models", showWarnings = FALSE)
saveRDS(m, "models/models.rds")
cat("refit on", nrow(train), "rows,", format(min(train$time)), "to", format(max(train$time)), "\n")
