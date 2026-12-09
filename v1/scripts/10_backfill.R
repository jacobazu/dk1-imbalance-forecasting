# hours and days the live run missed (github down from 7 dec 2026, before that the laptop never got the rows), made
# afterwards the way 07_live.R would have: data cut at the time of the run (as LOCAL=1), models fit as of the first
# missed hour on the year before. to forecasts/intraday_backfill.csv and dayahead_backfill.csv, never the live logs.
# rows already in a live log or a backfill file are skipped.
#   Rscript scripts/10_backfill.R 2026-12-05T12:00   first missed hour (utc)

library(dplyr)
library(tidyr)
library(readr)
library(lubridate)
library(xgboost)
source("R/get_eds.R")
source("R/weather.R")
source("R/download.R")
source("R/holidays.R")
source("R/features.R")
source("R/direction.R")
source("R/intraday.R")
source("R/spread.R")
source("R/live.R")

first <- ymd_hm(commandArgs(TRUE)[1], tz = "UTC")
last  <- floor_date(Sys.time(), "hour") - hours(1)
made  <- paste("backfilled", format(Sys.time(), "%Y-%m-%d %H:%M", tz = "UTC"))

# everything once, cut per run below
all <- get_live_data(Sys.time(), 400)

# what a run at `now` could see
cut_at <- function(now) {
  dk <- with_tz(now, "Europe/Copenhagen")
  known_to <- as_datetime(as_date(dk) + if (hour(dk) >= 13) 2 else 1, tz = "Europe/Copenhagen")   # tomorrow after the auction
  list(imb     = filter(all$imb, time < now - minutes(30)),
       spot    = filter(all$spot, time < known_to),
       rt      = filter(all$rt, time < now - minutes(10)),
       fc      = filter(all$fc, ymd_hms(HourUTC, tz = "UTC") < known_to),
       weather = filter(all$weather, time <= now + hours(48)))
}

models <- fit_models(cut_at(first), first)

add <- function(new, file, live, keys) {
  if (is.null(new) || nrow(new) == 0) return(invisible())
  new <- mutate(new, made_utc = made, .before = 1) |>
    mutate(across(where(\(x) is.double(x) && !inherits(x, c("POSIXt", "Date"))), \(x) round(x, 4)))
  for (f in c(live, file)) if (file.exists(f))
    new <- anti_join(new, read_csv(f, show_col_types = FALSE, col_types = cols(made_utc = col_character())), by = keys)
  if (nrow(new) == 0) return(invisible())
  old <- if (file.exists(file)) read_csv(file, show_col_types = FALSE, col_types = cols(made_utc = col_character()))
  write_csv(bind_rows(old, new), file)
  cat(file, "+", nrow(new), "rows\n")
}

# every missed hour, as the run at :07
for (issue in as.list(seq(first, last, by = "hour"))) {
  now <- issue + minutes(7)
  fi <- tryCatch(forecast_intraday(models, cut_at(now), issue), error = \(e) { message(format(issue), ": ", conditionMessage(e)); NULL })
  if (!is.null(fi)) add(filter(fi, time > now), "forecasts/intraday_backfill.csv", "forecasts/intraday_log.csv",
                        c("issue", "time", "model"))
}

# every missed day-ahead, as the 13:07 run the day before
d1 <- as_date(with_tz(first, "Europe/Copenhagen")) + 1
d2 <- as_date(with_tz(last, "Europe/Copenhagen"))
for (D in if (d1 <= d2) as.list(seq(d1, d2, by = "day")) else list()) {   # none when every missed hour is today
  now <- with_tz(as_datetime(paste(D - 1, "13:07:00"), tz = "Europe/Copenhagen"), "UTC")
  if (now < first || now > last) next
  fd <- tryCatch(forecast_dayahead(models, cut_at(now), D), error = \(e) { message(format(D), ": ", conditionMessage(e)); NULL })
  add(fd, "forecasts/dayahead_backfill.csv", "forecasts/dayahead_log.csv", c("date", "time", "model"))
}

# scored like the live logs, in a file of their own
actual <- all$imb |> filter(!is.na(DominatingDirection)) |> transmute(time, dir = DominatingDirection)
sc <- function(f, horizon_of) if (file.exists(f)) {
  x <- read_csv(f, show_col_types = FALSE, col_types = cols(made_utc = col_character()))
  x$horizon <- horizon_of(x)
  x |> inner_join(actual, by = "time") |> mutate(ll = log_loss(cbind(down, none, up), dir)) |>
    select(time, horizon, model, ll) |> pivot_wider(names_from = model, values_from = ll, names_prefix = "ll_")
}
scored <- bind_rows(sc("forecasts/intraday_backfill.csv", \(x) paste0(x$bucket - 1, "-", x$bucket, "h")),
                    sc("forecasts/dayahead_backfill.csv", \(x) rep("day-ahead", nrow(x))))
if (nrow(scored) > 0) write_csv(scored, "results/backfill_scored.csv")
