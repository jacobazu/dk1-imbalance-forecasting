# backtest: an issue every quarter, the same forecasts the live run makes, models refit weekly from 1 nov 2025 on
# the year before. results/backtest_direction.csv and backtest_price.csv, rows in data/processed/backtest.rds.
#   LAG_DIR, LAG_PX: quarters before T for the last known direction and price (the live run's)
#   LATE=1: the late models' lags, to results/backtest_late_*.csv

library(dplyr)
library(tidyr)
library(readr)
library(lubridate)
library(parallel)
source("R/parallel.R")
source("R/holidays.R")
source("R/data.R")
source("R/features.R")
source("R/models.R")

late <- Sys.getenv("LATE") == "1"
name <- if (late) "backtest_late" else "backtest"
lag_dir <- as.integer(Sys.getenv("LAG_DIR", if (late) late_lag_dir else live_lag_dir))
lag_px  <- as.integer(Sys.getenv("LAG_PX", if (late) late_lag_px else live_lag_px))

imb <- readRDS("data/raw/imbalance.rds")
q <- make_quarters(imb, spot_series(imb, readRDS("data/raw/spot.rds")), readRDS("data/raw/weather.rds"),
                   dk_holidays(2025:2027)$date)
known  <- q |> filter(!is.na(dir), !is.na(spread))
issues <- seq(as_datetime("2025-03-12 00:00:00"), max(known$time) - hours(1), by = "15 min")
d <- make_rows(q, make_state(q, imb), readRDS("data/raw/realtime.rds"), readRDS("data/raw/forecasts.rds"),
               issues, lag_dir, lag_px)
d <- d[complete.cases(d[, input_cols]), ]
cat(nrow(d), "rows,", n_distinct(d$issue), "issues\n")

window <- 365
cores  <- as.integer(Sys.getenv("CORES", max(1, detectCores() - 1)))
refits <- seq(as_datetime("2025-11-01 00:00:00", tz = "Europe/Copenhagen"), max(d$issue), by = "7 days")
if (nzchar(Sys.getenv("LAST_REFITS"))) refits <- tail(refits, as.integer(Sys.getenv("LAST_REFITS")))   # quick test

t0 <- Sys.time()
out <- par_lapply(refits, \(R) tryCatch({
  train <- d |> filter(time < R - minutes(60), time >= R - days(window), !is.na(dir))
  test  <- d |> filter(issue >= R, issue < R + days(7))
  if (nrow(test) == 0) return(NULL)
  m <- fit_all(train, as.integer(as_date(R)))
  key <- test |> select(issue, time, ahead, spot)
  bind_rows(predict_all(m, test, known, lag_px),
            mutate(key, kind = "price", model = "spot", q50 = 0),
            mutate(key, kind = "price", model = "last", q50 = test$last_spread))
}, error = \(e) { message("refit ", R, ": ", conditionMessage(e)); NULL }), cores = cores)
cat("done in", round(difftime(Sys.time(), t0, units = "mins"), 1), "minutes\n")

fc <- bind_rows(out) |> left_join(q |> select(time, dir, spread), by = "time")
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
saveRDS(fc, paste0("data/processed/", name, ".rds"))
dir.create("results", showWarnings = FALSE)
info <- tibble(lag_dir = lag_dir, lag_px = lag_px, from = format(min(fc$issue)), to = format(max(fc$issue)),
               refits = length(refits), made = format(Sys.time(), "%Y-%m-%d %H:%M", tz = "UTC"))

# direction: log loss, and skill against clim
dirs <- fc |>
  filter(kind == "direction", !is.na(dir)) |>
  mutate(ll = log_loss(cbind(down, none, up), dir)) |>
  group_by(ahead, model) |>
  summarise(log_loss = mean(ll), n = n(), .groups = "drop") |>
  group_by(ahead) |>
  mutate(skill = 1 - log_loss / log_loss[model == "clim"]) |>
  ungroup()

# price: on the quarters every guess covers. error in €/MWh (spot is known, so the price error = the spread error)
pr <- fc |> filter(kind == "price", !is.na(spread), !is.na(q50))
common <- pr |> count(issue, time) |> filter(n == n_distinct(pr$model)) |> select(issue, time)
price <- pr |>
  semi_join(common, by = c("issue", "time")) |>
  mutate(err = abs(spread - q50), lean = lean_of(q50)) |>
  group_by(ahead, model) |>
  summarise(mae = mean(err), median_err = median(err), pinball = mean(pinball(spread, q10, q50, q90)),
            inside_10_90 = mean(spread >= q10 & spread <= q90), leaned = mean(lean != 0),
            lean_right = mean((sign(spread) == lean)[lean != 0]), n = n(), .groups = "drop")

# per month: how often the lean was on the side the imbalance price ended up on (no price assumed for a trade)
monthly <- pr |>
  semi_join(common, by = c("issue", "time")) |>
  filter(model %in% c("q", "mix", "last")) |>
  mutate(month = floor_date(as_date(with_tz(time, "Europe/Copenhagen")), "month"), lean = lean_of(q50)) |>
  filter(lean != 0) |>
  group_by(month, ahead, model) |>
  summarise(leaned = n(), right = round(mean(sign(spread) == lean), 4), .groups = "drop")
write_csv(monthly, paste0("results/", name, "_monthly.csv"))
write_csv(info, paste0("results/", name, "_info.csv"))
write_csv(mutate(dirs, across(c(log_loss, skill), \(x) round(x, 4))), paste0("results/", name, "_direction.csv"))
write_csv(mutate(price, across(mae:lean_right, \(x) round(x, 4))), paste0("results/", name, "_price.csv"))
print(as.data.frame(dirs), digits = 4)
print(as.data.frame(price |> arrange(ahead, mae)), digits = 4)
