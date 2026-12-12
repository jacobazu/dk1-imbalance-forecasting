# inputs. a forecast is issued at T (:00 :15 :30 :45) for the quarters starting at T+15, T+30, T+45. it knows the
# direction, satisfied demand and afrr up to the quarter lag_dir quarters before T, the price up to lag_px before T,
# the power system right now up to T, and the spot prices, energinet's forecasts and weather made the day before

library(dplyr)
library(tidyr)
library(lubridate)

# energinet changed the imbalance price rules on 4 mar 2026 (single price, new mfrr platform)
rule_change <- as_datetime("2026-03-04 00:00:00", tz = "Europe/Copenhagen")
ahead <- 1:3
# the live run's lags (quarters before T) and minutes after T it starts. what energinet has out at that minute
live_lag_dir <- 1
live_lag_px  <- 2
live_run_at  <- 10
# when energinet is late: the same models on data one quarter older
late_lag_dir <- 2
late_lag_px  <- 3

# one row per quarter: spot, what happened (direction, spread = imbalance price - spot), calendar, weather
make_quarters <- function(imb, spot, weather, holidays) {
  w <- weather |>
    transmute(hour_utc = time,
              ms    = rowMeans(across(starts_with("wind_"))) / 3.6,   # km/h to m/s
              wpow  = pmin(pmax((ms - 3) / (12 - 3), 0), 1)^3,         # simple power curve
              solar = rowMeans(across(starts_with("solar_")))) |>
    select(-ms)
  spot |>
    left_join(imb |> transmute(time, dir = DominatingDirection, spread = ImbalancePriceEUR - SpotPriceEUR,
                               price = ImbalancePriceEUR), by = "time") |>
    mutate(local    = with_tz(time, "Europe/Copenhagen"),
           date     = as_date(local),
           hour     = hour(local),
           qh       = minute(local) %/% 15,
           wday     = wday(local, week_start = 1),
           holiday  = as.numeric(date %in% holidays),
           new_rule = as.numeric(time >= rule_change),
           hour_utc = floor_date(time, "hour")) |>
    left_join(w, by = "hour_utc") |>
    select(-hour_utc, -local) |>
    arrange(time) |>
    group_by(date) |>
    mutate(spot_rel  = spot - mean(spot),
           spot_rank = (rank(spot) - 1) / (n() - 1),
           spot_diff = spot - lag(spot, default = first(spot))) |>
    ungroup() |>
    mutate(spot_neg = as.numeric(spot < 0))
}
base_cols <- c("hour", "qh", "wday", "holiday", "new_rule", "spot", "spot_rel", "spot_rank", "spot_diff",
               "spot_neg", "wpow", "solar")

# the system state per quarter, in two parts that arrive at different times
make_state <- function(q, imb) {
  grid <- tibble(time = seq(min(q$time), max(q$time), by = "15 min"))
  x <- grid |>
    left_join(q |> select(time, dir, spread), by = "time") |>
    left_join(imb |> transmute(time, sd = SatisfiedDemand, afrr_up = aFRRUpMW, afrr_down = aFRRDownMW), by = "time")
  roll <- function(v, k) as.numeric(stats::filter(v, rep(1 / k, k), sides = 1))
  list(dir = x |> transmute(dir_time   = time,
                            last_down  = as.numeric(dir == -1), last_up = as.numeric(dir == 1),
                            up_1h      = roll(dir == 1, 4),  down_1h = roll(dir == -1, 4),
                            up_4h      = roll(dir == 1, 16), down_4h = roll(dir == -1, 16),
                            sd_last    = asinh(sd / 100), sd_1h = asinh(roll(sd, 4) / 100),
                            afrr_up_1h = roll(afrr_up, 4) / 10, afrr_down_1h = roll(afrr_down, 4) / 10),
       px  = x |> transmute(px_time     = time, last_spread = spread,
                            spread_last = asinh(spread / 50), spread_1h = asinh(roll(abs(spread), 4) / 50)))
}
state_cols <- c("last_down", "last_up", "up_1h", "down_1h", "up_4h", "down_4h", "sd_last", "sd_1h",
                "afrr_up_1h", "afrr_down_1h", "spread_last", "spread_1h", "lead", "down_x_lead", "up_x_lead")

# the power system per 5 minutes: afrr, wind and solar minus energinet's day-ahead forecast, flows out of dk1 (mw)
grid_frame <- function(rt, fc) {
  # dk1 + dk2: the right-now wind and solar are for all of denmark
  da <- fc |>
    group_by(time, ForecastType) |>
    summarise(da = sum(ForecastDayAhead), .groups = "drop") |>
    pivot_wider(names_from = ForecastType, values_from = da) |>
    rename(hour = time)
  rt |>
    mutate(hour = floor_date(time, "hour")) |>
    left_join(da, by = "hour") |>
    transmute(time, afrr = aFRR_ActivatedDK1,
              wind_err  = OffshoreWindPower + OnshoreWindPower - `Offshore Wind` - `Onshore Wind`,
              solar_err = SolarPower - Solar,
              flow_de = Exchange_DK1_DE, flow_no = Exchange_DK1_NO, flow_se = Exchange_DK1_SE,
              flow_nl = Exchange_DK1_NL, flow_dk2 = Exchange_DK1_DK2) |>
    arrange(time)
}

# the same up to T, as model inputs: means of the last 15 or 60 minutes, scaled
make_realtime <- function(rt, fc, issue_times) {
  x <- grid_frame(rt, fc)
  # mean of the last k 5-minute values before T
  win <- function(v, k) {
    idx <- findInterval(as.numeric(issue_times) - 1, as.numeric(x$time))
    cs <- c(0, cumsum(ifelse(is.na(v), 0, v))); cn <- c(0, cumsum(!is.na(v)))
    lo <- pmax(idx - k, 0)
    out <- (cs[idx + 1] - cs[lo + 1]) / (cn[idx + 1] - cn[lo + 1])
    out[!is.finite(out)] <- NA
    out
  }
  tibble(issue     = issue_times,
         afrr_15   = asinh(win(x$afrr, 3) / 50),  afrr_60 = asinh(win(x$afrr, 12) / 50),
         wind_err  = win(x$wind_err, 12) / 1000,  solar_err = win(x$solar_err, 12) / 1000,
         flow_de   = win(x$flow_de, 12) / 1000,   flow_no = win(x$flow_no, 12) / 1000,
         flow_se   = win(x$flow_se, 12) / 1000,   flow_nl = win(x$flow_nl, 12) / 1000,
         flow_dk2  = win(x$flow_dk2, 12) / 1000)
}
realtime_cols <- c("afrr_15", "afrr_60", "wind_err", "solar_err", "flow_de", "flow_no", "flow_se", "flow_nl", "flow_dk2")
input_cols <- c(base_cols, state_cols, realtime_cols)

# one row per issue and quarter ahead. lead = quarters after the last known direction
make_rows <- function(q, state, rt, fc, issue_times, lag_dir, lag_px) {
  crossing(issue = issue_times, ahead = ahead) |>
    mutate(time = issue + minutes(15 * ahead), dir_time = issue - minutes(15 * lag_dir),
           px_time = issue - minutes(15 * lag_px), lead = ahead + lag_dir) |>
    inner_join(q, by = "time") |>
    inner_join(state$dir, by = "dir_time") |>
    inner_join(state$px, by = "px_time") |>
    mutate(down_x_lead = last_down * lead, up_x_lead = last_up * lead) |>
    left_join(make_realtime(rt, fc, issue_times), by = "issue")
}
