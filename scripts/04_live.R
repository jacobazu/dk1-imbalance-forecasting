# live, every quarter a few minutes after T: the imbalance price and direction for T+15, T+30 and T+45.
# forecasts/live.csv is append-only. also writes what the desk shows of now: live/quarters.csv (the last day's
# quarters) and live/grid.csv (the power system, last 2 hours), and results/outcomes.csv. NOW = time to run as

library(dplyr)
library(tidyr)
library(readr)
library(lubridate)
library(xgboost)
source("R/holidays.R")
source("R/data.R")
source("R/features.R")
source("R/models.R")

t0    <- Sys.time()
now   <- if (nzchar(Sys.getenv("NOW"))) ymd_hm(Sys.getenv("NOW"), tz = "UTC") else Sys.time()
issue <- floor_date(now, "15 min")
made  <- format(now, "%Y-%m-%d %H:%M", tz = "UTC")
iso   <- \(x) format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")   # the server's clock is danish

# the newest data. energinet's forecasts once an hour, weather every 6 hours, the rest every run
# once a day 30 days back: energinet sometimes fills in a price a day or more late
imb <- update_cache("imbalance", "2025-03-01",
                    back = if (hour(issue) == 3 && minute(issue) == 0) days(30) else hours(6))
rt  <- update_cache("realtime", "2025-03-01", back = minutes(30))
sp  <- update_cache("spot", now - days(3), back = hours(12))
fc  <- if (minute(issue) == 0) update_cache("forecasts", "2025-03-01", back = days(1)) else readRDS("data/raw/forecasts.rds")
w   <- if (minute(issue) == 0 && hour(issue) %% 6 == 0) update_cache("weather", "2025-01-01", back = days(3)) else
  readRDS("data/raw/weather.rds")

m <- readRDS("models/models.rds")
q <- make_quarters(imb, spot_series(imb, sp), w, dk_holidays(2025:2030)$date)
state <- make_state(q, imb)
rows <- make_rows(q, state, rt, fc, issue, live_lag_dir, live_lag_px)
ok <- complete.cases(rows[, input_cols])
lag_px <- live_lag_px
# energinet late: the late models, on data one quarter older
late <- FALSE
if ((!all(ok) || nrow(rows) == 0) && !is.null(m$late)) {
  rows2 <- make_rows(q, state, rt, fc, issue, late_lag_dir, late_lag_px)
  if (nrow(rows2) > 0 && all(complete.cases(rows2[, input_cols]))) {
    late <- TRUE
    rows <- rows2; ok <- rep(TRUE, nrow(rows2)); m_use <- m$late; lag_px <- late_lag_px
  }
}
if (!late) m_use <- m
saved <- FALSE

append_csv <- function(new, file, keys) {
  if (file.exists(file)) {
    old <- read_csv(file, show_col_types = FALSE, col_types = cols(.default = col_character()))
    new <- anti_join(mutate(new, across(everything(), as.character)), old, by = keys)
    new <- bind_rows(old, new)
  }
  dir.create(dirname(file), showWarnings = FALSE)
  write_csv(new, file, na = "")
}

if (!all(ok) || nrow(rows) == 0) {
  miss <- names(rows[, input_cols])[colSums(is.na(rows[!ok, input_cols, drop = FALSE])) > 0]
  cat("no forecast for", format(issue), "utc: missing", paste(miss, collapse = ", "), "\n")
  append_csv(tibble(made_utc = made, issue = iso(issue), missing = paste(miss, collapse = " ")),
             "live/missed.csv", "issue")
} else {
  known <- q |> filter(!is.na(dir), !is.na(spread))
  f <- predict_all(m_use, rows, known, lag_px) |>
    filter(model %in% c("ens", "clim", "q", "mix")) |>
    mutate(made_utc = made, .before = 1) |>
    mutate(across(c(issue, time), \(x) iso(x)),
           across(c(down, none, up), \(x) round(x, 4)), across(c(spot, q10, q50, q90), \(x) round(x, 2)),
           late = as.integer(late))
  append_csv(f, "forecasts/live.csv", c("issue", "time", "model"))
  saved <- TRUE
  cat("forecast", format(with_tz(issue, "Europe/Copenhagen"), "%H:%M"), "danish time:", nrow(f) / 4, "quarters", if (late) "(late data)", "\n")
}

# now, for the desk: the last day's quarters, the power system the last 2 hours
recent <- imb |>
  filter(time >= now - hours(24)) |>
  transmute(time = iso(time), spot = round(SpotPriceEUR, 2), price = round(ImbalancePriceEUR, 2),
            dir = DominatingDirection, satisfied_mw = SatisfiedDemand, afrr_up_mw = aFRRUpMW, afrr_down_mw = aFRRDownMW,
            mfrr_up = mFRRMarginalPriceUpEUR, mfrr_down = mFRRMarginalPriceDownEUR)
upcoming <- spot_series(imb, sp) |>
  filter(time >= issue, time < issue + hours(3)) |>
  transmute(time = iso(time), spot = round(spot, 2))
dir.create("live", showWarnings = FALSE)
write_csv(bind_rows(recent, anti_join(upcoming, recent, by = "time")), "live/quarters.csv", na = "")
grid <- grid_frame(filter(rt, time >= now - hours(2)), fc) |>
  mutate(time = iso(time), across(-time, round))
write_csv(grid, "live/grid.csv", na = "")
write_csv(tibble(made_utc = made, issue = iso(issue),
                 newest_direction = iso(max(imb$time[!is.na(imb$DominatingDirection)])),
                 newest_price = iso(max(imb$time[!is.na(imb$ImbalancePriceEUR)])),
                 newest_grid = iso(max(rt$time)),
                 models_fitted = iso(m$fitted_at)), "live/status.csv")

# every run: what energinet had out when it ran, whether a forecast was saved, how long it took. never rewritten
append_csv(tibble(made_utc = made, issue = iso(issue),
                  newest_direction = iso(max(imb$time[!is.na(imb$DominatingDirection)])),
                  newest_price = iso(max(imb$time[!is.na(imb$ImbalancePriceEUR)])),
                  newest_grid = iso(max(rt$time)), saved = as.integer(saved),
                  seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs")))), "live/runs.csv", "made_utc")

# what happened in each quarter
out <- imb |>
  filter(!is.na(DominatingDirection), !is.na(ImbalancePriceEUR), !is.na(SpotPriceEUR), time >= now - days(2)) |>
  transmute(made_utc = made, time = iso(time), dir = DominatingDirection,
            spread = ImbalancePriceEUR - SpotPriceEUR)
append_csv(out, "results/outcomes.csv", "time")

# scores, once a forecast's quarter is known: direction log loss (ens, clim), price error (q, mix, spot = 0),
# inside q's 8 in 10, the lean and its result for 1 mwh. results/live_scores.csv, one row per issue and quarter
if (file.exists("forecasts/live.csv")) {
  lv <- read_csv("forecasts/live.csv", show_col_types = FALSE,
                 col_types = cols(made_utc = col_character(), issue = col_character(), time = col_character(),
                                  kind = col_character(), model = col_character(), .default = col_double()))
  if (!"late" %in% names(lv)) lv$late <- NA_real_
  happened <- imb |>
    filter(!is.na(DominatingDirection), !is.na(ImbalancePriceEUR), !is.na(SpotPriceEUR)) |>
    transmute(time = iso(time), dir = DominatingDirection, spread = ImbalancePriceEUR - SpotPriceEUR)
  x <- inner_join(lv, happened, by = "time")
  if (nrow(x) > 0) {
    d <- x |> filter(kind == "direction") |>
      mutate(ll = log_loss(cbind(down, none, up), dir)) |>
      select(issue, time, ahead, model, ll) |>
      pivot_wider(names_from = model, values_from = ll, names_prefix = "ll_")
    p <- x |> filter(kind == "price") |>
      select(issue, time, model, spread, q10, q50, q90) |>
      pivot_wider(names_from = model, values_from = c(q10, q50, q90))
    on_late <- x |> distinct(issue, late)
    s <- inner_join(d, p, by = c("issue", "time")) |>
      left_join(on_late, by = "issue") |>
      transmute(scored_utc = made, issue, time, ahead, ll_ens = round(ll_ens, 4), ll_clim = round(ll_clim, 4),
                spread = round(spread, 2), err_q = round(abs(spread - q50_q), 2), err_mix = round(abs(spread - q50_mix), 2),
                err_spot = round(abs(spread), 2), inside_q = as.integer(spread >= q10_q & spread <= q90_q),
                lean_q = lean_of(q50_q), right_q = ifelse(lean_of(q50_q) == 0, NA, as.integer(sign(spread) == lean_of(q50_q))),
                late)
    append_csv(s, "results/live_scores.csv", c("issue", "time"))
  }
}
