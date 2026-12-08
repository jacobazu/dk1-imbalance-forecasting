# energi data service and open-meteo, kept in data/raw (one rds per source). a run fetches only the last bit again

library(httr2)
library(dplyr)
library(tidyr)
library(lubridate)

# area = NULL without price areas, columns = NULL for all
get_eds <- function(dataset, start, end, area = "DK1", columns = NULL) {
  req <- request("https://api.energidataservice.dk/dataset") |>
    req_url_path_append(dataset) |>
    req_url_query(start = start, end = end, limit = 0)
  if (!is.null(area))    req <- req_url_query(req, filter = jsonlite::toJSON(list(PriceArea = area)))
  if (!is.null(columns)) req <- req_url_query(req, columns = paste(columns, collapse = ","))
  req |>
    req_retry(max_tries = 4, retry_on_failure = TRUE, backoff = \(i) min(15 * 2^i, 120)) |>
    req_perform() |>
    resp_body_json(simplifyVector = TRUE) |>
    _$records
}

# eds wants plain times: utc, minutes
eds_time <- \(x) format(as_datetime(x), "%Y-%m-%dT%H:%M", tz = "UTC")

# in pieces of `by`, so a year of 1-minute data comes in requests eds answers
in_pieces <- function(from, to, by, f) {
  s <- seq(as_datetime(from), as_datetime(to), by = by)
  bind_rows(lapply(seq_along(s), \(i) {
    if (length(s) > 1) Sys.sleep(1)
    f(s[i], min(s[i] + period(by), as_datetime(to)))
  }))
}

rt_cols <- c("Minutes1UTC", "aFRR_ActivatedDK1", "OffshoreWindPower", "OnshoreWindPower", "SolarPower",
             "Exchange_DK1_DE", "Exchange_DK1_NO", "Exchange_DK1_SE", "Exchange_DK1_NL", "Exchange_DK1_DK2",
             "Exchange_DK1_GB")

fetch <- list(
  # per quarter: imbalance price, spot, direction, satisfied demand, afrr and mfrr
  imbalance = \(from, to) in_pieces(from, to, "1 month", \(a, b) get_eds("ImbalancePrice", eds_time(a), eds_time(b))) |>
    mutate(time = ymd_hms(TimeUTC, tz = "UTC")),
  # the power system right now, minutes as 5-minute means
  realtime = \(from, to) in_pieces(from, to, "1 week", \(a, b)
                                   get_eds("PowerSystemRightNow", eds_time(a), eds_time(b), area = NULL, columns = rt_cols)) |>
    mutate(time = floor_date(ymd_hms(Minutes1UTC, tz = "UTC"), "5 min")) |>
    select(-Minutes1UTC) |>
    group_by(time) |>
    summarise(across(everything(), \(x) mean(x, na.rm = TRUE)), n_min = n(), .groups = "drop") |>
    mutate(across(-c(time, n_min), \(x) if_else(is.nan(x), NA_real_, x))),
  # energinet's wind and solar forecasts, dk1 and dk2, per hour
  forecasts = \(from, to) in_pieces(from, to, "1 month", \(a, b)
                                    get_eds("Forecasts_Hour", eds_time(a), eds_time(b), area = c("DK1", "DK2"))) |>
    mutate(time = ymd_hms(HourUTC, tz = "UTC")),
  # day-ahead price per quarter
  spot = \(from, to) get_eds("DayAheadPrices", eds_time(from), eds_time(to)) |>
    transmute(time = ymd_hms(TimeUTC, tz = "UTC"), spot = DayAheadPriceEUR),
  # weather forecasts made 48 hours before (open-meteo previous runs)
  weather = \(from, to) get_weather(as_date(from), as_date(to))
)
keys <- list(imbalance = "time", realtime = "time", forecasts = c("time", "PriceArea", "ForecastType"),
             spot = "time", weather = "time")

# keep what is saved, fetch again from `back` before the newest saved row (late rows, filled-in prices).
# fresh rows win. a source that fails keeps its saved rows, the run goes on
update_cache <- function(name, start, back, to = Sys.time() + days(2)) {
  file <- file.path("data/raw", paste0(name, ".rds"))
  old <- if (file.exists(file)) readRDS(file) else NULL
  from <- if (is.null(old)) as_datetime(start) else max(as_datetime(start), max(old$time) - back)
  new <- tryCatch(fetch[[name]](from, to), error = \(e) {
    message(name, " failed, using what is saved: ", conditionMessage(e))
    NULL
  })
  if (is.null(new) || nrow(new) == 0) return(old)
  x <- bind_rows(new, old) |> distinct(across(all_of(keys[[name]])), .keep_all = TRUE) |> arrange(time)
  dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
  saveRDS(x, file)
  x
}

# spot per quarter: the imbalance data's history, day-ahead prices for what it doesn't have yet (tomorrow)
spot_series <- function(imb, spot) {
  bind_rows(transmute(imb, time, spot = SpotPriceEUR), spot) |>
    filter(!is.na(spot)) |>
    distinct(time, .keep_all = TRUE) |>
    arrange(time)
}

# open-meteo sites, forecasts made 48 hours before
sites <- tribble(
  ~site,           ~lat,  ~lon,  ~type,
  "horns_rev",     55.53, 7.91,  "wind",
  "west_jutland",  56.10, 8.30,  "wind",
  "north_jutland", 57.05, 9.30,  "wind",
  "south_jutland", 55.20, 9.20,  "solar",
  "mid_jutland",   56.20, 9.50,  "solar",
  "funen",         55.30, 10.30, "solar"
)
api_var <- c(wind = "wind_speed_100m_previous_day2", solar = "shortwave_radiation_previous_day2")

get_site <- function(site, lat, lon, type, from, to) {
  var <- api_var[[type]]
  resp <- request("https://previous-runs-api.open-meteo.com/v1/forecast") |>
    req_url_query(latitude = lat, longitude = lon, hourly = var,
                  start_date = format(from), end_date = format(to), timezone = "GMT") |>
    req_retry(max_tries = 4, retry_on_failure = TRUE, backoff = \(i) 15 * 2^i) |>
    req_perform() |>
    resp_body_json(simplifyVector = TRUE)
  tibble(time = ymd_hm(resp$hourly$time, tz = "UTC"), name = paste0(type, "_", site),
         value = as.numeric(resp$hourly[[var]]))
}

# all sites, one row per hour (utc), a quarter of a year at a time
get_weather <- function(from, to) {
  periods <- tibble(from = seq(as_date(from), as_date(to), by = "quarter")) |>
    mutate(to = pmin(lead(from, default = as_date(to) + 1) - 1, as_date(to)))
  jobs <- crossing(sites, periods)
  lapply(seq_len(nrow(jobs)), \(i) {
    j <- jobs[i, ]
    Sys.sleep(0.5)
    get_site(j$site, j$lat, j$lon, j$type, j$from, j$to)
  }) |>
    bind_rows() |>
    pivot_wider(names_from = name, values_from = value) |>
    arrange(time)
}
