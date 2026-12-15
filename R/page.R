# the desk page: everything from forecasts/live.csv and live/*.csv

library(dplyr)
library(tidyr)
library(readr)
library(lubridate)
library(plotly)

Sys.setlocale("LC_TIME", "C")

grey <- "#78716c"
ink  <- "#1c1917"
up_col   <- "#1c7fb0"   # up-regulation: the system is short
down_col <- "#c0800c"   # down-regulation: the system is long
none_col <- "#d6d3d1"
dk  <- \(t) with_tz(t, "Europe/Copenhagen")
hm  <- \(t) format(dk(t), "%H:%M")
eur <- \(x) if (is.na(x)) "–" else format(round(x), big.mark = ",")
sgn <- \(x) if (is.na(x)) "–" else paste0(if (x >= 0) "+" else "−", format(round(abs(x)), big.mark = ","))
utc <- \(x) ymd_hms(x, tz = "UTC")

status <- read_csv("live/status.csv", show_col_types = FALSE, col_types = cols(.default = col_character())) |>
  mutate(across(-made_utc, utc), made_utc_time = ymd_hm(made_utc, tz = "UTC"))
quarters <- read_csv("live/quarters.csv", show_col_types = FALSE) |> mutate(time = utc(time))
grid <- read_csv("live/grid.csv", show_col_types = FALSE) |> mutate(time = utc(time))
live <- read_csv("forecasts/live.csv", show_col_types = FALSE,
                 col_types = cols(made_utc = col_character(), issue = col_character(), time = col_character(),
                                  kind = col_character(), model = col_character(), .default = col_double())) |>
  mutate(issue = utc(issue), time = utc(time))

# the newest forecast
now_issue <- max(live$issue)
nf <- live |> filter(issue == now_issue)
# when the newest forecast was saved: runs that saved nothing still update live/status.csv
fc_made <- ymd_hm(max(nf$made_utc), tz = "UTC")
price <- nf |> filter(model == "q") |> arrange(time) |>
  mutate(lo = spot + q10, mid = spot + q50, hi = spot + q90)
dirs  <- nf |> filter(model == "ens") |> arrange(time)
first <- price[1, ]
# long when the imbalance price is expected above spot by more than the band, short when below
lean_band <- 5
lean  <- if (first$q50 > lean_band) "Long" else if (first$q50 < -lean_band) "Short" else "Flat"
lean_col <- if (lean == "Long") up_col else if (lean == "Short") down_col else grey

# the last known quarter
last <- quarters |> filter(!is.na(dir)) |> slice_max(time, n = 1)
state_word <- c(`-1` = "Long", `0` = "Balanced", `1` = "Short")[[as.character(last$dir)]]
state_col  <- c(`-1` = down_col, `0` = grey, `1` = up_col)[[as.character(last$dir)]]
age <- \(t) round(as.numeric(difftime(status$made_utc_time, t, units = "mins")))
pct <- \(x) if (is.na(x)) "–" else paste0(format(round(100 * x, 1), nsmall = 1), "%")

# track record: the next-quarter forecasts whose quarter is known (results/live_scores.csv)
scores <- if (file.exists("results/live_scores.csv")) read_csv("results/live_scores.csv", show_col_types = FALSE,
  col_types = cols(scored_utc = col_character(), issue = col_character(), time = col_character(), .default = col_double())) |>
  mutate(issue = utc(issue), time = utc(time)) else NULL
s1 <- if (is.null(scores)) tibble() else filter(scores, ahead == 1)
n_scored <- nrow(s1)
tr_skill <- if (n_scored) 1 - mean(s1$ll_ens) / mean(s1$ll_clim) else NA
tr_err   <- if (n_scored) median(s1$err_q) else NA
tr_spot  <- if (n_scored) median(s1$err_spot) else NA
tr_leaned <- if (n_scored) sum(s1$lean_q != 0) else 0
tr_right  <- if (tr_leaned) mean(s1$right_q, na.rm = TRUE) else NA   # the imbalance price ended on the lean's side of spot
# the same quarters, leaning the same way every time: the side the price ended on more often
tr_base   <- if (tr_leaned) with(filter(s1, lean_q != 0), max(mean(spread > 0), mean(spread < 0))) else NA
tr_from  <- if (n_scored) format(dk(min(s1$time)), "%d %b %H:%M") else ""
tr_daily <- if (n_scored) s1 |> mutate(date = as_date(dk(time))) |> group_by(date) |>
  summarise(right = mean(right_q, na.rm = TRUE), leaned = sum(lean_q != 0), err_q = median(err_q),
            err_spot = median(err_spot), n = n(), .groups = "drop") else NULL
# quarter-hours since the first run, and how many got a forecast
all_issues <- seq(min(live$issue), now_issue, by = "15 min")
n_made <- n_distinct(live$issue)
n_missed <- length(all_issues) - n_made
n_wait <- max(n_made - n_scored, 0)   # next quarter not out yet, or not scored yet
n_late <- if ("late" %in% names(live)) n_distinct(live$issue[live$late %in% 1]) else 0   # made on data one quarter older

# for the tile on jacobq.dk/desk (the same format as before)
jsonlite::write_json(list(
  name = "Imbalance, next quarters", url = "https://jacobq.dk/dk1-imbalance-forecasting/",
  updated = format(fc_made, "%Y-%m-%dT%H:%MZ", tz = "UTC"),
  status = list(ok = now_issue == status$issue, text = paste("Forecast made", format(dk(fc_made), "%a %H:%M"))),
  hours = list(time = hm(dirs$time), up = round(dirs$up, 3), down = round(dirs$down, 3)),
  checks = if (n_scored >= 96) list(list(name = "Beats benchmark, next quarter", value = pct(tr_skill), x = round(100 * tr_skill, 2),
                                          aim = 0, lo = -5, hi = 10, light = if (tr_skill > 0) "green" else "red")) else list()),
  "desk.json", auto_unbox = TRUE, null = "null")

# banner when the newest saved forecast is more than 45 minutes old (two runs missed)
writeLines(sprintf('<meta name="built" content="%s">
<style>.stale { position: fixed; left: 0; right: 0; bottom: 0; z-index: 2000; background: #fef2f2; color: #991b1b;
  border-top: 1px solid #fecaca; font-size: 14px; padding: 10px 20px; text-align: center; }</style>
<script>
document.addEventListener("DOMContentLoaded", () => {
  const built = new Date(document.querySelector("meta[name=built]").content);
  if (Date.now() - built > 45 * 60 * 1000) {
    const el = document.createElement("div");
    el.className = "stale";
    el.textContent = "No new forecast since " + built.toLocaleString("en-GB", { timeZone: "Europe/Copenhagen",
      day: "numeric", month: "short", hour: "2-digit", minute: "2-digit" }) + " (Danish time).";
    document.body.appendChild(el);
  }
});
</script>', format(fc_made, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")), "stale.html")

chart_layout <- function(p, ytitle = "") {
  p |>
    layout(paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
           font = list(family = "system-ui, -apple-system, Segoe UI, Roboto, Helvetica Neue, Arial, sans-serif", color = grey),
           xaxis = list(title = "", showgrid = FALSE, zeroline = FALSE, color = grey, linecolor = "#e7e5e4",
                        tickformat = "%H:%M"),
           yaxis = list(title = ytitle, color = grey, gridcolor = "#f0ece8", zerolinecolor = "#d6d3d1"),
           legend = list(orientation = "h", x = 0, y = -0.15, font = list(color = ink)),
           hovermode = "x unified",
           hoverlabel = list(bgcolor = "#ffffff", bordercolor = "#e7e5e4", font = list(color = ink)),
           margin = list(t = 10, r = 10)) |>
    config(displayModeBar = FALSE)
}

# the last 3 hours and the next 3 quarters: imbalance price (dots by direction), spot (step), forecast with its band
price_chart <- function() {
  past <- quarters |> filter(time >= now_issue - hours(3), time < now_issue + hours(1)) |> mutate(t = dk(time))
  seen <- past |> filter(!is.na(price)) |>
    mutate(col = case_when(dir == 1 ~ up_col, dir == -1 ~ down_col, TRUE ~ grey))
  fc <- price |> mutate(t = dk(time))
  plot_ly() |>
    add_lines(data = past, x = ~t, y = ~spot, name = "Spot", line = list(shape = "hv", color = grey, width = 1.5),
              hovertemplate = "spot %{y:.0f}<extra></extra>") |>
    add_markers(data = seen, x = ~t, y = ~price, name = "Imbalance price", marker = list(color = ~col, size = 9),
                hovertemplate = "imbalance %{y:.0f}<extra></extra>") |>
    add_ribbons(data = fc, x = ~t, ymin = ~lo, ymax = ~hi, name = "8 in 10", fillcolor = "rgba(28,25,23,0.10)",
                line = list(width = 0), hovertemplate = "%{y:.0f}<extra></extra>") |>
    add_markers(data = fc, x = ~t, y = ~mid, name = "Forecast", marker = list(color = ink, size = 11, symbol = "diamond"),
                hovertemplate = "forecast %{y:.0f}<extra></extra>") |>
    layout(shapes = list(list(type = "line", x0 = dk(status$made_utc_time), x1 = dk(status$made_utc_time),
                              y0 = 0, y1 = 1, yref = "paper", line = list(color = "#a8a29e", dash = "dot", width = 1)))) |>
    chart_layout("€/MWh")
}

# chance of each direction, next 3 quarters
dir_chart <- function() {
  x <- dirs |> mutate(q = factor(hm(time), levels = hm(time)))
  plot_ly(x, x = ~q) |>
    add_bars(y = ~down, name = "Down (long)", marker = list(color = down_col), hovertemplate = "%{y:.0%}<extra></extra>") |>
    add_bars(y = ~none, name = "None", marker = list(color = none_col), hovertemplate = "%{y:.0%}<extra></extra>") |>
    add_bars(y = ~up, name = "Up (short)", marker = list(color = up_col), hovertemplate = "%{y:.0%}<extra></extra>") |>
    layout(barmode = "stack", yaxis = list(tickformat = ".0%", range = c(0, 1))) |>
    chart_layout()
}

# the grid, last 2 hours, mw
grid_chart <- function(cols, labels, colors) {
  g <- grid |> mutate(t = dk(time))
  p <- plot_ly(g, x = ~t)
  for (i in seq_along(cols))
    p <- p |> add_lines(y = g[[cols[i]]], name = labels[i], line = list(color = colors[i], width = 1.8),
                        hovertemplate = paste0(labels[i], " %{y:.0f}<extra></extra>"))
  p |> chart_layout("MW")
}

# track record: the next-quarter forecast (median and 8 in 10) against the imbalance price that came, last 24 hours
record_chart <- function() {
  f <- live |> filter(model == "q", ahead == 1, time >= max(time) - hours(24)) |>
    mutate(t = dk(time), lo = spot + q10, mid = spot + q50, hi = spot + q90)
  seen <- quarters |> filter(!is.na(price), time >= min(f$time)) |>
    mutate(t = dk(time), col = case_when(dir == 1 ~ up_col, dir == -1 ~ down_col, TRUE ~ grey))
  plot_ly() |>
    add_ribbons(data = f, x = ~t, ymin = ~lo, ymax = ~hi, name = "8 in 10", fillcolor = "rgba(28,25,23,0.10)",
                line = list(width = 0), hovertemplate = "%{y:.0f}<extra></extra>") |>
    add_lines(data = f, x = ~t, y = ~mid, name = "Forecast", line = list(color = ink, width = 1.5),
              hovertemplate = "forecast %{y:.0f}<extra></extra>") |>
    add_markers(data = seen, x = ~t, y = ~price, name = "Imbalance price", marker = list(color = ~col, size = 7),
                hovertemplate = "imbalance %{y:.0f}<extra></extra>") |>
    chart_layout("€/MWh")
}

# per day: how often the imbalance price ended on the lean's side of spot (quarters it leaned)
lean_chart <- function() {
  x <- tr_daily |> filter(leaned > 0)
  plot_ly(x, x = ~date) |>
    add_bars(y = ~right, name = "Lean right", marker = list(color = ifelse(x$right >= 0.5, up_col, down_col)),
             text = ~paste(leaned, "quarters"), hovertemplate = "%{y:.0%} of %{text}<extra></extra>") |>
    layout(xaxis = list(tickformat = "%d %b"), yaxis = list(tickformat = ".0%", range = c(0, 1)),
           shapes = list(list(type = "line", x0 = 0, x1 = 1, xref = "paper", y0 = 0.5, y1 = 0.5,
                              line = list(color = grey, dash = "dot")))) |>
    chart_layout()
}

# median price error per day: the forecast against imbalance = spot
error_chart <- function() {
  plot_ly(tr_daily, x = ~date) |>
    add_lines(y = ~err_q, name = "Forecast", line = list(color = ink, width = 2), hovertemplate = "%{y:.0f}<extra></extra>") |>
    add_lines(y = ~err_spot, name = "Imbalance = spot", line = list(color = grey, width = 1.5, dash = "dot"),
              hovertemplate = "%{y:.0f}<extra></extra>") |>
    layout(xaxis = list(tickformat = "%d %b")) |>
    chart_layout("€/MWh")
}

# europe: the newest imbalance price per area
eu_areas <- read_csv("R/europe_areas.csv", show_col_types = FALSE)
eu <- if (file.exists("live/europe_imbalance.csv")) read_csv("live/europe_imbalance.csv", show_col_types = FALSE,
        col_types = cols(time = col_datetime(), area = col_character(), category = col_character(), .default = col_double())) else
        tibble(area = character(), time = as_datetime(character()), minutes = double(), price = double(), category = character())
eu_now <- eu |>
  group_by(area) |>
  # some tsos publish 0 for a quarter that isn't settled yet: drop zeros at the end of an area's series
  filter(any(price != 0), time <= max(time[price != 0])) |>
  filter(time == max(time)) |>
  summarise(time = first(time), minutes = first(minutes), price = mean(price),
            detail = if (n_distinct(category) > 1) paste(sprintf("%s %.0f", category, price), collapse = ", ") else "",
            .groups = "drop") |>
  mutate(fresh = time + minutes(minutes) >= status$made_utc_time - hours(3))
eu_map <- eu_areas |> left_join(eu_now, by = "area") |>
  mutate(fresh = coalesce(fresh, FALSE),
         when = ifelse(is.na(time), "no price published", format(dk(time), "%d %b %H:%M")),
         tip = sprintf("<b>%s</b> (%s)<br>%s<br>%s", name, area,
                       ifelse(is.na(price), "–", sprintf("%.0f €/MWh%s", price, ifelse(detail == "", "", paste0(" (", detail, ")")))),
                       ifelse(fresh, paste(when, "Danish time"), paste(when, "– not recent"))))
eu_mid <- if (any(eu_map$fresh)) median(eu_map$price[eu_map$fresh]) else 0
eu_n   <- sum(eu_map$fresh)

europe_map <- function() {
  m  <- eu_map |> filter(fresh)
  gm <- eu_map |> filter(!fresh)
  # one extreme area would wash out the rest, so the colours stop at the 80th percentile distance from the middle
  spread <- if (nrow(m)) max(quantile(abs(m$price - eu_mid), 0.8), 30) else 30
  m <- m |> mutate(label = sprintf("<b>%s</b><br>%s", area, formatC(round(price), big.mark = ",", format = "d")))
  plot_ly() |>
    add_trace(type = "scattergeo", data = gm, lon = ~lon, lat = ~lat, text = ~area, hovertext = ~tip, hoverinfo = "text",
              mode = "markers+text", marker = list(size = 26, color = "#e7e5e4", line = list(color = "#ffffff", width = 2)),
              textfont = list(color = "#a8a29e", size = 10), showlegend = FALSE) |>
    add_trace(type = "scattergeo", data = m, lon = ~lon, lat = ~lat, text = ~label, hovertext = ~tip, hoverinfo = "text",
              mode = "markers+text",
              marker = list(size = 38, color = ~pmin(pmax(price, eu_mid - spread), eu_mid + spread),
                            cmin = eu_mid - spread, cmax = eu_mid + spread,
                            colorscale = list(c(0, up_col), c(0.5, "#ece8e3"), c(1, "#b32640")),
                            line = list(color = ifelse(m$area %in% c("DK1", "DK2"), ink, "#ffffff"), width = 2),
                            showscale = FALSE),
              textfont = list(color = ifelse(abs(m$price - eu_mid) > 0.6 * spread, "#ffffff", ink), size = 9.5),
              showlegend = FALSE) |>
    layout(geo = list(scope = "europe", resolution = 50, projection = list(type = "mercator"),
                      lonaxis = list(range = c(-11, 33)), lataxis = list(range = c(36, 71)),
                      showland = TRUE, landcolor = "#f5f2ef", showcountries = TRUE, countrycolor = "#ffffff",
                      showocean = TRUE, oceancolor = "#ffffff", showlakes = FALSE, showframe = FALSE,
                      coastlinecolor = "#d6d3d1", bgcolor = "rgba(0,0,0,0)"),
           margin = list(l = 0, r = 0, t = 0, b = 0), paper_bgcolor = "rgba(0,0,0,0)",
           hoverlabel = list(bgcolor = "#ffffff", bordercolor = "#e7e5e4", font = list(color = ink))) |>
    config(displayModeBar = FALSE)
}
