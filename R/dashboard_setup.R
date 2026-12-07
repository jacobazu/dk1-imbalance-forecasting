# shared by index.qmd and backtest.qmd

library(dplyr)
library(tidyr)
library(readr)
library(lubridate)
library(plotly)

Sys.setlocale("LC_TIME", "C")   # english dates

grey <- "#78716c"
ink  <- "#1c1917"
dir_colors <- c(down = "#c0800c", none = "#e7e5e4", up = "#1c7fb0")
dir_labels <- c(down = "Down-regulation", none = "No regulation", up = "Up-regulation")
model_labels <- c(ens = "Ensemble", mnl = "Multinomial lasso", xgb = "XGBoost",
                  clim = "Benchmark (last 28 days)")
horizon_labels <- c("0-1h" = "0–1 h", "1-2h" = "1–2 h", "2-3h" = "2–3 h", "3-4h" = "3–4 h",
                    "day-ahead" = "Day-ahead")

# all from forecasts/ and results/
read_if <- function(f) if (file.exists(f)) read_csv(f, show_col_types = FALSE) else NULL
# latest forecasts from the logs
intra_all <- read_if("forecasts/intraday_log.csv")
intra_bf  <- if (file.exists("forecasts/intraday_backfill.csv")) read_csv("forecasts/intraday_backfill.csv",
  col_types = cols(made_utc = col_character(), model = col_character(), issue = col_datetime(), time = col_datetime(),
                   .default = col_double()))
intra  <- if (!is.null(intra_all)) filter(intra_all, issue == max(issue))
outcomes <- read_if("results/outcomes.csv")
# only the next 2 hours are shown. hours 3-4, tomorrow and the day-ahead to imbalance test still run, not shown
live_h <- c("0-1h", "1-2h")
live   <- read_if("results/live_scored.csv")
if (!is.null(live)) live <- filter(live, horizon %in% live_h)
live_bf <- read_if("results/backfill_scored.csv")
if (!is.null(live_bf)) live_bf <- filter(live_bf, horizon %in% live_h)
scores <- read_if("results/direction_scores.csv")
tests  <- read_if("results/direction_tests.csv")
calib  <- read_if("results/calibration.csv")
spread <- read_if("results/spread_scores.csv")
sptest <- read_if("results/spread_tests.csv")
info   <- read_if("results/backtest_info.csv")
info_v <- function(n) info$value[info$name == n]

pct   <- function(x, d = 0) paste0(format(round(100 * x, d), nsmall = d), "%")
eur   <- function(x) paste0(if (x >= 0) "+" else "−", format(round(abs(x)), big.mark = ","))
dk    <- function(t) with_tz(t, "Europe/Copenhagen")
p_txt <- function(p) if (is.na(p)) "too few days to test" else if (p < 0.001) "p < 0.001" else sprintf("p = %.2f", p)

skill_of <- function(h, m = "ens") scores$skill[scores$horizon == h & scores$model == m]
test_of  <- function(h, a = "ens", b = "clim") tests[tests$horizon == h & tests$model_a == a & tests$model_b == b, ]

# live calibration, next hour: forecast probability against how often it happened, 10% bins
live_calib <- if (!is.null(intra_all) && !is.null(outcomes)) {
  intra_all |>
    filter(model == "ens", bucket == 1) |>
    mutate(time = ymd_hms(time, tz = "UTC")) |>
    inner_join(outcomes |> mutate(time = ymd_hms(time, tz = "UTC")) |> distinct(time, .keep_all = TRUE) |> select(time, dir),
               by = "time") |>
    tidyr::pivot_longer(c(down, up), names_to = "class", values_to = "p") |>
    mutate(hit = (class == "up" & dir == 1) | (class == "down" & dir == -1),
           bin = pmin(floor(p * 10) / 10, 0.9) + 0.05) |>
    group_by(class, bin) |>
    summarise(n = n(), forecast = mean(p), observed = mean(hit), .groups = "drop") |>
    filter(n >= 20)
}

chart_layout <- function(p, xtitle = "", ytitle = "") {
  p |>
    layout(paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
           font = list(family = "system-ui, -apple-system, Segoe UI, Roboto, Helvetica Neue, Arial, sans-serif", color = grey),
           xaxis = list(title = xtitle, showgrid = FALSE, zeroline = FALSE, color = grey, linecolor = "#e7e5e4"),
           yaxis = list(title = ytitle, color = grey, gridcolor = "#f0ece8", zerolinecolor = "#d6d3d1"),
           legend = list(orientation = "h", x = 0, y = -0.18, font = list(color = ink)),
           hovermode = "x unified",
           hoverlabel = list(bgcolor = "#ffffff", bordercolor = "#e7e5e4", font = list(color = ink)),
           margin = list(t = 20)) |>
    config(displayModeBar = FALSE)
}

# stacked probabilities per quarter
# quarters in time order, plotly sorts text labels otherwise (00:00 before 23:45)
x_axis <- function(fc, day) {
  if (day) list(type = "date", tickformat = "%H:%M", dtick = 2 * 3600 * 1000)
  else list(type = "category", categoryorder = "array", categoryarray = fc$x)
}

# hh:mm, with the time zone on the hour that comes twice when the clocks go back
quarter_label <- function(time) {
  lab <- format(dk(time), "%H:%M")
  twice <- lab %in% lab[duplicated(lab)]
  lab[twice] <- format(dk(time[twice]), "%H:%M %Z")
  lab
}

prob_chart <- function(fc, xtitle, day = FALSE, step = 15) {
  fc$x <- if (day) dk(fc$time) else fc$label
  p <- plot_ly(fc, x = ~x)
  for (cl in c("down", "none", "up")) {
    p <- p |> add_bars(y = fc[[cl]], name = dir_labels[[cl]], marker = list(color = dir_colors[[cl]]),
                       hovertemplate = paste0("%{y:.0%}<extra>", dir_labels[[cl]], "</extra>"))
  }
  p |> chart_layout(xtitle) |>
    layout(barmode = "stack", bargap = 0.15, yaxis = list(tickformat = ".0%", range = c(0, 1)),
           xaxis = x_axis(fc, day))
}

# the spread on each side. the system goes up, down or not at all, so one band over all three would straddle 0
# and say little. each side is drawn on its own, darker when it is more likely, and no regulation as a dot at 0
has_sides <- function(fc) all(c("up50", "dn50") %in% names(fc)) && !anyNA(fc$up50) && !anyNA(fc$dn50)

spread_chart <- function(fc, xtitle, day = FALSE, step = 15) {
  fc$x <- if (day) dk(fc$time) else fc$label
  if (!has_sides(fc)) {   # forecasts saved before 9 nov 2026 only have the overall band
    return(plot_ly(fc, x = ~x) |>
      add_lines(y = ~q10, line = list(width = 0), showlegend = FALSE, hoverinfo = "skip") |>
      add_lines(y = ~q90, line = list(width = 0), fill = "tonexty", fillcolor = "rgba(28,127,176,0.15)",
                name = "80% band", hovertemplate = "%{y:.0f} €/MWh<extra>90%</extra>") |>
      add_lines(y = ~mean, name = "Expected spread", line = list(color = "#1c7fb0", width = 3),
                hovertemplate = "%{y:.1f} €/MWh<extra>Expected</extra>") |>
      chart_layout(xtitle) |> layout(xaxis = x_axis(fc, day)))
  }
  w <- if (day) 0.75 * step * 60 * 1000 else NULL
  shade <- function(rgb, p) sprintf("rgba(%s,%.2f)", rgb, 0.08 + 0.85 * p)
  side_txt <- function(word, p, m, lo, hi) sprintf("%s %d%%: %+.0f (8 in 10: %+.0f to %+.0f)", word,
                                                  round(100 * p), m, lo, hi)
  fc$up_txt <- side_txt("Up", fc$up, fc$up50, fc$up10, fc$up90)
  fc$dn_txt <- side_txt("Down", fc$down, fc$dn50, fc$dn10, fc$dn90)
  fc$no_txt <- sprintf("None %s%%: 0", round(100 * fc$none))
  plot_ly(fc, x = ~x) |>
    add_bars(y = ~up90 - up10, base = ~up10, width = w, name = "If up",
             marker = list(color = shade("28,127,176", fc$up), line = list(width = 0)),
             text = ~up_txt, textposition = "none", hovertemplate = "%{text}<extra></extra>") |>
    add_bars(y = ~dn90 - dn10, base = ~dn10, width = w, name = "If down",
             marker = list(color = shade("192,128,12", fc$down), line = list(width = 0)),
             text = ~dn_txt, textposition = "none", hovertemplate = "%{text}<extra></extra>") |>
    add_markers(y = 0, name = "None (0)", text = ~no_txt, hovertemplate = "%{text}<extra></extra>",
                marker = list(color = "rgba(120,113,108,0.85)", size = 4 + 16 * fc$none, line = list(width = 0))) |>
    add_markers(y = ~up50, showlegend = FALSE, hoverinfo = "none",
                marker = list(symbol = "line-ew", size = 10, line = list(color = "#9a5b06", width = 2))) |>
    add_markers(y = ~dn50, showlegend = FALSE, hoverinfo = "none",
                marker = list(symbol = "line-ew", size = 10, line = list(color = "#9a5b06", width = 2))) |>
    chart_layout(xtitle) |>
    layout(barmode = "overlay", bargap = 0.3, xaxis = x_axis(fc, day))
}

# latest intraday forecast (ensemble)
has_intra <- !is.null(intra) && any(intra$model == "ens")
if (has_intra) {
  ie <- intra |> filter(model == "ens", bucket <= 2) |> arrange(time) |>
    mutate(label = quarter_label(time))
  made <- dk(ie$made_utc[1])
  b1 <- min(ie$bucket)
  h1 <- ie |> filter(bucket == b1) |> summarise(across(any_of(c("down", "none", "up", "mean", "q10", "q90", "up50", "dn50")), mean))
  h1_dir <- names(which.max(unlist(h1[, c("down", "none", "up")])))
  ic <- intra |> filter(model == "clim", bucket == b1) |> summarise(across(c(down, none, up), mean))
}

# what a 1 MW position left open in each of the next hours could earn or lose, per MWh against the spot price.
# long (more power than sold) is paid the imbalance price, so it earns the spread; short pays it
position_table <- function(fc) {
  h <- fc |> mutate(hr = floor_date(dk(time), "hour")) |> group_by(hr) |>
    summarise(across(c(down, up, mean, q10, q90), mean), .groups = "drop")
  sgn <- function(x) sprintf("%+.0f", x)
  rows <- paste0(sprintf(
    "<tr><td>%s</td><td class='n'>%s</td><td class='n bad'>%s</td><td class='n'>%d in 100</td>
     <td class='n'>%s</td><td class='n bad'>%s</td><td class='n'>%d in 100</td></tr>",
    format(h$hr, "%H:00"), sgn(h$mean), sgn(h$q10), round(100 * h$down),
    sgn(-h$mean), sgn(-h$q90), round(100 * h$up)), collapse = "")
  paste0("<table class='pos'><tr><th></th><th colspan='3'>Long 1 MW</th><th colspan='3'>Short 1 MW</th></tr>",
         "<tr><th>Hour</th><th class='n'>Expected</th><th class='n'>1 in 10</th><th class='n'>Loses</th>",
         "<th class='n'>Expected</th><th class='n'>1 in 10</th><th class='n'>Loses</th></tr>", rows, "</table>",
         "<p class='pos-note'>€ per MWh against spot. 1 in 10: the bad case. Loses: chance of losing money.</p>")
}

# the same, drawn: per hour, what 1 MW long or short makes against spot. dot = expected, line = 8 in 10, hover = chance of a loss
position_chart <- function(fc) {
  h <- fc |> mutate(hr = floor_date(dk(time), "hour")) |> group_by(hr) |>
    summarise(across(c(down, up, mean, q10, q90), mean), .groups = "drop") |>
    mutate(lab = format(hr, "%H:00"))
  side <- function(lo, mid, hi, loss, x_ax, y_ax, show) {
    list(x = c(rbind(lo, hi, NA)), y = c(rbind(h$lab, h$lab, NA)), mid = mid, loss = loss, x_ax = x_ax, y_ax = y_ax)
  }
  p <- plot_ly()
  sides <- list(list(nm = "Long", lo = h$q10, mid = h$mean, hi = h$q90, loss = h$down, xa = "x", ya = "y"),
                list(nm = "Short", lo = -h$q90, mid = -h$mean, hi = -h$q10, loss = h$up, xa = "x2", ya = "y"))
  for (s in sides) {
    p <- p |>
      add_trace(x = c(rbind(s$lo, s$hi, NA)), y = c(rbind(h$lab, h$lab, NA)), type = "scatter", mode = "lines",
                xaxis = s$xa, line = list(color = "#d6d3d1", width = 6), hoverinfo = "skip", showlegend = FALSE) |>
      add_trace(x = s$mid, y = h$lab, type = "scatter", mode = "markers", xaxis = s$xa,
                marker = list(size = 11, color = ifelse(s$mid > 0, "#15803d", "#b91c1c")), showlegend = FALSE,
                text = sprintf("%s: expected %+.0f €/MWh, 8 in 10 between %+.0f and %+.0f, loses %d in 100",
                               s$nm, s$mid, s$lo, s$hi, round(100 * s$loss)),
                hovertemplate = "%{text}<extra></extra>")
  }
  lim <- max(abs(c(h$q10, h$q90))) * 1.1
  ax <- function(t, dom) list(domain = dom, range = c(-lim, lim), zeroline = TRUE, zerolinecolor = "#1c1917", zerolinewidth = 1.5,
                              gridcolor = "#f0ece8", title = list(text = t, font = list(size = 12)), ticksuffix = "")
  p |> layout(xaxis = ax("Long 1 MW, €/MWh", c(0, 0.47)), xaxis2 = ax("Short 1 MW, €/MWh", c(0.53, 1)),
              yaxis = list(autorange = "reversed", title = ""), margin = list(l = 10, r = 10, t = 5, b = 40),
              paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)", font = list(color = "#78716c"),
              hoverlabel = list(bgcolor = "#ffffff", font = list(color = "#1c1917"))) |> config(displayModeBar = FALSE)
}

# last 24 hours: the newest forecast made before each quarter, and what happened
has_recent <- FALSE
if (!is.null(intra_all) && !is.null(outcomes)) {
  last_known <- max(outcomes$time)
  dirs <- c("down", "none", "up")
  recent <- bind_rows(mutate(intra_all, bf = FALSE),
                      if (!is.null(intra_bf)) mutate(select(intra_bf, -made_utc), bf = TRUE)) |>
    filter(time > last_known - hours(24), time <= last_known) |>
    arrange(bf, bucket) |>
    group_by(time, model) |>
    slice_head(n = 1) |>
    ungroup() |>
    inner_join(select(outcomes, time, dir, spread_actual = spread), by = "time") |>
    mutate(pick = dirs[max.col(cbind(down, none, up), ties.method = "first")],
           happened = dirs[dir + 2], hit = pick == happened)
  re <- recent |> filter(model == "ens") |> arrange(time)
  rc <- recent |> filter(model == "clim")
  has_recent <- nrow(re) > 0
}

# probabilities with what happened as a square on top
happened_colors <- c(down = "#c0800c", none = "#a8a29e", up = "#1c7fb0")
recent_prob_chart <- function(x) {
  prob_chart(x, "", day = TRUE) |>
    add_markers(x = dk(x$time), y = rep(1.07, nrow(x)),
                text = paste0(unname(dir_labels[x$happened]), ifelse(x$bf, " *", "")),
                marker = list(symbol = ifelse(x$bf, "star", "square"), size = ifelse(x$bf, 10, 8),
                              color = unname(happened_colors[x$happened])),
                showlegend = FALSE, hovertemplate = "%{text}<extra>What happened</extra>") |>
    layout(yaxis = list(range = c(0, 1.13), tickvals = c(0, 0.25, 0.5, 0.75, 1)))
}

# expected spread and band, with the actual spread as dots
recent_spread_chart <- function(x) {
  spread_chart(x, "", day = TRUE) |>
    add_markers(x = dk(x$time), y = x$spread_actual, name = "What happened",
                marker = list(color = ink, size = 5),
                hovertemplate = "%{y:.0f} €/MWh<extra>Actual</extra>")
}

# live track record, ensemble vs benchmark
has_live <- !is.null(live) && nrow(live) > 0
if (has_live) {
  live_tab <- live |>
    mutate(bf = FALSE) |>
    bind_rows(if (!is.null(live_bf)) mutate(select(live_bf, any_of(names(live))), bf = TRUE)) |>
    filter(!bf | !time %in% live$time) |>
    group_by(horizon, bf) |>
    summarise(quarters = n(), from = min(time), ens = mean(ll_ens), clim = mean(ll_clim), .groups = "drop") |>
    mutate(skill = 1 - ens / clim,
           h = factor(paste0(horizon_labels[horizon], ifelse(bf, " *", "")),
                      levels = c(rbind(horizon_labels, paste0(horizon_labels, " *"))))) |>
    arrange(h)
  live_skill <- function(h) { r <- live_tab[live_tab$horizon == h & !live_tab$bf, ]; if (nrow(r) == 0) "\u2013" else pct(r$skill, 1) }
  live_from  <- format(dk(min(live$time)), "%d %b %Y")
}

# accuracy text
has_eval <- !is.null(scores)
eval_txt <- if (has_eval) {
  s1 <- skill_of("0-1h"); s4 <- skill_of("3-4h"); sd <- skill_of("day-ahead")
  t1 <- test_of("0-1h"); td <- test_of("day-ahead")
  sprintf(paste("Log loss %s lower than the benchmark for the next hour (DM %s), %s three to four hours ahead",
                "and %s for tomorrow (DM %s). Imbalances are the errors in everyone's plans, so most are surprises."),
          pct(s1, 1), p_txt(t1$dm_p), pct(s4, 1), pct(sd, 1), p_txt(td$dm_p))
} else ""
period_txt <- if (!is.null(info)) sprintf("Backtest %s to %s, %s days, all horizons on the same days.",
                                          format(as_date(info_v("from")), "%d %b %Y"),
                                          format(as_date(info_v("to")), "%d %b %Y"), info_v("days")) else ""
has_spread <- !is.null(spread) && "horizon" %in% names(spread)
sp_of <- function(h, m, v = "pinball") spread[[v]][spread$horizon == h & spread$model == m]
sp_p  <- function(h, v) sptest$dm_p[sptest$horizon == h & sptest$metric == v]
eur1  <- function(x) paste0(if (x < 0) "−" else "", format(round(abs(x), 1), nsmall = 1), " €/MWh")
spread_txt <- if (has_spread) {
  sprintf(paste("Spread: pinball loss %s lower for the next hour and %s for tomorrow. Knowing the direction would",
                "make it %s lower, so most of the uncertainty is the direction."),
          pct(sp_of("0-1h", "ens", "skill"), 1), pct(sp_of("day-ahead", "ens", "skill"), 1),
          pct(sp_of("day-ahead", "perfect", "skill"), 0))
} else ""
value_txt <- if (has_spread) {
  sprintf(paste("Picking a side with the expected spread (1 MWh at the imbalance price or at spot) earns %s for",
                "the next hour (DM %s) and %s for tomorrow (DM %s). The benchmark earns %s and %s, knowing the",
                "direction %s. Spot stands in for the intraday price, which isn't public."),
          eur1(sp_of("0-1h", "ens", "value")), p_txt(sp_p("0-1h", "value")),
          eur1(sp_of("day-ahead", "ens", "value")), p_txt(sp_p("day-ahead", "value")),
          eur1(sp_of("0-1h", "clim", "value")), eur1(sp_of("day-ahead", "clim", "value")),
          eur1(sp_of("0-1h", "perfect", "value")))
} else ""

# summary for the backtest page
short_txt <- if (has_eval && has_spread) {
  sig <- function(p) if (p < 0.05) "significant" else "not significant"
  paste(
    sprintf("The next hour is fairly predictable: log loss %s lower than the benchmark, and picking a side earns %s (DM %s).",
            pct(skill_of("0-1h"), 1), eur1(sp_of("0-1h", "ens", "value")), p_txt(sp_p("0-1h", "value"))),
    sprintf("Tomorrow only a little: log loss %s lower, and picking a side earns %s, which is %s (DM %s).",
            pct(skill_of("day-ahead"), 1), eur1(sp_of("day-ahead", "ens", "value")),
            sig(sp_p("day-ahead", "value")), p_txt(sp_p("day-ahead", "value"))),
    "So the edge is in the next hour, which is traded on the intraday market. Its prices aren't public, so spot stands in for them here.",
    "Since 26 Nov 2026 the main page shows only the next 2 hours.")
} else ""

# banner when the page is more than 3 hours old
writeLines(sprintf('<meta name="built" content="%s">
<style>.stale { position: fixed; left: 0; right: 0; bottom: 0; z-index: 2000; background: #fef2f2; color: #991b1b;
  border-top: 1px solid #fecaca; font-size: 14px; padding: 10px 20px; text-align: center; }</style>
<script>
document.addEventListener("DOMContentLoaded", () => {
  const built = new Date(document.querySelector("meta[name=built]").content);
  if (Date.now() - built > 3 * 3600 * 1000) {
    const el = document.createElement("div");
    el.className = "stale";
    el.textContent = "Not updated since " + built.toLocaleString("en-GB", { timeZone: "Europe/Copenhagen",
      day: "numeric", month: "short", hour: "2-digit", minute: "2-digit" }) + " (Danish time). The hourly update has not run.";
    document.body.appendChild(el);
  }
});
</script>', format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")), "stale.html")

# summary for the desk page (jacobazu.github.io/desk), which pulls every project into one book
light <- function(x, green, amber) if (is.na(x)) "amber" else if (x >= green) "green" else if (x >= amber) "amber" else "red"
fresh <- has_intra && difftime(Sys.time(), made, units = "hours") < 3
desk <- list(
  name = "Imbalance, next hours", url = "https://jacobazu.github.io/dk1-imbalance-forecasting/",
  updated = format(Sys.time(), "%Y-%m-%dT%H:%MZ", tz = "UTC"),
  status = list(ok = fresh, text = if (has_intra) paste("Forecast made", format(made, "%a %H:%M")) else "No forecast yet"),
  hours = if (has_intra) { h <- ie |> mutate(t = format(dk(time), "%H:%M")); list(time = h$t, up = round(h$up, 3), down = round(h$down, 3)) } else NULL,
  # x on a scale from lo to hi, aim marks the promise; the desk page draws each as a bar
  checks = if (has_live) lapply(live_h, \(h) {
    r <- live_tab[live_tab$horizon == h & !live_tab$bf, ]
    if (nrow(r) == 0) return(NULL)
    list(name = paste("Beats benchmark,", if (h == "0-1h") "next hour" else "second hour"),
         value = sprintf("%.1f%%", 100 * r$skill), x = round(100 * r$skill, 2), aim = 0, lo = -5, hi = 10,
         light = light(r$skill, 0.02, 0))
  }))
desk$checks <- Filter(Negate(is.null), desk$checks)
jsonlite::write_json(desk, "desk.json", auto_unbox = TRUE, null = "null")

# europe: the latest imbalance price in each area (scripts/09_europe.R). a price older than 3 hours counts as missing
eu_areas <- read_csv("R/europe_areas.csv", show_col_types = FALSE)
eu <- if (file.exists("live/europe_imbalance.csv")) read_csv("live/europe_imbalance.csv", show_col_types = FALSE,
        col_types = cols(time = col_datetime(), area = col_character(), category = col_character(), .default = col_double())) else
        tibble(area = character(), time = as_datetime(character()), minutes = double(), price = double(), category = character())
eu_now <- eu |>
  group_by(area) |>
  # some tsos (cz, si) publish 0 for a quarter that isn't settled yet: drop zeros at the end of an area's series
  filter(any(price != 0), time <= max(time[price != 0])) |>
  filter(time == max(time)) |>
  summarise(time = first(time), minutes = first(minutes), price = mean(price),
            detail = if (n_distinct(category) > 1) paste(sprintf("%s %.0f", category, price), collapse = ", ") else "",
            .groups = "drop") |>
  mutate(fresh = time + minutes(minutes) >= Sys.time() - hours(3))
eu_map <- eu_areas |> left_join(eu_now, by = "area") |>
  mutate(fresh = coalesce(fresh, FALSE),
         when = ifelse(is.na(time), "no price published", format(with_tz(time, "Europe/Copenhagen"), "%d %b %H:%M")),
         tip = sprintf("<b>%s</b> (%s)<br>%s<br>%s", name, area,
                       ifelse(is.na(price), "–", sprintf("%.0f €/MWh%s", price, ifelse(detail == "", "", paste0(" (", detail, ")")))),
                       ifelse(fresh, paste(when, "Danish time"), paste(when, "– not recent"))))
eu_mid <- if (any(eu_map$fresh)) median(eu_map$price[eu_map$fresh]) else 0
eu_n   <- sum(eu_map$fresh)
