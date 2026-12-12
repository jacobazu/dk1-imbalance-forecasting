# Imbalance desk 2.0

## 9 Dec 2026

### What is forecast
- DK1. A run every quarter-hour, 10 minutes after the quarter starts at T (:00, :15, :30, :45): the quarters starting at T+15, T+30 and T+45, so 5, 20 and 35 minutes after the run.
- For each: the imbalance price minus spot at 10, 50 and 90% (the price itself is spot plus that), and the chance of down, no and up regulation.
- The lean: long when the median is more than 5 €/MWh above spot, short when more than 5 €/MWh below, flat between.

### What a run knows
- Energinet (Energi Data Service, ImbalancePrice): direction, satisfied demand and aFRR up to the quarter that started at T−15 min; the imbalance price up to the quarter that started at T−30 min. Energinet publishes these about 20 to 25 and 35 to 40 minutes after the quarter starts.
- When those are late: the same models trained on data one quarter older (direction up to T−30 min, price up to T−45 min). These forecasts have `late` = 1.
- The power system right now (PowerSystemRightNow) up to T: aFRR, wind and solar against Energinet's day-ahead forecast, flows out of DK1.
- Spot prices, Energinet's day-ahead wind and solar forecasts, weather forecasts made 48 hours before (Open-Meteo), the calendar.

### Models
- Direction: multinomial lasso (lambda by BIC) and XGBoost, averaged. Benchmark: each direction's share in that hour over the last 28 days.
- Price: XGBoost with the quantile loss on the imbalance price minus spot, at 10, 50 and 90%.
- Saved next to it and not shown: the direction chances mixed with recent spreads of each direction at a similar spot price.
- Refit every Monday at 03:20 Danish time on the year before.

### Saved
- `forecasts/live.csv`: every forecast, appended at the run and never changed. A run where the older data is missing too saves nothing (`live/missed.csv`).
- `live/runs.csv`: every run, with the newest quarter Energinet had out for direction and for price at that moment, whether a forecast was saved, and how long the run took.
- `results/live_scores.csv`: each forecast, once its quarter's price is out. Direction: log loss, and the benchmark's. Price: the median's absolute error, and that of imbalance = spot. Whether the price fell inside 10 to 90%. The lean: whether the imbalance price ended on its side of spot. No trade is priced: the price the next quarter could have been traded at (intraday) isn't public.

### Backtest
- The same inputs and delays, a forecast every quarter-hour, refit weekly from 1 Nov 2025 on the year before. `results/backtest_*.csv`, and `results/backtest_late_*.csv` on data one quarter older.
- It uses Energinet's data as it stands now, corrections included, and assumes each quarter's data was out at the delays above. The live run sees the first publication and is sometimes late; `live/runs.csv` and the track record show how it went.

