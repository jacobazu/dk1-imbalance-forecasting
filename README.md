# DK1 imbalance desk

The imbalance price in DK1 for the next three quarter-hours, made every 15 minutes, with the chance that Energinet regulates up, down or not at all. In R.

Desk: [jacobq.dk/dk1-imbalance-forecasting](https://jacobq.dk/dk1-imbalance-forecasting/), with the track record and the backtest.

- At each run it uses Energinet's data as it stands then (Energi Data Service): the latest settled quarters, the power system right now, spot prices and Energinet's wind and solar forecasts. Weather forecasts come from Open-Meteo.
- Direction: a multinomial lasso and XGBoost, averaged. The benchmark is how often each direction happened in that hour over the last 28 days.
- Price: XGBoost on the imbalance price minus spot, at 10, 50 and 90%. A lean (long, short or flat) follows from the median.
- Models are refit weekly on the year before. The backtest makes a forecast every quarter-hour from November 2025 with the same data delays as the live run.

Every forecast is kept in `forecasts/live.csv` as it was made and scored in `results/live_scores.csv` once the quarter's price is out. Inputs, delays and scoring: [RULES.md](RULES.md).

Version 2.0, since 9 Dec 2026. The first version (hourly, the next 4 hours and the next day) is archived in [v1/](v1/): its forecasts and results.
