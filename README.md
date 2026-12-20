# KiwiNow

A release-by-release nowcast of New Zealand quarterly real GDP growth (production
measure, Stats NZ's headline), in the spirit of the Atlanta Fed's GDPNow. Sister
project to [AusNow](https://github.com/andrewlilley/ausnow).

**Reads**

- *Production read*: GDP(P) built bottom-up from 32 industries' value added, each
  bridged on its Stats NZ partial: economic survey of manufacturing (deflated sales
  by industry), wholesale and retail trade surveys, business financial data,
  value of building work put in place, electronic card transactions. Industries
  without a partial (agriculture, utilities, finance, owner-occupied property,
  government, education, health) fall back to AR(1).
- *Labour read*: GDP growth on monthly filled jobs (slope floored at 0.16).
- *RBNZ read*: the latest Monetary Policy Statement projection for the quarter —
  pending; drops in from `data/manual/rbnz_mps_gdp.csv`.

Weights are inverse to each read's backtest MSE at each point in the release
cycle. Models are estimated on 2015Q1 onward excluding 2020–21; the evaluation
sample is 2022Q1 onward.

**Pipeline** (GitHub Actions, weekdays after Stats NZ's 10:45 release time):
`scripts/fetch_statsnz.py` downloads the release CSVs (the Stats NZ download page
is client-rendered, so files are found by their predictable addresses) and keeps
the series used in `data/raw/`; `scripts/run_nowcast.R` nowcasts each live quarter,
attributes changes to the releases that landed, and rebuilds `site/`.

**Backtest** (`scripts/backtest.R`, pseudo-real-time: today's data cut back by
publication date, no revisions undone), RMSE in pp of q/q growth, 2022Q1–2026Q3:

| Days to release | Blend | Labour | Production | AR(1) | Hist. mean |
|---|---|---|---|---|---|
| 150 | 0.79 | 0.78 | 0.80 | 0.83 | 0.83 |
| 60 | 0.71 | 0.67 | 0.82 | 0.85 | 0.82 |
| 30 | 0.67 | 0.63 | 0.82 | 0.85 | 0.82 |
| 10 | 0.51 | 0.63 | 0.51 | 0.85 | 0.82 |
| 1 | 0.51 | 0.63 | 0.51 | 0.85 | 0.82 |
