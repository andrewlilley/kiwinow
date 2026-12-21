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
- *Labour read*: GDP growth on monthly filled jobs, plus total card spending once a
  month of the quarter is published.
- *Kiwi-GDP add-on*: the running total of what the business surveys and the retail &
  consumption data have contributed to the RBNZ's Kiwi-GDP nowcast for the quarter,
  added to the blend at full weight. These two groups move Kiwi-GDP most, largely
  offset each other, and carry most of its edge over KiwiNow. Over 2025Q1–2026Q3 the
  add-on cuts RMSE from 0.55 to 0.42 pp mid-quarter and from 0.42 to 0.31 pp on
  release eve (seven quarters; 2025Q2 accounts for much of the gain).
- *RBNZ read*: the latest Monetary Policy Statement projection for the quarter, from
  `data/manual/rbnz_mps_projections.csv` (every MPS since February 2022). Its blend
  weight is capped at 40% at every point in the cycle. Append each new statement's
  projections to that file.

**Updating Kiwi-GDP (weekly, Fridays):** download `nowcasttable.xlsx` from the RBNZ
Kiwi-GDP page (the RBNZ site blocks automated downloads) and commit it to
`data/manual/kiwigdp/nowcasttable.xlsx`. The push triggers a recompute;
`scripts/kiwigdp_to_csv.py` turns it into `data/raw/kg.csv`.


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

| Days to release | KiwiNow | Without Kiwi-GDP add-on | Labour | Production | RBNZ | AR(1) | Hist. mean |
|---|---|---|---|---|---|---|---|
| 150 | 0.75 | 0.74 | 0.78 | 0.78 | 0.78 | 0.83 | 0.83 |
| 90 | 0.62 | 0.66 | 0.64 | 0.78 | 0.74 | 0.85 | 0.82 |
| 45 | 0.56 | 0.60 | 0.57 | 0.78 | 0.74 | 0.85 | 0.82 |
| 20 | 0.52 | 0.55 | 0.57 | 0.76 | 0.53 | 0.85 | 0.82 |
| 10 | 0.43 | 0.46 | 0.57 | 0.47 | 0.53 | 0.85 | 0.82 |
| 1 | 0.43 | 0.46 | 0.57 | 0.47 | 0.53 | 0.85 | 0.82 |

The add-on exists only for 2025Q1 onward, so it is zero for 12 of these 19 quarters.
