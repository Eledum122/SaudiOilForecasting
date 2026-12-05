# Point accuracy is not enough: forecasting Saudi crude oil production under structural breaks, 1962–2025

R code that reproduces every table, figure and number reported in the paper.

## How to run
1. Open `SaudiOilForecasting.Rproj` in RStudio (R 4.2 or later).
2. Run `run_all.R` (about 3 minutes). Missing packages are installed automatically.
3. Results are written to `output/`.

## Map of the code to the paper
| Script | Output | Paper |
|---|---|---|
| `R/00_setup.R` | settings, data, helpers | Section 3 |
| `R/01_functions.R` | break tests, models, comparison tests, interval methods | Section 4 |
| `R/10_table1_summary.R` | Table 1 | Section 3 |
| `R/11_table2_unit_root.R` | Table 2 | Section 5.1 |
| `R/12_table3_breaks.R` | Table 3, variance tests | Section 5.1 |
| `R/20_rolling_forecasts.R` | rolling-origin forecasts | Section 4.4 |
| `R/21_table4_point_accuracy.R` | Table 4, model confidence set, fluctuation test | Sections 5.2–5.3 |
| `R/22_table6_windows.R` | Table 6 | Section 5.5 |
| `R/30_intervals.R` | Table 5, Table A1, ACI sensitivity | Section 5.4, Appendix |
| `R/40_table7_forecasts.R` | Table 7 | Section 5.6 |
| `R/50_figures.R` | Figures 1 and 3 | Sections 3 and 5.4 |
| `latex/figure2_flowchart.tex` | Figure 2 (TikZ) | Section 4 |
| `R/99_lstm_optional.R` | regenerates the LSTM forecasts (needs keras3) | Section 4.2 |

## Outputs
- `output/tables/Table*.csv`: the tables of the paper; `Text_*.csv`: results quoted in the text.
- `output/text_numbers.txt`: every number quoted in the text, with its label.
- `output/latex_table_rows.tex`: LaTeX rows for Tables 2 and 4–7 and Table A1.
- `output/figures/`: Figures 1 and 3 (PDF and PNG).
- `output/intermediate/`: all forecasts and interval results.

## Data
- `data/SAMA_Production.xlsx`: annual crude oil production (million barrels), from the
  "Saudi crude oil production" table, Statistical Report, Saudi Central Bank (SAMA).
- `data/lstm_forecasts.csv`: stored LSTM forecasts (log scale). They are read from file so that
  the results do not depend on a deep learning installation; `R/99_lstm_optional.R` regenerates them.

## Reproducibility
The random seed is fixed in `R/00_setup.R` (Markov-switching starting values and simulation).
