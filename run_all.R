# =============================================================================
# run_all.R  -  reproduces every table and figure of the paper, in order
# Open SaudiOilForecasting.Rproj in RStudio and run this file (about 3 minutes).
# =============================================================================

source("R/00_setup.R")                  # packages, settings, data, helpers
source("R/01_functions.R")              # break tests, models, tests, interval methods

# Section 3 and 5.1: data and structural breaks
source("R/10_table1_summary.R")         # Table 1
source("R/11_table2_unit_root.R")       # Table 2
source("R/12_table3_breaks.R")          # Table 3 + volatility tests

# Sections 4.4 and 5.2-5.3, 5.5: point forecasts
source("R/20_rolling_forecasts.R")      # rolling-origin forecasts (slowest step)
source("R/21_table4_point_accuracy.R")  # Table 4, MCS, fluctuation test
source("R/22_table6_windows.R")         # Table 6

# Section 5.4: prediction intervals
source("R/30_intervals.R")              # Table 5, Table A1, ACI sensitivity

# Section 5.6: final forecasts
source("R/40_table7_forecasts.R")       # Table 7

# Figures
source("R/50_figures.R")                # Figures 1 and 3 (Figure 2: latex/figure2_flowchart.tex)

# Numbers quoted in the text
sink("output/text_numbers.txt"); for (k in names(TEXT_NUMBERS))
  cat(k, ":", paste(TEXT_NUMBERS[[k]], collapse = " | "), "\n"); sink()
cat("\nDone. See output/tables, output/figures and output/text_numbers.txt\n")
