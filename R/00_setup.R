# =============================================================================
# 00_setup.R  -  packages, settings, data and small helpers
# =============================================================================

packages <- c("readxl", "dplyr", "tidyr", "ggplot2", "patchwork",
              "forecast", "strucchange", "urca", "tseries")

missing <- packages[!packages %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)
invisible(lapply(packages, library, character.only = TRUE))

# ---- Study settings ---------------------------------------------------------
FIRST_CALIB  <- 1980        # first origin (errors 1980-1990 only feed the intervals)
FIRST_EVAL   <- 1991        # first origin used for evaluation
HORIZONS     <- c(1, 3, 5)
H_MAX        <- 5
ROLL_WINDOW  <- 20          # window of ARIMA-roll20
ROLL_ERRORS  <- 10          # errors used by Rolling-10 intervals
ALPHAS       <- c(0.05, 0.20)
GR_CRIT      <- 3.012       # Giacomini-Rossi (2010), two-sided 5%, mu = 0.3
set.seed(2025)

MODEL_ORDER <- c("RW", "RW-drift", "ARIMA-exp", "ARIMA-roll20", "ETS-damped",
                 "BreakTrend-AR", "MS-2reg", "LSTM", "Combination")
METHODS     <- c("Model-based", "Conformal", "ACI", "Rolling-10")

# Save a table as CSV in output/tables and print it
save_table <- function(x, name) {
  write.csv(x, file.path("output/tables", paste0(name, ".csv")), row.names = FALSE)
  cat("\n====", name, "====\n"); print(as.data.frame(x), row.names = FALSE)
  invisible(x)
}
# Collect numbers quoted in the text of the paper
TEXT_NUMBERS <- list()
note <- function(label, value) {
  TEXT_NUMBERS[[label]] <<- value
  cat(sprintf("[text] %s: %s\n", label, paste(value, collapse = " | ")))
}

# ---- Data -------------------------------------------------------------------
raw  <- read_excel("data/SAMA_Production.xlsx")
oil  <- data.frame(year = as.integer(raw[[1]]), prod = as.numeric(raw[[2]]))
oil$y <- log(oil$prod)                       # log production
oil$g <- c(NA, 100 * diff(oil$y))            # annual growth (%)

cat("Data:", nrow(oil), "years,", min(oil$year), "-", max(oil$year), "\n")
