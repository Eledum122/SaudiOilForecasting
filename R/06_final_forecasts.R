# =============================================================================
# 06_final_forecasts.R  -  forecasts for 2026-2030 (Table 5)
# Combination and RW, with Rolling-10 95% intervals
# =============================================================================

fcst <- read.csv("output/forecasts.csv")
fc   <- lapply(MODELS, function(f) f(oil$y))          # all data up to 2025

# LSTM forecasts from origin 2025 are needed for the combination.
# If they are not in the file, the combination uses the seven statistical models.
lstm   <- read.csv("data/lstm_forecasts.csv")
l_2025 <- lstm$f_log[lstm$origin == max(oil$year)]
pts    <- sapply(fc, `[[`, "mean")
if (length(l_2025) == H_MAX) pts <- cbind(pts, LSTM = l_2025) else
  message("No LSTM forecasts for 2025: combination of seven models")
comb <- rowMeans(pts)
rw   <- fc[["RW"]]$mean

rolling_sd <- function(m, h) {
  e <- fcst$y - fcst$f
  sel <- fcst$model == m & fcst$h == h
  sqrt(mean(tail(e[sel][order(fcst$target[sel])], ROLL_ERRORS)^2))
}

table5 <- do.call(rbind, lapply(HORIZONS, function(h) {
  s_c <- rolling_sd("Combination", h); s_r <- rolling_sd("RW", h)
  data.frame(year = max(oil$year) + h,
             combination = exp(comb[h]),
             comb_lower = exp(comb[h] - 1.96 * s_c), comb_upper = exp(comb[h] + 1.96 * s_c),
             rw = exp(rw[h]),
             rw_lower = exp(rw[h] - 1.96 * s_r), rw_upper = exp(rw[h] + 1.96 * s_r))
}))
table5[, -1] <- round(table5[, -1])
print(table5)
write.csv(table5, "output/tables/table5_forecasts_2026_2030.csv", row.names = FALSE)
