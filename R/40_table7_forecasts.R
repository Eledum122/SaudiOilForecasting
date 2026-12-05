# =============================================================================
# 40_table7_forecasts.R  -  Section 5.6, Table 7: forecasts for 2026, 2028, 2030
# Combination and RW from the 2025 origin, with Rolling-10 95% intervals
# =============================================================================

fcst <- read.csv("output/intermediate/forecasts.csv")
lstm <- read.csv("data/lstm_forecasts.csv")

fc   <- lapply(MODELS, function(f) f(oil$y))          # all data up to 2025
pts  <- cbind(sapply(fc, `[[`, "mean"), LSTM = lstm$f_log[lstm$origin == max(oil$year)][1:H_MAX])
comb <- rowMeans(pts); rw <- fc[["RW"]]$mean

rolling_sd <- function(m, h) {                       # RMS of the last 10 realised errors
  s <- fcst[fcst$model == m & fcst$h == h, ]; e <- (s$y - s$f)[order(s$target)]
  sqrt(mean(tail(e, ROLL_ERRORS)^2))
}
z <- qnorm(0.975)
table7 <- do.call(rbind, lapply(HORIZONS, function(h) {
  sc <- rolling_sd("Combination", h); sr <- rolling_sd("RW", h)
  data.frame(Year = max(oil$year) + h,
             Combination = round(exp(comb[h])),
             Comb_interval = paste0(round(exp(comb[h] - z * sc)), "-", round(exp(comb[h] + z * sc))),
             RW = round(exp(rw[h])),
             RW_interval = paste0(round(exp(rw[h] - z * sr)), "-", round(exp(rw[h] + z * sr))))
}))
save_table(table7, "Table7_forecasts_2026_2030")
