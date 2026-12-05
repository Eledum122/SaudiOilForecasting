# =============================================================================
# 03_rolling_forecasts.R  -  expanding-window, rolling-origin forecasts
# Origins 1980-2024; h = 1, 3, 5.  Origins before 1991 only supply past errors.
# Output: output/forecasts.csv
# Note: this step takes a few minutes (ARIMA search and Markov switching).
# =============================================================================

origins <- oil$year[oil$year >= FIRST_CALIB & oil$year < max(oil$year)]
lstm    <- read.csv("data/lstm_forecasts.csv")   # LSTM forecasts (see R/09_lstm_optional.R)

rows <- list()
for (o in origins) {
  i  <- which(oil$year == o)
  yy <- oil$y[1:i]                                  # data available at the origin
  fc <- lapply(MODELS, function(f) tryCatch(f(yy), error = function(e) {
    message("Model failed at origin ", o, ": ", conditionMessage(e))
    list(mean = rep(NA, H_MAX), sd = rep(NA, H_MAX))
  }))
  # LSTM point forecasts (no model-based interval)
  l_m <- sapply(1:H_MAX, function(h) {
    v <- lstm$f_log[lstm$origin == o & lstm$h == h]; if (length(v)) v else NA })
  fc[["LSTM"]] <- list(mean = l_m, sd = rep(NA, H_MAX))
  # Equal-weight combination of the eight models
  pts <- sapply(fc, `[[`, "mean")
  fc[["Combination"]] <- list(mean = rowMeans(pts, na.rm = TRUE), sd = rep(NA, H_MAX))

  for (m in names(fc)) for (h in HORIZONS) if (i + h <= nrow(oil)) {
    rows[[length(rows) + 1]] <- data.frame(
      model = m, origin = o, target = o + h, h = h,
      f = fc[[m]]$mean[h], sd = fc[[m]]$sd[h], y = oil$y[i + h])
  }
  cat("origin", o, "done\n")
}

fcst <- do.call(rbind, rows)
fcst$e <- 100 * (fcst$y - fcst$f)                   # forecast error (approx. %)
write.csv(fcst, "output/forecasts.csv", row.names = FALSE)
