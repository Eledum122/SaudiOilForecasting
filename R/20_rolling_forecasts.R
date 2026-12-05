# =============================================================================
# 20_rolling_forecasts.R  -  Section 4.4: rolling-origin forecasts
# Origins 1980-2024; h = 1, 3, 5. Origins 1980-1990 only supply calibration errors.
# Output: output/intermediate/forecasts.csv   (slowest step: about 2 minutes)
# =============================================================================

origins <- oil$year[oil$year >= FIRST_CALIB & oil$year < max(oil$year)]
lstm    <- read.csv("data/lstm_forecasts.csv")     # stored LSTM forecasts (see 99_lstm_optional.R)
lstm_at <- function(o) sapply(1:H_MAX, function(h) {
  v <- lstm$f_log[lstm$origin == o & lstm$h == h]; if (length(v)) v else NA })

rows <- list()
for (o in origins) {
  i  <- which(oil$year == o)
  yy <- oil$y[1:i]                                  # only data available at the origin
  fc <- lapply(MODELS, function(f) tryCatch(f(yy), error = function(e) {
    message("Model failed at origin ", o, ": ", conditionMessage(e))
    list(mean = rep(NA, H_MAX), sd = rep(NA, H_MAX))
  }))
  fc[["LSTM"]] <- list(mean = lstm_at(o), sd = rep(NA, H_MAX))
  pts <- sapply(fc, `[[`, "mean")                   # equal-weight combination of eight models
  fc[["Combination"]] <- list(mean = rowMeans(pts, na.rm = TRUE), sd = rep(NA, H_MAX))

  for (m in names(fc)) for (h in HORIZONS) if (i + h <= nrow(oil)) {
    rows[[length(rows) + 1]] <- data.frame(model = m, origin = o, target = o + h, h = h,
                                           f = fc[[m]]$mean[h], sd = fc[[m]]$sd[h], y = oil$y[i + h])
  }
  cat("origin", o, "done\n")
}

fcst <- do.call(rbind, rows)
fcst$e <- 100 * (fcst$y - fcst$f)                   # forecast error, log-percentage points
write.csv(fcst, "output/intermediate/forecasts.csv", row.names = FALSE)
