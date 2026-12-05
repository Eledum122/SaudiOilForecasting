# =============================================================================
# 22_table6_windows.R  -  Section 5.5, Table 6: sensitivity to the first origin
# =============================================================================

fcst <- read.csv("output/intermediate/forecasts.csv")
show <- c("RW-drift", "BreakTrend-AR", "LSTM", "Combination")

table6 <- do.call(rbind, lapply(c(1985, 1991, 1995, 2000), function(first) {
  d  <- subset(fcst, origin >= first)
  r  <- d |> group_by(model, h) |> summarise(rmse = sqrt(mean(e^2)), .groups = "drop")
  rw <- setNames(r$rmse[r$model == "RW"], r$h[r$model == "RW"])
  r$ratio <- r$rmse / rw[as.character(r$h)]
  cells <- sapply(show, function(m) paste(sprintf("%.2f", r$ratio[r$model == m][order(r$h[r$model == m])]),
                                          collapse = " / "))
  data.frame(First_origin = ifelse(first == FIRST_EVAL, paste(first, "(main)"), first), t(cells),
             check.names = FALSE)
}))
save_table(table6, "Table6_first_origin_sensitivity")   # each cell: h = 1 / 3 / 5
