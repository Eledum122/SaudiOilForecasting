# =============================================================================
# 05_intervals.R  -  reliability of prediction intervals
# Four methods: Model-based, Conformal, ACI, Rolling-10; levels 95% and 80%
# Output: Table 3, full coverage / interval-score tables, ACI sensitivity
# =============================================================================

fcst <- read.csv("output/forecasts.csv")
METHODS <- c("Model-based", "Conformal", "ACI", "Rolling-10")

# ---- Build intervals for every model, horizon and level --------------------
ints <- do.call(rbind, lapply(MODEL_ORDER, function(m) {
  do.call(rbind, lapply(HORIZONS, function(h) {
    do.call(rbind, lapply(ALPHAS, function(a) {
      d <- fcst[fcst$model == m & fcst$h == h, ]
      r <- build_intervals(d, alpha = a)
      if (is.null(r)) return(NULL)
      cbind(model = m, h = h, level = 100 * (1 - a), r)
    }))
  }))
}))
write.csv(ints, "output/intervals.csv", row.names = FALSE)

summ <- ints |> group_by(level, model, method, h) |>
  summarise(coverage = mean(cover), IS = mean(IS), .groups = "drop")
write.csv(summ, "output/tables/interval_summary_all.csv", row.names = FALSE)

# ---- Table 3: RW and Combination, 95% --------------------------------------
table3 <- summ |>
  filter(level == 95, model %in% c("RW", "Combination")) |>
  mutate(method = factor(method, METHODS), model = factor(model, c("RW", "Combination"))) |>
  arrange(model, method) |>
  pivot_wider(names_from = h, values_from = c(coverage, IS))
print(table3, width = Inf)
write.csv(table3, "output/tables/table3_intervals.csv", row.names = FALSE)

# ---- How often is Rolling-10 the best interval (lowest score)? -------------
best <- summ |> filter(level == 95) |> group_by(model, h) |>
  summarise(best = method[which.min(IS)], .groups = "drop")
cat("Rolling-10 has the lowest 95% interval score in",
    sum(best$best == "Rolling-10"), "of", nrow(best), "model-horizon cases\n")

# ---- ACI sensitivity to the step size gamma (95%) --------------------------
aci_sens <- do.call(rbind, lapply(c("RW", "Combination"), function(m) {
  do.call(rbind, lapply(c(0.005, 0.05, 0.1, 0.2), function(gm) {
    do.call(rbind, lapply(HORIZONS, function(h) {
      r <- build_intervals(fcst[fcst$model == m & fcst$h == h, ], 0.05, gamma = gm)
      r <- r[r$method == "ACI", ]
      data.frame(model = m, gamma = gm, h = h, coverage = mean(r$cover), IS = mean(r$IS))
    }))
  }))
}))
print(aci_sens, digits = 3)
write.csv(aci_sens, "output/tables/aci_gamma_sensitivity.csv", row.names = FALSE)
