# =============================================================================
# 30_intervals.R  -  Section 5.4: prediction interval performance
# Table 5 (RW and combination), Table A1 (all models), Figure 3 data,
# and the interval numbers quoted in the text
# =============================================================================

fcst <- read.csv("output/intermediate/forecasts.csv")

# ---- Build the four interval types for every model, horizon and level -------
ints <- do.call(rbind, lapply(MODEL_ORDER, function(m) do.call(rbind, lapply(HORIZONS, function(h) {
  do.call(rbind, lapply(ALPHAS, function(a) {
    r <- build_intervals(fcst[fcst$model == m & fcst$h == h, ], alpha = a)
    if (is.null(r)) NULL else cbind(model = m, h = h, level = 100 * (1 - a), r)
  }))
}))))
write.csv(ints, "output/intermediate/intervals.csv", row.names = FALSE)

summ <- ints |> group_by(level, model, method, h) |>
  summarise(n = n(), coverage = mean(cover), IS = mean(IS), .groups = "drop")
write.csv(summ, "output/intermediate/interval_summary.csv", row.names = FALSE)
s95 <- subset(summ, level == 95)
cell <- function(m, h, meth, what) { v <- s95[[what]][s95$model == m & s95$h == h & s95$method == meth]
  if (length(v)) v else NA }

# ---- Table 5: RW and combination, 95% ---------------------------------------
table5 <- do.call(rbind, lapply(c("RW", "Combination"), function(m) {
  meths <- if (m == "RW") METHODS else METHODS[-1]
  do.call(rbind, lapply(meths, function(meth) data.frame(
    Model = m, Method = meth,
    Cov_h1 = cell(m, 1, meth, "coverage"), Cov_h3 = cell(m, 3, meth, "coverage"), Cov_h5 = cell(m, 5, meth, "coverage"),
    IS_h1 = cell(m, 1, meth, "IS"), IS_h3 = cell(m, 3, meth, "IS"), IS_h5 = cell(m, 5, meth, "IS"))))
}))
table5[, 3:5] <- round(table5[, 3:5], 2); table5[, 6:8] <- round(table5[, 6:8])
save_table(table5, "Table5_intervals_RW_combination")

# ---- Table A1: all models, 95%; "score (coverage)", best score marked -------
tableA1 <- do.call(rbind, lapply(MODEL_ORDER, function(m) do.call(rbind, lapply(HORIZONS, function(h) {
  sc <- sapply(METHODS, function(meth) cell(m, h, meth, "IS"))
  cv <- sapply(METHODS, function(meth) cell(m, h, meth, "coverage"))
  txt <- ifelse(is.na(sc), "--", sprintf("%.1f (%.2f)", sc, cv))
  best <- which.min(sc); txt[best] <- paste0(txt[best], " *")
  data.frame(Model = m, h = h, t(setNames(txt, METHODS)), check.names = FALSE)
}))))
save_table(tableA1, "TableA1_interval_scores_all_models")   # * = lowest score in the row

# Same forecasts for every method within each model and horizon (Section 4.5)
n_check <- s95 |> group_by(model, h) |> summarise(same_n = length(unique(n)) == 1, n = n[1], .groups = "drop")
note("All methods use the same forecasts", all(n_check$same_n))
note("Forecasts evaluated at h = 1, 3, 5", unique(n_check$n))

# ---- Numbers quoted in Section 5.4 ------------------------------------------
best <- s95 |> group_by(model, h) |> summarise(best = method[which.min(IS)], .groups = "drop")
note("Rolling-10 lowest score (cases of 27)", sum(best$best == "Rolling-10"))
lowest <- s95 |> group_by(h) |> slice_min(IS, n = 1)
note("Lowest score by horizon (model, method, score)",
     paste0("h=", lowest$h, ": ", lowest$model, ", ", lowest$method, ", ", round(lowest$IS, 1)))
note("BreakTrend-AR model-based coverage h=3, h=5",
     round(c(cell("BreakTrend-AR", 3, "Model-based", "coverage"), cell("BreakTrend-AR", 5, "Model-based", "coverage")), 2))
r80 <- subset(summ, level == 80 & method == "Rolling-10")
note("Rolling-10 coverage at 80% (min, max)", round(range(r80$coverage), 2))
m80 <- subset(summ, level == 80 & method == "Model-based")
note("Model-based coverage at 80% by model/h", paste0(m80$model, " h", m80$h, "=", round(m80$coverage, 2)))

# ---- ACI sensitivity to the step size gamma (95%) ---------------------------
aci_sens <- do.call(rbind, lapply(c("RW", "Combination"), function(m) do.call(rbind,
  lapply(c(0.005, 0.05, 0.1, 0.2), function(gm) do.call(rbind, lapply(HORIZONS, function(h) {
    r <- build_intervals(fcst[fcst$model == m & fcst$h == h, ], 0.05, gamma = gm)
    r <- r[r$method == "ACI", ]
    data.frame(model = m, gamma = gm, h = h, coverage = round(mean(r$cover), 2), IS = round(mean(r$IS), 1))
  }))))))
save_table(aci_sens, "Text_ACI_gamma_sensitivity")
