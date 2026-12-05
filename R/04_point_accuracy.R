# =============================================================================
# 04_point_accuracy.R  -  RMSE, Diebold-Mariano, model confidence set,
# Giacomini-Rossi fluctuation test, sensitivity to the first origin
# Output: Table 2, Table 4, MCS and fluctuation results
# =============================================================================

fcst <- read.csv("output/forecasts.csv")
MODEL_ORDER <- c("RW", "RW-drift", "ARIMA-exp", "ARIMA-roll20", "ETS-damped",
                 "BreakTrend-AR", "MS-2reg", "LSTM", "Combination")
ev <- subset(fcst, origin >= FIRST_EVAL)
rmse <- function(e) sqrt(mean(e^2))

# ---- RMSE and ratio to RW ---------------------------------------------------
rmse_tab <- ev |>
  group_by(model, h) |> summarise(rmse = rmse(e), .groups = "drop") |>
  pivot_wider(names_from = h, values_from = rmse, names_prefix = "h")
rmse_tab <- rmse_tab[match(MODEL_ORDER, rmse_tab$model), ]
rel_tab  <- rmse_tab
for (h in paste0("h", HORIZONS))
  rel_tab[[h]] <- rmse_tab[[h]] / rmse_tab[[h]][rmse_tab$model == "RW"]

# ---- Diebold-Mariano (HLN) against RW --------------------------------------
errors_of <- function(m, h) ev$e[ev$model == m & ev$h == h][order(ev$origin[ev$model == m & ev$h == h])]
stars <- function(p) ifelse(p < 0.05, "**", ifelse(p < 0.10, "*", ""))

table2 <- data.frame(model = MODEL_ORDER)
for (h in HORIZONS) {
  col <- sapply(MODEL_ORDER, function(m) {
    r <- rel_tab[[paste0("h", h)]][rel_tab$model == m]
    if (m == "RW") return(sprintf("%.2f", rmse_tab[[paste0("h", h)]][rmse_tab$model == "RW"]))
    p <- dm_hln(errors_of(m, h), errors_of("RW", h), h)["p"]
    sprintf("%.2f%s", r, stars(p))
  })
  table2[[paste0("h=", h)]] <- col
}
print(table2)    # RW row = RMSE (%); other rows = ratio to RW
write.csv(table2, "output/tables/table2_relative_rmse_dm.csv", row.names = FALSE)

# ---- Model confidence set (h = 1 and 3) ------------------------------------
mcs <- sapply(c(1, 3), function(h) {
  L <- sapply(MODEL_ORDER, function(m) errors_of(m, h)^2)
  mcs_pvalues(L, B = 5000, block = max(2, h))
})
colnames(mcs) <- c("h=1", "h=3")
print(round(mcs, 3))
write.csv(round(mcs, 3), "output/tables/mcs_pvalues.csv")

# ---- Giacomini-Rossi fluctuation test (h = 1) -------------------------------
n_eval <- length(errors_of("RW", 1)); window <- round(0.3 * n_eval)
target_years <- sort(unique(ev$target[ev$h == 1]))[window:n_eval]
fluct <- do.call(rbind, lapply(MODEL_ORDER[-1], function(m) {
  data.frame(model = m, end_year = target_years,
             stat = gr_fluctuation(errors_of(m, 1), errors_of("RW", 1), window))
}))
fluct_sum <- fluct |> group_by(model) |>
  summarise(max = max(stat), min = min(stat),
            significant_windows = paste(end_year[abs(stat) > GR_CRIT], collapse = ","))
print(fluct_sum)
write.csv(fluct, "output/tables/fluctuation_test.csv", row.names = FALSE)

# ---- Table 4: sensitivity to the first evaluation origin -------------------
table4 <- do.call(rbind, lapply(c(1985, 1991, 1995, 2000), function(first) {
  d <- subset(fcst, origin >= first)
  r <- d |> group_by(model, h) |> summarise(rmse = rmse(e), .groups = "drop")
  rw <- r$rmse[r$model == "RW"]; names(rw) <- r$h[r$model == "RW"]
  r$ratio <- r$rmse / rw[as.character(r$h)]
  out <- r |> filter(model %in% c("RW-drift", "BreakTrend-AR", "LSTM", "Combination")) |>
    group_by(model) |> summarise(ratio = paste(sprintf("%.2f", ratio[order(h)]), collapse = " / "))
  data.frame(first_origin = first, t(setNames(out$ratio, out$model)), check.names = FALSE)
}))
print(table4)
write.csv(table4, "output/tables/table4_first_origin.csv", row.names = FALSE)
