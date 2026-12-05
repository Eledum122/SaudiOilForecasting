# =============================================================================
# 21_table4_point_accuracy.R  -  Sections 5.2-5.3
# Table 4 (RMSE relative to RW, Diebold-Mariano/HLN), model confidence set,
# Giacomini-Rossi fluctuation test
# =============================================================================

fcst <- read.csv("output/intermediate/forecasts.csv")
ev   <- subset(fcst, origin >= FIRST_EVAL)
rmse <- function(e) sqrt(mean(e^2))
errs <- function(d, m, h) { s <- d[d$model == m & d$h == h, ]; s$e[order(s$origin)] }
stars <- function(p) ifelse(p < 0.05, "**", ifelse(p < 0.10, "*", ""))

# ---- Table 4 -----------------------------------------------------------------
rmse_rw <- sapply(HORIZONS, function(h) rmse(errs(ev, "RW", h)))
table4 <- data.frame(Model = MODEL_ORDER)
for (k in seq_along(HORIZONS)) {
  h <- HORIZONS[k]
  table4[[paste0("h=", h)]] <- sapply(MODEL_ORDER, function(m) {
    if (m == "RW") return(sprintf("%.2f", rmse_rw[k]))
    p <- dm_hln(errs(ev, m, h), errs(ev, "RW", h), h)["p"]
    sprintf("%.2f%s", rmse(errs(ev, m, h)) / rmse_rw[k], stars(p))
  })
}
save_table(table4, "Table4_relative_RMSE")   # RW row: RMSE; others: ratio to RW

# ---- Model confidence set, h = 1 and 3 (text, Section 5.2) ------------------
mcs <- sapply(c(1, 3), function(h) {
  L <- sapply(MODEL_ORDER, function(m) errs(ev, m, h)^2)
  mcs_pvalues(L, B = 5000, block = max(2, h))
})
mcs <- data.frame(Model = MODEL_ORDER, p_h1 = round(mcs[, 1], 3), p_h3 = round(mcs[, 2], 3))
save_table(mcs, "Text_model_confidence_set")
note("Excluded from 10% MCS at h=1", MODEL_ORDER[mcs$p_h1 < 0.10])
note("Excluded from 10% MCS at h=3", MODEL_ORDER[mcs$p_h3 < 0.10])

# ---- Giacomini-Rossi fluctuation test, h = 1 (Section 5.3) ------------------
n_eval <- length(errs(ev, "RW", 1)); window <- round(0.3 * n_eval)
end_years <- sort(unique(ev$target[ev$h == 1]))[window:n_eval]
fluct <- do.call(rbind, lapply(MODEL_ORDER[-1], function(m) data.frame(
  model = m, end_year = end_years,
  stat = gr_fluctuation(errs(ev, m, 1), errs(ev, "RW", 1), window))))
write.csv(fluct, "output/intermediate/fluctuation_statistics.csv", row.names = FALSE)
fluct_sum <- fluct |> group_by(model) |>
  summarise(max = round(max(stat), 2), min = round(min(stat), 2),
            better_than_RW = paste(end_year[stat > GR_CRIT], collapse = ","),
            worse_than_RW = paste(end_year[stat < -GR_CRIT], collapse = ","))
save_table(fluct_sum, "Text_fluctuation_test")
