# =============================================================================
# 02_breaks.R  -  descriptive statistics, unit root tests, trend and variance breaks
# Output: Table 1 (regimes) and test results
# =============================================================================

y <- oil$y; g <- na.omit(oil$g); years <- oil$year; g_years <- years[-1]

# ---- Descriptive statistics -------------------------------------------------
desc <- data.frame(
  series = c("Production (million bbl)", "Growth (%)"),
  mean = c(mean(oil$prod), mean(g)), sd = c(sd(oil$prod), sd(g)),
  min = c(min(oil$prod), min(g)), max = c(max(oil$prod), max(g)))
print(desc, digits = 4)

# ---- Unit root tests (max lag 10, chosen by AIC) --------------------------------------------------------
adf_y  <- ur.df(y, type = "trend", lags = 10, selectlags = "AIC")
adf_g  <- ur.df(g, type = "drift", lags = 10, selectlags = "AIC")
kpss_y <- kpss.test(y, null = "Trend")

# Zivot-Andrews (break in intercept and trend); lag chosen by AIC
za_best <- NULL
for (L in 0:4) {
  za <- ur.za(y, model = "both", lag = L)
  if (is.null(za_best) || AIC(za@testreg) < AIC(za_best@testreg)) za_best <- za
}

unit_root <- data.frame(
  test = c("ADF log production (trend)", "ADF growth (drift)",
           "KPSS log production (trend)", "Zivot-Andrews log production"),
  statistic = c(adf_y@teststat[1], adf_g@teststat[1], kpss_y$statistic, za_best@teststat),
  p_value = c(punitroot(adf_y@teststat[1], N = length(y), trend = "ct"),
              punitroot(adf_g@teststat[1], N = length(g), trend = "c"),
              kpss_y$p.value, NA),
  note = c("", "", "p-value truncated at 0.10",
           paste0("break = ", years[za_best@bpoint], ", 5% cv = ", za_best@cval[2])))
print(unit_root, digits = 3)
write.csv(unit_root, "output/tables/unit_root_tests.csv", row.names = FALSE)

# ---- Bai-Perron trend breaks (full sample) ----------------------------------
bp_tab <- bai_perron_trend(y, trim = 0.15, M = 5)
print(bp_tab, digits = 4)
m_bic <- bp_tab$m[which.min(bp_tab$BIC)]
m_lwz <- bp_tab$m[which.min(bp_tab$LWZ)]
bk    <- as.integer(strsplit(bp_tab$breaks[bp_tab$m == m_bic], ",")[[1]])
cat("BIC selects", m_bic, "breaks; LWZ selects", m_lwz,
    "; break years:", years[bk + 1], "\n")
trend_regimes <- regime_trend_growth(y, years, bk)
write.csv(bp_tab, "output/tables/bai_perron_selection.csv", row.names = FALSE)

# ---- ICSS variance breaks on growth -----------------------------------------
vb <- icss(g)
cat("ICSS variance breaks (last year of regime):", g_years[vb], "\n")
edges <- c(0, vb, length(g))
var_regimes <- do.call(rbind, lapply(seq_len(length(edges) - 1), function(j) {
  idx <- (edges[j] + 1):edges[j + 1]
  data.frame(regime = paste0(g_years[min(idx)], "-", g_years[max(idx)]),
             sd_growth = round(sd(g[idx]), 1))
}))

# ---- Volatility before and after 1992 --------------------------------------
pre  <- g[g_years <= 1991]; post <- g[g_years >= 1992]
F_stat <- var(pre) / var(post)
F_p    <- pf(F_stat, length(pre) - 1, length(post) - 1, lower.tail = FALSE)
grp    <- factor(ifelse(g_years <= 1991, "pre", "post"))
lev_p  <- anova(lm(abs(g - ave(g, grp, FUN = median)) ~ grp))[1, "Pr(>F)"]   # Brown-Forsythe/Levene
cat(sprintf("SD growth: 1963-1991 = %.1f%%, 1992-2025 = %.1f%%; F = %.2f (p = %.1e); Levene p = %.1e\n",
            sd(pre), sd(post), F_stat, F_p, lev_p))

# ---- Table 1 -----------------------------------------------------------------
table1 <- data.frame(trend_regime = trend_regimes$regime,
                     trend_growth = trend_regimes$trend_growth)
print(table1); print(var_regimes)
write.csv(table1, "output/tables/table1_trend_regimes.csv", row.names = FALSE)
write.csv(var_regimes, "output/tables/table1_variance_regimes.csv", row.names = FALSE)
