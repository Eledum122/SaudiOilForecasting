# =============================================================================
# 12_table3_breaks.R  -  Section 5.1, Table 3: trend and variance regimes
# Bai-Perron broken trend (BIC and LWZ) and ICSS variance breaks
# =============================================================================

years <- oil$year; y <- oil$y; g <- na.omit(oil$g); g_years <- years[-1]

# ---- Panel A: Bai-Perron trend breaks ---------------------------------------
bp_tab <- bai_perron_trend(y, trim = 0.15, M = 5)
save_table(bp_tab, "Table3_support_BaiPerron_selection")
m_bic <- bp_tab$m[which.min(bp_tab$BIC)]; m_lwz <- bp_tab$m[which.min(bp_tab$LWZ)]
bk    <- as.integer(strsplit(bp_tab$breaks[bp_tab$m == m_bic], ",")[[1]])
note("Breaks selected (BIC, LWZ)", c(m_bic, m_lwz))
note("First years of new trend regimes", years[bk + 1])
trend_regimes <- regime_trend_growth(y, years, bk)

# ---- Panel B: ICSS variance breaks ------------------------------------------
vb <- icss(g)
note("ICSS breaks (last year of regime)", g_years[vb])
edges <- c(0, vb, length(g))
var_regimes <- do.call(rbind, lapply(seq_len(length(edges) - 1), function(j) {
  idx <- (edges[j] + 1):edges[j + 1]
  data.frame(Period = paste0(g_years[min(idx)], "-", g_years[max(idx)]), SD_growth = round(sd(g[idx]), 1))
}))

table3 <- rbind(data.frame(Panel = "A. Trend regimes", Period = trend_regimes$regime,
                           Value = trend_regimes$trend_growth, Unit = "% per year"),
                data.frame(Panel = "B. Variance regimes", Period = var_regimes$Period,
                           Value = var_regimes$SD_growth, Unit = "SD, percentage points"))
save_table(table3, "Table3_trend_and_variance_regimes")

# ---- Volatility before and from 1992 (text, Section 5.1) --------------------
pre <- g[g_years <= 1991]; post <- g[g_years >= 1992]
F_stat <- var(pre) / var(post)
F_p    <- pf(F_stat, length(pre) - 1, length(post) - 1, lower.tail = FALSE)
grp    <- factor(ifelse(g_years <= 1991, "pre", "post"))
lev_p  <- anova(lm(abs(g - ave(g, grp, FUN = median)) ~ grp))[1, "Pr(>F)"]   # Levene (median)
note("SD growth 1963-1991 / 1992-2025", round(c(sd(pre), sd(post)), 1))
note("Variance-ratio F and p", c(round(F_stat, 2), signif(F_p, 2)))
note("Levene p", signif(lev_p, 2))
