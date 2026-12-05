# =============================================================================
# 11_table2_unit_root.R  -  Section 5.1, Table 2: unit root and stationarity tests
# ADF and KPSS on log production (y) and annual growth (g); Zivot-Andrews on y
# =============================================================================

y <- oil$y; g <- na.omit(oil$g)

# ADF: lag order (0-10) chosen by AIC, then the test is re-estimated with that
# lag on the full available sample; returns lags, statistic, 5% cv and p-value
adf_row <- function(x, type) {
  sel  <- ur.df(x, type = type, lags = 10, selectlags = "AIC")
  lags <- sum(grepl("z.diff.lag", names(coef(sel@testreg))))
  t    <- ur.df(x, type = type, lags = lags, selectlags = "Fixed")
  stat <- t@teststat[1]; cv <- t@cval[1, "5pct"]
  p <- punitroot(stat, N = length(x), trend = ifelse(type == "trend", "ct", "c"))
  c(lags = lags, stat = stat, cv5 = cv, p = p)
}

# KPSS with automatic bandwidth ("short" lag rule); 5% critical values of KPSS (1992)
kpss_row <- function(x, null) {
  t <- suppressWarnings(kpss.test(x, null = null, lshort = TRUE))
  c(lags = unname(t$parameter), stat = unname(t$statistic),
    cv5 = ifelse(null == "Trend", 0.146, 0.463), p = t$p.value)
}

# Zivot-Andrews, break in intercept and trend; lag (0-4) chosen by AIC
za_best <- NULL; za_lag <- NA
for (L in 0:4) {
  za <- ur.za(y, model = "both", lag = L)
  if (is.null(za_best) || AIC(za@testreg) < AIC(za_best@testreg)) { za_best <- za; za_lag <- L }
}

is_kpss <- c(FALSE, TRUE, FALSE, FALSE, TRUE)   # KPSS p-values are bounded at 0.10
r <- rbind(adf_row(y, "trend"), kpss_row(y, "Trend"),
           c(lags = za_lag, stat = za_best@teststat, cv5 = za_best@cval[2], p = NA),
           adf_row(g, "drift"), kpss_row(g, "Level"))
table2 <- data.frame(Series = c("ln P", "", "", "g", ""),
                     Test = c("ADF", "KPSS", "Zivot-Andrews", "ADF", "KPSS"),
                     Terms = c("c,t", "c,t", "c,t", "c", "c"),
                     Lags = r[, "lags"], Statistic = round(r[, "stat"], 3),
                     CV_5pct = round(r[, "cv5"], 3),
                     p_value = ifelse(is.na(r[, "p"]), "", ifelse(r[, "p"] >= 0.1 & is_kpss,
                                      ">0.10", ifelse(r[, "p"] < 0.001, "<0.001", sprintf("%.3f", r[, "p"])))),
                     Break_year = c("", "", oil$year[za_best@bpoint], "", ""))
save_table(table2, "Table2_unit_root_tests")
# Notes: KPSS p-values are interpolated and bounded to [0.01, 0.10];
# urca does not report a p-value for Zivot-Andrews, so the 5% critical value is used.
