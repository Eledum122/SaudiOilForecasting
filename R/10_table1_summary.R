# =============================================================================
# 10_table1_summary.R  -  Section 3, Table 1: summary statistics
# =============================================================================

moments_summary <- function(x) {
  x <- x[!is.na(x)]; n <- length(x); m <- mean(x); d <- x - m
  skew <- mean(d^3) / mean(d^2)^1.5                 # sample skewness
  kurt <- mean(d^4) / mean(d^2)^2 - 3               # excess kurtosis
  jb   <- n / 6 * (skew^2 + kurt^2 / 4)             # Jarque-Bera statistic
  data.frame(N = n, Mean = m, Median = median(x), Std_dev = sd(x),
             Min = min(x), Max = max(x), Skewness = skew, Kurtosis = kurt,
             JB_p = pchisq(jb, df = 2, lower.tail = FALSE))
}

periods <- list("Full" = c(1962, 2025), "Before 1992" = c(1962, 1991), "From 1992" = c(1992, 2025))
table1 <- do.call(rbind, lapply(c("Production", "Growth (%)"), function(s) {
  do.call(rbind, lapply(names(periods), function(p) {
    rng <- periods[[p]]; sel <- oil$year >= rng[1] & oil$year <= rng[2]
    x <- if (s == "Production") oil$prod[sel] else oil$g[sel]
    first <- if (s == "Production") rng[1] else max(rng[1], 1963)
    cbind(Series = s, Period = paste0(first, "-", rng[2]), round(moments_summary(x), 2))
  }))
}))
save_table(table1, "Table1_summary_statistics")
