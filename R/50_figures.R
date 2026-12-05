# =============================================================================
# 50_figures.R  -  Figure 1 (Section 3) and Figure 3 (Section 5.4)
# Figure 2 (analytical framework) is a TikZ drawing: latex/figure2_flowchart.tex
# =============================================================================

NAVY <- "#1F3A5F"; ACCENT <- "#C8743A"; GREY <- "#4A5568"
TINTS <- c("#E3ECF6", "#E4F0EA", "#F7EEDF", "#E3ECF6")
theme_paper <- theme_classic(base_size = 10, base_family = "serif") +
  theme(axis.line = element_line(colour = GREY), axis.text = element_text(colour = GREY),
        panel.grid.major.y = element_line(colour = "#D9DEE5", linewidth = 0.3))

# ---- Figure 1: production with Bai-Perron trend regimes ---------------------
edges <- c(0, bk, nrow(oil))
fit_lines <- do.call(rbind, lapply(seq_len(length(edges) - 1), function(j) {
  idx <- (edges[j] + 1):edges[j + 1]
  data.frame(year = oil$year[idx], fit = exp(fitted(lm(oil$y[idx] ~ idx))), regime = j)
}))
shade <- data.frame(start = oil$year[edges[-length(edges)] + 1] - 0.5, end = oil$year[edges[-1]] + 0.5)
shade$label <- paste0(shade$start + 0.5, "-", shade$end - 0.5, "\ntrend ", trend_regimes$trend_growth, "%/yr")
shade$tint  <- TINTS[seq_len(nrow(shade))]
peaks <- subset(oil, year %in% c(1980, 1985, 2022))

fig1 <- ggplot(oil, aes(year, prod)) +
  geom_rect(data = shade, inherit.aes = FALSE,
            aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf, fill = tint)) +
  scale_fill_identity() +
  geom_vline(xintercept = shade$start[-1], linetype = "dotted", colour = GREY, linewidth = 0.3) +
  geom_line(data = fit_lines, aes(year, fit, group = regime, linetype = "Fitted regime trend"),
            colour = ACCENT, linewidth = 0.6) +
  geom_line(aes(linetype = "Production"), colour = NAVY, linewidth = 0.7) +
  geom_point(colour = NAVY, size = 0.9) +
  geom_text(data = shade, aes(x = (start + end) / 2, y = 4750, label = label),
            size = 2.4, colour = GREY, family = "serif", lineheight = 0.9) +
  geom_text(data = peaks, aes(label = paste0(year, ": ", format(round(prod), big.mark = ","))),
            nudge_y = c(150, -300, 150), size = 2.5, colour = NAVY, family = "serif") +
  scale_linetype_manual(values = c("Fitted regime trend" = "dashed", "Production" = "solid"), name = NULL) +
  scale_y_continuous(limits = c(0, 4950), expand = c(0, 0), labels = scales::comma) +
  labs(x = "Year", y = "Million barrels per year") + theme_paper +
  theme(legend.position = c(0.85, 0.12), legend.background = element_blank())
ggsave("output/figures/figure1.pdf", fig1, width = 6.5, height = 3.3)
ggsave("output/figures/figure1.png", fig1, width = 6.5, height = 3.3, dpi = 300)

# ---- Figure 3: coverage and interval score at h = 3 -------------------------
sel <- c("RW", "ETS-damped", "BreakTrend-AR", "Combination")
d3  <- subset(summ, level == 95 & h == 3 & model %in% sel) |>
  mutate(model = factor(model, sel, labels = c("RW", "ETS-\ndamped", "BreakTrend-\nAR", "Combi-\nnation")),
         method = factor(method, METHODS))
fills <- c("Model-based" = "#A9B7C9", "Conformal" = "#6A9AC4", "ACI" = "#7FB49A", "Rolling-10" = NAVY)

p_cov <- ggplot(d3, aes(model, coverage, fill = method)) +
  geom_col(position = position_dodge(0.8), width = 0.75, colour = "white", linewidth = 0.2) +
  geom_hline(yintercept = 0.95, linetype = "dashed", colour = ACCENT) +
  scale_fill_manual(values = fills) + scale_y_continuous(limits = c(0, 1.08), expand = c(0, 0)) +
  labs(title = "(a) Empirical coverage, h = 3", x = NULL, y = NULL, fill = NULL) + theme_paper
p_is <- ggplot(d3, aes(model, IS, fill = method)) +
  geom_col(position = position_dodge(0.8), width = 0.75, colour = "white", linewidth = 0.2) +
  scale_fill_manual(values = fills) + scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(title = "(b) Mean interval score, h = 3", x = NULL, y = "Lower is better", fill = NULL) + theme_paper
fig3 <- (p_cov | p_is) + plot_layout(guides = "collect") &
  theme(legend.position = "bottom", plot.title = element_text(size = 9))
ggsave("output/figures/figure3.pdf", fig3, width = 6.9, height = 3.3)
ggsave("output/figures/figure3.png", fig3, width = 6.9, height = 3.3, dpi = 300)
cat("Figures 1 and 3 saved in output/figures\n")
