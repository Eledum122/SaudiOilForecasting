# =============================================================================
# 07_figures.R  -  Figure 1 (production and regimes), Figure 2 (interval reliability)
# =============================================================================

theme_paper <- theme_classic(base_size = 10, base_family = "serif")

# ---- Figure 1 ---------------------------------------------------------------
edges <- c(0, bk, nrow(oil))
fit_lines <- do.call(rbind, lapply(seq_len(length(edges) - 1), function(j) {
  idx <- (edges[j] + 1):edges[j + 1]
  data.frame(year = oil$year[idx], fit = exp(fitted(lm(oil$y[idx] ~ idx))), regime = j)
}))
shade <- data.frame(start = oil$year[edges[-length(edges)] + 1] - 0.5,
                    end = oil$year[edges[-1]] + 0.5)
shade$label <- paste0(shade$start + 0.5, "–", shade$end - 0.5)
shade$fill  <- seq_len(nrow(shade)) %% 2 == 0

fig1 <- ggplot(oil, aes(year, prod)) +
  geom_rect(data = subset(shade, fill), inherit.aes = FALSE,
            aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf), fill = "grey92") +
  geom_line(data = fit_lines, aes(year, fit, group = regime),
            linetype = "dashed", colour = "grey35") +
  geom_line(linewidth = 0.6) + geom_point(size = 0.7) +
  geom_text(data = shade, aes(x = (start + end) / 2, y = 4200, label = label),
            size = 2.8, colour = "grey30", family = "serif") +
  scale_y_continuous(limits = c(0, 4400), expand = c(0, 0)) +
  labs(x = "Year", y = "Million barrels per year") + theme_paper
ggsave("output/figures/figure1.pdf", fig1, width = 6.3, height = 3.2)
ggsave("output/figures/figure1.png", fig1, width = 6.3, height = 3.2, dpi = 300)

# ---- Figure 2 ---------------------------------------------------------------
sel <- c("RW", "ETS-damped", "BreakTrend-AR", "Combination")
d2  <- summ |> filter(level == 95, h == 3, model %in% sel) |>
  mutate(model = factor(model, sel, labels = c("RW", "ETS-\ndamped", "Break-\ntrend AR", "Combin-\nation")),
         method = factor(method, METHODS))
fills <- c("Model-based" = "grey85", "Conformal" = "grey65", "ACI" = "grey45", "Rolling-10" = "grey15")

p_cov <- ggplot(d2, aes(model, coverage, fill = method)) +
  geom_col(position = position_dodge(0.8), width = 0.75, colour = "black", linewidth = 0.2) +
  geom_hline(yintercept = 0.95, linetype = "dashed") +
  scale_fill_manual(values = fills) + scale_y_continuous(limits = c(0, 1.05), expand = c(0, 0)) +
  labs(title = "(a) Coverage of 95% intervals, h = 3", x = NULL, y = NULL, fill = NULL) + theme_paper
p_is <- ggplot(d2, aes(model, IS, fill = method)) +
  geom_col(position = position_dodge(0.8), width = 0.75, colour = "black", linewidth = 0.2) +
  scale_fill_manual(values = fills) + scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(title = "(b) Interval score, h = 3 (lower is better)", x = NULL, y = NULL, fill = NULL) + theme_paper

fig2 <- (p_cov | p_is) + plot_layout(guides = "collect") &
  theme(legend.position = "bottom", plot.title = element_text(size = 9))
ggsave("output/figures/figure2.pdf", fig2, width = 6.8, height = 3.3)
ggsave("output/figures/figure2.png", fig2, width = 6.8, height = 3.3, dpi = 300)
cat("Figures saved in output/figures\n")
