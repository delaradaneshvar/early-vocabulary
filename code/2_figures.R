# Figures, made from the saved results.
suppressMessages({library(ggplot2); library(jsonlite); library(patchwork)})
d <- read.csv("data/vocabulary.csv")
s <- fromJSON("results/summary.json", simplifyVector = FALSE)
cv <- read.csv("results/quantile_curves.csv")
dir.create("figures", showWarnings = FALSE)
blue <- "#257de0"; orange <- "#f47230"; ink <- "#191919"; ink2 <- "#666666"; grid <- "#e7e7e7"
th <- theme_minimal(base_size = 10) + theme(panel.grid.minor = element_blank(),
  panel.grid.major.x = element_blank(), panel.grid.major.y = element_line(colour = grid, linewidth = .3),
  axis.text = element_text(colour = ink2), axis.title = element_text(colour = ink2),
  axis.line.x = element_line(colour = "#c2c2c2", linewidth = .4), plot.tag = element_text(face = "bold", colour = ink))
# Figure 1: every child, with fitted percentiles
lab <- data.frame(age = 30.15, y = as.numeric(tail(cv[, c("q10", "q25", "q50", "q75", "q90")], 1)),
                  t = c("10th", "25th", "50th", "75th", "90th"))
set.seed(1)
f1 <- ggplot(d, aes(age, production)) +
  annotate("rect", xmin = c(17.6, 23.6), xmax = c(18.4, 24.4), ymin = 0, ymax = 680, fill = grid, alpha = .7) +
  geom_point(position = position_jitter(width = .22, height = 0), colour = blue, alpha = .38, size = .9, stroke = 0) +
  geom_line(data = cv, aes(age, q10), colour = ink, linewidth = .5, linetype = "22") +
  geom_line(data = cv, aes(age, q25), colour = ink, linewidth = .5, linetype = "42") +
  geom_line(data = cv, aes(age, q50), colour = ink, linewidth = 1) +
  geom_line(data = cv, aes(age, q75), colour = ink, linewidth = .5, linetype = "42") +
  geom_line(data = cv, aes(age, q90), colour = ink, linewidth = .5, linetype = "22") +
  geom_text(data = lab, aes(age, y, label = t), hjust = 0, size = 2.9, colour = ink2) +
  scale_x_continuous(breaks = seq(16, 30, 2), limits = c(15.6, 31.3), expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(0, 600, 100), limits = c(0, 682), expand = c(0.01, 0)) +
  labs(x = "Age (months)", y = "Words produced (of 680)") + th
ggsave("figures/figure1.pdf", f1, width = 6.4, height = 3.6)
# Figure 2: difference by quantile
r <- do.call(rbind, lapply(s$quantile_regression, as.data.frame))
long <- rbind(data.frame(tau = r$tau, grp = "Girls minus boys", e = r$girl, lo = r$girl_lo, hi = r$girl_hi),
              data.frame(tau = r$tau, grp = "College degree minus less education", e = r$college, lo = r$college_lo, hi = r$college_hi))
long$grp <- factor(long$grp, levels = unique(long$grp))
f2 <- ggplot(long, aes(tau * 100, e, colour = grp)) +
  geom_hline(yintercept = 0, colour = "#c2c2c2", linewidth = .4) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = .7, position = position_dodge(width = 6)) +
  geom_point(aes(shape = grp), size = 2.6, position = position_dodge(width = 6)) +
  scale_colour_manual(values = c(blue, orange), name = NULL) +
  scale_shape_manual(values = c(16, 15), name = NULL) +
  scale_x_continuous(breaks = c(10, 25, 50, 75, 90), labels = paste0(c(10, 25, 50, 75, 90), "th")) +
  labs(x = "Percentile of vocabulary, given age", y = "Difference in words (95% CI)") +
  th + theme(legend.position = "top", legend.text = element_text(colour = ink2))
ggsave("figures/figure2.pdf", f2, width = 6.2, height = 3.0)
