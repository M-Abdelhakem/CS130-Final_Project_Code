# =============================================================================
# 04_memo_figures.R
# Builds the two compact two-panel figures used in the memo from the saved
# results of 01_replication.R and 03_extension.R (no re-estimation).
# Run from code/:  Rscript 04_memo_figures.R      Needs: dplyr, ggplot2, patchwork
# =============================================================================
suppressMessages({ library(dplyr); library(ggplot2); library(patchwork) })
theme_set(theme_bw(base_size = 9) + theme(plot.title = element_text(size = 9, face = "bold"),
                                          legend.position = "bottom",
                                          legend.margin = margin(0, 0, 0, 0)))
TD <- as.Date("2017-07-01")
rep <- readRDS("output/replication_results.rds")
ext <- readRDS("output/extension_results.rds")
shade <- function(end) annotate("rect", xmin = TD, xmax = end, ymin = -Inf, ymax = Inf, alpha = .12)
ylab_rate <- "Hate crimes per 1,000\n(annualized)"

# ---- Figure 1: replication of the paper's Figure 2 -----------------------------
mc <- rep$mc
a <- data.frame(date = mc$time, Observed = mc$Y.tr[, 1], Imputed = mc$Y.ct[, 1]) %>%
  tidyr::pivot_longer(-date, names_to = "series", values_to = "rate")
p1a <- ggplot(a, aes(date, rate, linetype = series)) + shade(max(a$date)) + geom_line() +
  scale_linetype_manual(values = c(Observed = "solid", Imputed = "dashed")) +
  labs(x = NULL, y = ylab_rate, linetype = NULL, title = "A. Merseyside vs. imputed counterfactual")
g <- rep$gaps
p1b <- ggplot(g, aes(date, gap, group = county)) + shade(max(g$date)) +
  geom_hline(yintercept = 0, linewidth = .3) +
  geom_line(data = filter(g, county != "merseyside"), colour = "grey70", linewidth = .35) +
  geom_line(data = filter(g, county == "merseyside"), colour = "black", linewidth = .8) +
  labs(x = NULL, y = "Observed minus imputed", title = "B. Merseyside (black) vs. 23 placebo forces")
ggsave("figures/memo_fig1_replication.pdf", p1a + p1b, width = 7.2, height = 2.6)
ggsave("figures/memo_fig1_replication.png", p1a + p1b, width = 7.2, height = 2.6, dpi = 200)

# ---- Figure 2: classic synthetic control ---------------------------------------
sc <- ext$sc
dates <- sort(unique(as.Date(ext$placebo$date)))
b <- data.frame(date = dates, Merseyside = sc$y1, Synthetic = sc$y0) %>%
  tidyr::pivot_longer(-date, names_to = "series", values_to = "rate")
p2a <- ggplot(b, aes(date, rate, linetype = series)) + shade(max(dates)) + geom_line() +
  scale_linetype_manual(values = c(Merseyside = "solid", Synthetic = "dashed")) +
  labs(x = NULL, y = ylab_rate, linetype = NULL,
       title = "A. Merseyside vs. classic synthetic control")
loo <- ext$loo
lo <- data.frame(date = dates, gap = loo$gap[[which(loo$dropped == "london")]])
pl <- ext$placebo
p2b <- ggplot(pl, aes(date, gap, group = county)) + shade(max(dates)) +
  geom_hline(yintercept = 0, linewidth = .3) +
  geom_line(data = filter(pl, county != "merseyside"), colour = "grey70", linewidth = .35) +
  geom_line(data = filter(pl, county == "merseyside"), colour = "black", linewidth = .8) +
  geom_line(data = lo, aes(date, gap), inherit.aes = FALSE, colour = "black", linetype = "dotted", linewidth = .7) +
  labs(x = NULL, y = "Actual minus synthetic",
       title = "B. Gaps: Merseyside (solid), no London (dotted)")
ggsave("figures/memo_fig2_classic_sc.pdf", p2a + p2b, width = 7.2, height = 2.6)
ggsave("figures/memo_fig2_classic_sc.png", p2a + p2b, width = 7.2, height = 2.6, dpi = 200)
cat("Memo figures written.\n")
