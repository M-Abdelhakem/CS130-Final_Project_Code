# =============================================================================
# 01_replication.R
# Replicates Figure 2 of Alrababa'h, Marble, Mousa & Siegel (2021, APSR),
# "Can Exposure to Celebrities Reduce Prejudice?": the matrix-completion
# synthetic control estimate of Salah's effect on Merseyside hate crimes,
# and the placebo-in-space permutation test.
#
# Run from the code/ folder after 00_setup.R:   Rscript 01_replication.R
# Uses gsynth 1.0.9 (the 2018 CRAN release) from the private library, because
# that version reproduces the published numbers exactly.
# Data: data/original/ (unchanged from https://doi.org/10.7910/DVN/2JKWNS)
# =============================================================================

.libPaths(c(".rlib-gsynth-1.0.9", .libPaths()))
suppressMessages({
  library(dplyr)
  library(ggplot2)
  library(gsynth)
})
stopifnot(packageVersion("gsynth") == "1.0.9")
theme_set(theme_bw(base_size = 11))
dir.create("figures", showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)

TREAT_DATE <- as.Date("2017-07-01")   # first month after Salah signs (June 2017)

# -----------------------------------------------------------------------------
# 1. Data: identical cleaning to the authors' 02_synth_analysis.R
# -----------------------------------------------------------------------------
dat <- read.csv("data/original/merged_hate_crimes.csv", stringsAsFactors = FALSE)
dat$date <- as.Date(dat$date)
dat <- dat %>%
  filter(date <= as.Date("2018-04-01")) %>%   # last month of Merseyside data
  filter(county_str != "cheshire")             # no post-treatment data
estdat <- dat %>% filter(!is.na(hate_crimes_pc))  # gsynth cannot take NAs

n_mers  <- estdat %>% filter(county_str == "merseyside") %>% count(treated)
n_folds <- n_mers$n[n_mers$treated == 0]       # 30 pre-treatment months -> leave-one-out CV

cat("Units:", n_distinct(estdat$county_str),
    "| months:", n_distinct(estdat$date),
    "| Merseyside pre/post months:", n_mers$n, "\n")

# -----------------------------------------------------------------------------
# 2. Main model: the authors' exact call (bootstrap reps cut from 15,000 to 2,000)
# -----------------------------------------------------------------------------
mc <- gsynth(hate_crimes_pc ~ treated, data = estdat,
             index = c("county", "date"), estimator = "mc",
             lambda = seq(0, 2, length.out = 50),
             se = TRUE, nboots = 2000,
             CV = TRUE, k = n_folds, force = "two-way",
             seed = 167, parallel = FALSE)

saved <- readRDS("data/original/matrix_completion_normalized_outcomes.rds")
post  <- mc$time >= TREAT_DATE
pct   <- 100 * mean(mc$eff[post, 1]) / mean(mc$Y.ct[post, 1])

cat("\n[Published / authors' saved object] ATT =", round(saved$est.avg[, "ATT.avg"], 3),
    "| SE =", round(saved$est.avg[, "S.E."], 3), "| lambda =", round(saved$lambda.cv, 3), "\n")
cat("[Our re-run, gsynth 1.0.9]           ATT =", round(mc$est.avg[, "ATT.avg"], 3),
    "| SE =", round(mc$est.avg[, "S.E."], 3), "| lambda =", round(mc$lambda.cv, 3),
    "| drop =", round(pct, 1), "%\n")

# -----------------------------------------------------------------------------
# 3. Placebo-in-space (Figure 2b): pretend each other force was "treated" in
#    July 2017, re-estimate, and see where Merseyside's effect ranks.
#    As in the authors' code, Merseyside stays in the pool as an untreated donor,
#    and West Yorkshire is skipped (only 2 pre-treatment months).
# -----------------------------------------------------------------------------
gaps <- list(data.frame(county = "merseyside", date = mc$time, gap = mc$eff[, 1]))
for (co in setdiff(unique(estdat$county_str), c("west_yorkshire", "merseyside"))) {
  d <- estdat
  d$treated <- as.integer(d$county_str == co & d$date >= TREAT_DATE)
  m <- suppressMessages(gsynth(hate_crimes_pc ~ treated, data = d,
              index = c("county", "date"), estimator = "mc",
              lambda = seq(0, 2, length.out = 50), se = FALSE,
              CV = TRUE, k = n_folds, force = "two-way", parallel = FALSE))
  gaps[[co]] <- data.frame(county = co, date = m$time, gap = m$eff[, 1])
}
gaps <- bind_rows(gaps)

avg_post <- gaps %>% filter(date >= TREAT_DATE) %>%
  group_by(county) %>% summarise(att = mean(gap, na.rm = TRUE), .groups = "drop") %>%  # na.rm: some forces stop reporting early
  arrange(att)
rank_m <- which(avg_post$county == "merseyside")
rank_abs <- which(order(-abs(avg_post$att)) == rank_m)
cat("Placebo-in-space: Merseyside ranks", rank_m, "(most negative) of", nrow(avg_post),
    "| one-sided p =", round(rank_m / nrow(avg_post), 3),
    "| rank by absolute size =", rank_abs, "-> two-sided p =", round(rank_abs / nrow(avg_post), 3), "\n")
write.csv(avg_post, "output/replication_placebo_atts.csv", row.names = FALSE)

# -----------------------------------------------------------------------------
# 4. Figures (replicating Figure 2 top and bottom panels)
# -----------------------------------------------------------------------------
fig2a <- data.frame(date = mc$time, Observed = mc$Y.tr[, 1], Imputed = mc$Y.ct[, 1]) %>%
  tidyr::pivot_longer(-date, names_to = "series", values_to = "rate")
p2a <- ggplot(fig2a, aes(date, rate, linetype = series)) +
  annotate("rect", xmin = TREAT_DATE, xmax = max(fig2a$date), ymin = -Inf, ymax = Inf, alpha = .12) +
  geom_line() +
  scale_linetype_manual(values = c(Observed = "solid", Imputed = "dashed")) +
  labs(x = NULL, y = "Annualized hate crimes\nper 1,000 residents", linetype = NULL) +
  theme(legend.position = "bottom")
ggsave("figures/rep_fig2a.pdf", p2a, width = 6.5, height = 3)
ggsave("figures/rep_fig2a.png", p2a, width = 6.5, height = 3, dpi = 200)

p2b <- ggplot(gaps, aes(date, gap, group = county)) +
  annotate("rect", xmin = TREAT_DATE, xmax = max(gaps$date), ymin = -Inf, ymax = Inf, alpha = .12) +
  geom_hline(yintercept = 0, linewidth = .3) +
  geom_line(data = filter(gaps, county != "merseyside"), colour = "grey70", linewidth = .4) +
  geom_line(data = filter(gaps, county == "merseyside"), colour = "black", linewidth = .9) +
  labs(x = NULL, y = "Observed minus imputed")
ggsave("figures/rep_fig2b.pdf", p2b, width = 6.5, height = 3)
ggsave("figures/rep_fig2b.png", p2b, width = 6.5, height = 3, dpi = 200)

saveRDS(list(mc = mc, gaps = gaps, avg_post = avg_post, pct = pct),
        "output/replication_results.rds")
cat("Done. Figures in figures/, numbers in output/.\n")
