# =============================================================================
# 03_extension.R
# Extension: re-estimate the Salah effect with the classic synthetic control
# method (Abadie, Diamond & Hainmueller 2010, 2015; R package Synth), then
# stress-test it.
#
#   A. Balanced panel: classic SC needs every unit observed every month, so we
#      keep the 19 forces with complete data Jan 2015 - Mar 2018
#      (Merseyside + 18 donors; 30 pre-treatment months, 9 post).
#   B. Separate "method" from "sample": run the authors' matrix completion on
#      that same balanced panel.
#   C. Classic SC: donor weights, fit, effect.
#   D. Placebo-in-space inference (post/pre RMSPE ratio, as in ADH 2010/2015),
#      plus the authors' statistic (average post gap) for comparability.
#   E. In-time placebo: pretend Salah arrived in July 2016.
#   F. Leave-one-out: drop each donor with positive weight in turn.
#   G. Specification checks: different predictor sets; donor pool without London.
#
# Run from code/ after 00_setup.R:   Rscript 03_extension.R
# =============================================================================

.libPaths(c(".rlib-gsynth-1.0.9", .libPaths()))   # same gsynth as the replication
suppressMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(Synth)
  library(gsynth)
})
theme_set(theme_bw(base_size = 11))
set.seed(167)

# -----------------------------------------------------------------------------
# A. Balanced panel
# -----------------------------------------------------------------------------
END <- as.Date("2018-03-01")
dat <- read.csv("data/original/merged_hate_crimes.csv", stringsAsFactors = FALSE)
dat$date <- as.Date(dat$date)
dat <- dat %>% filter(date <= END, !is.na(hate_crimes_pc))
n_months <- n_distinct(dat$date)
complete <- dat %>% count(county_str) %>% filter(n == n_months) %>% pull(county_str)

bal <- dat %>% filter(county_str %in% complete) %>% arrange(county_str, date)
bal$t  <- as.integer(factor(bal$date))           # 1..39
bal$id <- as.integer(factor(bal$county_str))
bal$treated <- as.integer(bal$county_str == "merseyside" & bal$date >= as.Date("2017-07-01"))

T0   <- max(bal$t[bal$date < as.Date("2017-07-01")])   # 30
TT   <- max(bal$t)                                      # 39
M_ID <- unique(bal$id[bal$county_str == "merseyside"])
ALL  <- sort(unique(bal$id))
name_of <- function(i) bal$county_str[match(i, bal$id)]

dropped <- setdiff(unique(read.csv("data/original/merged_hate_crimes.csv")$county_str), complete)
cat("Balanced panel:", length(complete), "forces (Merseyside +", length(complete) - 1, "donors),",
    T0, "pre +", TT - T0, "post months\nDropped (incomplete):", paste(dropped, collapse = ", "), "\n\n")

# -----------------------------------------------------------------------------
# B. Authors' method (matrix completion) on the SAME balanced panel
# -----------------------------------------------------------------------------
mc_bal <- suppressMessages(gsynth(hate_crimes_pc ~ treated, data = bal,
            index = c("county_str", "date"), estimator = "mc",
            lambda = seq(0, 2, length.out = 50), se = FALSE,
            CV = TRUE, k = T0, force = "two-way", seed = 167, parallel = FALSE))
mc_bal_att <- mean(mc_bal$eff[(T0 + 1):TT, 1])
mc_bal_pct <- 100 * mc_bal_att / mean(mc_bal$Y.ct[(T0 + 1):TT, 1])
cat(sprintf("[B] Matrix completion, balanced panel: ATT = %.3f (%.1f%%)\n\n", mc_bal_att, mc_bal_pct))

# -----------------------------------------------------------------------------
# Classic synthetic control helper
#   spec "quarterly": mean outcome in each pre-treatment quarter (10 predictors)
#   spec "monthly":   every pre-treatment month as its own predictor (30)
#   spec "yearly":    mean outcome in each pre-treatment half-year block (5)
# -----------------------------------------------------------------------------
run_sc <- function(treat, donors, t0, spec = "quarterly", data = bal) {
  step <- switch(spec, quarterly = 3, monthly = 1, yearly = 6)
  starts <- seq(1, t0, by = step)
  sp <- lapply(starts, function(s) list("hate_crimes_pc", s:min(s + step - 1, t0), "mean"))
  dp <- dataprep(foo = data, predictors = NULL, special.predictors = sp,
                 dependent = "hate_crimes_pc", unit.variable = "id", time.variable = "t",
                 unit.names.variable = "county_str",
                 treatment.identifier = treat, controls.identifier = donors,
                 time.predictors.prior = 1:t0, time.optimize.ssr = 1:t0, time.plot = 1:TT)
  invisible(capture.output(s <- synth(dp)))
  y1 <- as.numeric(dp$Y1plot); y0 <- as.numeric(dp$Y0plot %*% s$solution.w)
  gap <- y1 - y0
  post <- (t0 + 1):TT
  list(w = setNames(as.numeric(s$solution.w), name_of(donors)),
       y1 = y1, y0 = y0, gap = gap,
       rmspe_pre = sqrt(mean(gap[1:t0]^2)), rmspe_post = sqrt(mean(gap[post]^2)),
       att = mean(gap[post]), pct = 100 * mean(gap[post]) / mean(y0[post]))
}

# -----------------------------------------------------------------------------
# C. Main classic SC estimate
# -----------------------------------------------------------------------------
sc <- run_sc(M_ID, setdiff(ALL, M_ID), T0)
w_tab <- data.frame(force = names(sc$w), weight = round(sc$w, 3)) %>%
  filter(weight >= 0.01) %>% arrange(-weight)
cat("[C] Classic SC donor weights (>= 1%):\n"); print(w_tab, row.names = FALSE)
pre_mean <- mean(sc$y1[1:T0])
cat(sprintf("Pre-period RMSPE = %.3f (%.0f%% of Merseyside's pre mean %.2f)\nATT = %.3f (%.1f%%)\n\n",
            sc$rmspe_pre, 100 * sc$rmspe_pre / pre_mean, pre_mean, sc$att, sc$pct))
write.csv(w_tab, "output/ext_weights.csv", row.names = FALSE)

# predictor balance: Merseyside vs synthetic vs donor average, by pre-period quarter
bal_tab <- data.frame(quarter = 1:10,
  merseyside = sapply(1:10, function(q) mean(sc$y1[(3*q-2):(3*q)])),
  synthetic  = sapply(1:10, function(q) mean(sc$y0[(3*q-2):(3*q)])),
  donor_avg  = sapply(1:10, function(q) mean(bal$hate_crimes_pc[bal$id != M_ID & bal$t %in% (3*q-2):(3*q)])))
write.csv(round(bal_tab, 3), "output/ext_predictor_balance.csv", row.names = FALSE)

# -----------------------------------------------------------------------------
# D. Placebo-in-space: every force takes a turn as the "treated" unit
# -----------------------------------------------------------------------------
placebo <- lapply(ALL, function(i) {
  r <- if (i == M_ID) sc else run_sc(i, setdiff(ALL, c(i, M_ID)), T0)  # real treated unit never a donor
  data.frame(county = name_of(i), t = 1:TT, gap = r$gap,
             rmspe_pre = r$rmspe_pre, ratio = r$rmspe_post / r$rmspe_pre, att = r$att)
})
placebo <- bind_rows(placebo)
summ <- placebo %>% distinct(county, rmspe_pre, ratio, att)
n <- nrow(summ)
p_ratio <- mean(summ$ratio >= summ$ratio[summ$county == "merseyside"])
p_att   <- mean(summ$att   <= summ$att[summ$county == "merseyside"])
good    <- summ %>% filter(rmspe_pre <= 2 * summ$rmspe_pre[summ$county == "merseyside"])
p_att_good <- mean(good$att <= good$att[good$county == "merseyside"])
cat(sprintf("[D] Placebo-in-space (%d units):\n  RMSPE-ratio rank: %d -> p = %.3f\n  Average-gap rank (authors' statistic): %d -> one-sided p = %.3f\n  Same, only placebos with pre-RMSPE <= 2x Merseyside (%d units): p = %.3f\n\n",
            n, rank(-summ$ratio)[summ$county == "merseyside"], p_ratio,
            rank(summ$att)[summ$county == "merseyside"], p_att, nrow(good), p_att_good))
write.csv(summ %>% arrange(att), "output/ext_placebo_summary.csv", row.names = FALSE)

# -----------------------------------------------------------------------------
# E. In-time placebo: fake treatment July 2016 (data through June 2017 only)
# -----------------------------------------------------------------------------
FAKE <- max(bal$t[bal$date < as.Date("2016-07-01")])   # 18
it <- run_sc(M_ID, setdiff(ALL, M_ID), FAKE, data = bal)
fake_gap <- mean(it$gap[(FAKE + 1):T0])                # Jul 2016 - Jun 2017, before Salah
cat(sprintf("[E] In-time placebo (fake Jul 2016): mean gap Jul16-Jun17 = %.3f (real effect %.3f)\n\n",
            fake_gap, sc$att))

# -----------------------------------------------------------------------------
# F. Leave-one-out over donors with positive weight
# -----------------------------------------------------------------------------
loo_ids <- ALL[name_of(ALL) %in% w_tab$force]
loo <- lapply(loo_ids, function(d) {
  r <- run_sc(M_ID, setdiff(ALL, c(M_ID, d)), T0)
  data.frame(dropped = name_of(d), att = r$att, pct = r$pct, rmspe_pre = r$rmspe_pre,
             gap = I(list(r$gap)))
})
loo <- bind_rows(loo)
cat("[F] Leave-one-out:\n"); print(loo %>% select(-gap) %>% mutate(across(where(is.numeric), ~ round(.x, 3))), row.names = FALSE)
cat("\n")

# -----------------------------------------------------------------------------
# G. Specification checks
# -----------------------------------------------------------------------------
# Data-quality flags (see memo): Thames Valley's monthly "count" never exceeds the
# number of days in the month and moves with month length (cor = 0.78), so it is
# probably not a crime count; Cleveland, Dorset, Hertfordshire report ~1-5 hate
# crimes a month, implausibly low for forces of their size (different definition?).
ids_of <- function(nm) unique(bal$id[bal$county_str %in% nm])
LON     <- ids_of("london")
SUSPECT <- ids_of(c("thames-valley", "cleveland", "dorset", "hertfordshire"))

# placebo-in-space p-value (average post gap, one-sided) for a given donor pool
placebo_p <- function(pool, spec = "quarterly") {
  units <- c(M_ID, pool)
  atts <- sapply(units, function(i) {
    donors <- setdiff(units, c(i, if (i != M_ID) M_ID))
    run_sc(i, donors, T0, spec)$att })
  mean(atts <= atts[1])
}
pool_all <- setdiff(ALL, M_ID)
spec_defs <- list(
  "Quarterly means (main)"            = list(pool = pool_all,                               spec = "quarterly"),
  "Every month as predictor"          = list(pool = pool_all,                               spec = "monthly"),
  "Half-year means"                   = list(pool = pool_all,                               spec = "yearly"),
  "London excluded"                   = list(pool = setdiff(pool_all, LON),                 spec = "quarterly"),
  "Suspect series excluded"           = list(pool = setdiff(pool_all, SUSPECT),             spec = "quarterly"),
  "Suspect series + London excluded"  = list(pool = setdiff(pool_all, c(SUSPECT, LON)),     spec = "quarterly")
)
spec_tab <- bind_rows(lapply(names(spec_defs), function(k) {
  def <- spec_defs[[k]]
  r <- run_sc(M_ID, def$pool, T0, def$spec)
  w <- sort(r$w, decreasing = TRUE)
  data.frame(specification = k, donors = length(def$pool), att = r$att, pct = r$pct,
             rmspe_pre = r$rmspe_pre, placebo_p = placebo_p(def$pool, def$spec),
             top_donors = paste(sprintf("%s %.2f", names(w)[w >= .05], w[w >= .05]), collapse = "; "))
}))
cat("[G] Specifications:\n"); print(spec_tab %>% mutate(across(where(is.numeric), ~ round(.x, 3))), row.names = FALSE)

# headline comparison table for the memo
headline <- data.frame(
  estimate = c("Published (matrix completion, 24 forces)",
               "Matrix completion, balanced 19-force panel",
               "Classic SC, balanced 19-force panel"),
  att = c(-0.275, mc_bal_att, sc$att),
  pct = c(-16.2, mc_bal_pct, sc$pct))
write.csv(headline %>% mutate(across(where(is.numeric), ~ round(.x, 3))), "output/ext_headline.csv", row.names = FALSE)
write.csv(spec_tab, "output/ext_specs.csv", row.names = FALSE)

# -----------------------------------------------------------------------------
# Figures
# -----------------------------------------------------------------------------
dates <- sort(unique(bal$date)); TD <- as.Date("2017-07-01")
shade <- annotate("rect", xmin = TD, xmax = max(dates), ymin = -Inf, ymax = Inf, alpha = .12)

# Ext 1: Merseyside vs classic synthetic Merseyside
f1 <- data.frame(date = dates, Merseyside = sc$y1, `Synthetic Merseyside` = sc$y0, check.names = FALSE) %>%
  pivot_longer(-date, names_to = "series", values_to = "rate")
p1 <- ggplot(f1, aes(date, rate, linetype = series)) + shade + geom_line() +
  scale_linetype_manual(values = c("Merseyside" = "solid", "Synthetic Merseyside" = "dashed")) +
  labs(x = NULL, y = "Annualized hate crimes\nper 1,000 residents", linetype = NULL) +
  theme(legend.position = "bottom")
ggsave("figures/ext_fig1_classic_sc.pdf", p1, width = 6.5, height = 3)
ggsave("figures/ext_fig1_classic_sc.png", p1, width = 6.5, height = 3, dpi = 200)

# Ext 2: placebo gaps
placebo$date <- dates[placebo$t]
p2 <- ggplot(placebo, aes(date, gap, group = county)) + shade +
  geom_hline(yintercept = 0, linewidth = .3) +
  geom_line(data = filter(placebo, county != "merseyside"), colour = "grey70", linewidth = .4) +
  geom_line(data = filter(placebo, county == "merseyside"), colour = "black", linewidth = .9) +
  labs(x = NULL, y = "Actual minus synthetic")
ggsave("figures/ext_fig2_placebos.pdf", p2, width = 6.5, height = 3)
ggsave("figures/ext_fig2_placebos.png", p2, width = 6.5, height = 3, dpi = 200)

# Ext 3: leave-one-out gaps + in-time placebo (two small panels)
lo <- bind_rows(lapply(seq_len(nrow(loo)), function(k)
  data.frame(date = dates, gap = loo$gap[[k]], run = paste("drop", loo$dropped[k]))))
p3 <- ggplot() + shade + geom_hline(yintercept = 0, linewidth = .3) +
  geom_line(data = lo, aes(date, gap, group = run), colour = "grey60", linewidth = .4) +
  geom_line(aes(dates, sc$gap), colour = "black", linewidth = .9) +
  labs(x = NULL, y = "Actual minus synthetic")
ggsave("figures/ext_fig3_loo.pdf", p3, width = 6.5, height = 3)
ggsave("figures/ext_fig3_loo.png", p3, width = 6.5, height = 3, dpi = 200)

saveRDS(list(sc = sc, mc_bal = mc_bal, placebo = placebo, summ = summ, it = it,
             loo = loo, spec_tab = spec_tab, headline = headline, bal_tab = bal_tab),
        "output/extension_results.rds")
cat("\nDone.\n")
