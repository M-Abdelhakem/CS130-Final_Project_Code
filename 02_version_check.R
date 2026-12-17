# =============================================================================
# 02_version_check.R
# Re-runs the authors' exact model with the CURRENT gsynth from CRAN, to show
# how the published number depends on the software version.
#
# Finding: newer gsynth (>= 1.2) rescaled the penalty grid, and leave-one-out
# cross-validation now selects lambda = 0. With no penalty the model fits
# Merseyside's pre-period perfectly, and its post-period forecast collapses to a
# plain two-way fixed effects imputation (unit + month effects). Estimate moves
# from -0.275 (published) to -0.296; the conclusion does not change.
#
# Run from code/:  Rscript 02_version_check.R   (uses your normal library)
# =============================================================================
suppressMessages({ library(dplyr); library(gsynth) })

dat <- read.csv("data/original/merged_hate_crimes.csv", stringsAsFactors = FALSE)
dat$date <- as.Date(dat$date)
estdat <- dat %>%
  filter(date <= as.Date("2018-04-01"), county_str != "cheshire", !is.na(hate_crimes_pc))

m <- suppressMessages(gsynth(hate_crimes_pc ~ treated, data = estdat,
            index = c("county", "date"), estimator = "mc",
            lambda = seq(0, 2, length.out = 50), se = FALSE,
            CV = TRUE, k = 30, force = "two-way", seed = 167, parallel = FALSE))

# plain two-way fixed effects imputation: fit on untreated cells, predict Merseyside post
fit  <- lm(hate_crimes_pc ~ factor(county_str) + factor(date), data = filter(estdat, treated == 0))
post <- filter(estdat, treated == 1)
twfe <- mean(post$hate_crimes_pc - predict(fit, newdata = post))

j <- m$tr   # column of the treated unit in gsynth >= 1.2 output
out <- data.frame(
  version            = as.character(packageVersion("gsynth")),
  lambda_chosen      = m$lambda.cv,
  att                = round(m$att.avg, 3),
  twfe_att           = round(twfe, 3),
  max_abs_pre_gap    = round(max(abs(m$eff[1:30, j])), 4)   # 0 = perfect pre-period fit
)
print(out, row.names = FALSE)
write.csv(out, "output/version_check.csv", row.names = FALSE)
