# =============================================================================
# 00_setup.R  (run once)
# Installs the CRAN packages used here, plus gsynth 1.0.9 (Aug 2018), the
# version that reproduces the published estimate exactly, into a private
# library (.rlib-gsynth-1.0.9/) so it does not replace your current gsynth.
#
# Why: newer gsynth (>= 1.2) rescaled the matrix-completion penalty, and its
# cross-validation now picks lambda = 0 for these data (ATT -0.296 instead of
# the published -0.275). See 02_version_check.R.
#
# macOS note: building 1.0.9 from source needs a Fortran runtime. If the build
# fails with "library 'emutls_w' not found", the FLIBS= override below fixes it.
# =============================================================================
options(repos = "https://cloud.r-project.org")
pkgs <- c("dplyr", "tidyr", "ggplot2", "gsynth", "Synth", "lfe")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

lib_old <- ".rlib-gsynth-1.0.9"
dir.create(lib_old, showWarnings = FALSE)
if (!dir.exists(file.path(lib_old, "gsynth"))) {
  tarball <- file.path(tempdir(), "gsynth_1.0.9.tar.gz")
  download.file("https://cran.r-project.org/src/contrib/Archive/gsynth/gsynth_1.0.9.tar.gz", tarball)
  mv <- file.path(tempdir(), "Makevars"); writeLines(c("FLIBS=", "CXX_STD=CXX17"), mv)
  Sys.setenv(R_MAKEVARS_USER = mv)
  install.packages(tarball, repos = NULL, type = "source", lib = lib_old)
}
# Original data: the Dataverse terms of use say the files must be downloaded from
# Harvard Dataverse itself (not redistributed), so we fetch them here.
# Source: https://doi.org/10.7910/DVN/2JKWNS
dir.create("data/original", recursive = TRUE, showWarnings = FALSE)
files <- c("merged_hate_crimes.csv"                     = "https://dataverse.harvard.edu/api/access/datafile/4564481?format=original",
           "matrix_completion_normalized_outcomes.rds" = "https://dataverse.harvard.edu/api/access/datafile/4564521")
for (f in names(files)) {
  dest <- file.path("data/original", f)
  if (!file.exists(dest)) download.file(files[[f]], dest, mode = "wb")
}
cat("Setup done.\n")
