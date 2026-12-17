# Replication and extension: Alrababa'h, Marble, Mousa & Siegel (2021, APSR)

"Can Exposure to Celebrities Reduce Prejudice? The Effect of Mohamed Salah on Islamophobic Behaviors and Attitudes."
Original data and code: https://doi.org/10.7910/DVN/2JKWNS. The data are not included here: the Dataverse terms ask that they be downloaded from Dataverse, so `00_setup.R` fetches the two files it needs into `data/original/`.

| Script | What it does |
|---|---|
| `00_setup.R` | Installs packages, plus gsynth 1.0.9 (2018) into a private library `.rlib-gsynth-1.0.9/` |
| `01_replication.R` | Replicates Figure 2 (matrix completion, placebo-in-space test) with gsynth 1.0.9: ATT −0.275, 16.2%, p = 0.042 |
| `02_version_check.R` | Same model with current gsynth: penalty chosen as 0, ATT −0.296 (equal to two-way fixed effects imputation) |
| `03_extension.R` | Classic synthetic control (Synth) on the balanced 19-force panel: weights, placebo inference, in-time placebo, leave-one-out, specification checks |
| `04_memo_figures.R` | Draws the two figures used in the memo from the saved results |

Run in order from this folder: `Rscript 00_setup.R && Rscript 01_replication.R && Rscript 02_version_check.R && Rscript 03_extension.R && Rscript 04_memo_figures.R`.
Outputs go to `figures/` and `output/` (logs: `output/01_log.txt`, `output/03_log.txt`). Tested on R 4.6.1, macOS.
