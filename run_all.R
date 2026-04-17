# =============================================================================
# run_all.R
# Purpose: Master script — sources all project scripts in order.
#
# Usage (from the project root directory):
#   Rscript run_all.R
#
# Expected output:
#   - Console output showing intermediate results for each method
#   - output/comparison_table.csv
#   - output/reserve_comparison.png
#   - output/bayesian_intervals.png
#   - output/ultimate_comparison.png
# =============================================================================

# Make sure we are working from the project root directory.
# If this script is run from elsewhere, set the working directory explicitly.
# (When running via Rscript run_all.R, the shell's CWD is used automatically.)

cat("\n")
cat("################################################################\n")
cat("##  IBNR Reserving Comparison: Chain-Ladder vs BF vs Bayesian ##\n")
cat("##  RAA Triangle — Mack (1993)                                ##\n")
cat("################################################################\n\n")

source("R/01_load_data.R")
source("R/02_chain_ladder.R")
source("R/03_bornhuetter_ferguson.R")
source("R/04_bayesian_model.R")
source("R/05_comparison.R")

cat("All scripts completed successfully.\n")
cat("Check the output/ directory for plots and the comparison table.\n\n")
