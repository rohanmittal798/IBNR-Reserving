# =============================================================================
# 03_bornhuetter_ferguson.R
# Purpose: Implement the Bornhuetter-Ferguson (BF) method from scratch.
#
# The BF method is a credibility blend between:
#   1. A priori expected losses (our "prior belief" about ultimate losses)
#   2. Actual reported losses (what we observe in the triangle)
#
# Why BF over Chain-Ladder?
#   For young accident years, the Chain-Ladder is heavily influenced by
#   early loss emergence, which can be volatile (one large claim distorts
#   everything). BF tempers this by anchoring each estimate to a prior.
#
# The BF IBNR formula:
#   IBNR_BF[i] = Expected_Ultimate[i] × (1 - %Reported[i])
#
# In other words: of the total expected ultimate loss, the fraction that
# hasn't been reported yet is the reserve.
#
# Reference: Bornhuetter, R.L. and Ferguson, R.E. (1972). The actuary and
#   IBNR. Proceedings of the Casualty Actuarial Society, 59, 181-195.
# =============================================================================

source("R/helpers.R")

cat("============================================================\n")
cat(" STEP 3: Bornhuetter-Ferguson Method\n")
cat("============================================================\n\n")

# ---------------------------------------------------------------------------
# PART A: Derive % Reported at Each Development Stage
#
# Using the Chain-Ladder development factors from script 02, we calculate
# what fraction of ultimate losses is expected to be reported (paid) by
# the end of each development period.
#
# We compute cumulative development factors (CDFs) from each period to ultimate,
# then take the reciprocal to get % reported.
# ---------------------------------------------------------------------------

print_section_header("Part A: % Reported at Each Development Stage")

# Use the helper function defined in helpers.R
pct_reported <- percent_reported(cl_results$dev_factors)

# The CDF from period k to ultimate is just 1 / pct_reported[k]
cdf_to_ult <- 1 / pct_reported

cat("Cumulative Development Factors (CDFs) and % Reported:\n\n")
cat(sprintf("  %-10s  %10s  %12s\n", "Dev Period", "CDF to Ult", "% Reported"))
cat(strrep("-", 38), "\n")

for (k in 1:length(pct_reported)) {
  cat(sprintf("  %-10d  %10.4f  %11.2f%%\n",
              k,
              cdf_to_ult[k],
              pct_reported[k] * 100))
}

cat("\nInterpretation: At development period 1, only",
    sprintf("%.1f%%", pct_reported[1] * 100),
    "of losses are reported.\n")
cat("  By period", length(pct_reported), ", 100.00% are reported (fully developed).\n\n")

# ---------------------------------------------------------------------------
# PART B: Determine Prior Expected Ultimate Losses
#
# We need a prior estimate of what the ultimate loss should be for each
# accident year BEFORE looking at the current emergence.
#
# Standard simplification for an undergrad project:
#   Use the actual fully-developed ultimate from the completed accident years
#   (the Chain-Ladder ultimates for accident years 1 through some cutoff)
#   to estimate a "typical" ultimate. Then apply that same expectation to
#   all undeveloped years.
#
# Specifically: AY1 is fully developed (all 10 periods known), so its CL
# ultimate IS its actual ultimate. We average over the fully-developed rows
# and use that as our prior expected ultimate for all years.
#
# A more sophisticated approach would use premiums or exposure data to
# set a loss ratio, but this clean average is standard in textbooks when
# no external data is available.
# ---------------------------------------------------------------------------

print_section_header("Part B: Prior Expected Ultimate Losses")

# Identify which accident years are fully developed (no NAs in their row)
fully_developed <- apply(cumulative_triangle, 1, function(row) all(!is.na(row)))
fully_developed_indices <- which(fully_developed)

cat("Fully developed accident years (all 10 periods known):\n")
cat(" ", paste(rownames(cumulative_triangle)[fully_developed_indices],
               collapse = ", "), "\n\n")

# Use the known ultimates (last column) of fully-developed years as data
actual_ultimates <- cumulative_triangle[fully_developed_indices, n_periods]

cat("Actual ultimate losses for fully developed years:\n")
for (i in fully_developed_indices) {
  cat(sprintf("  %s: $%s thousand\n",
              rownames(cumulative_triangle)[i],
              format_currency(cumulative_triangle[i, n_periods])))
}

# Prior expected ultimate = simple average of known ultimates
prior_ultimate_mean <- mean(actual_ultimates)

cat(sprintf("\nPrior expected ultimate (average of known ultimates): $%s thousand\n",
            format_currency(prior_ultimate_mean)))
cat("This is applied as the a priori expected ultimate for ALL accident years.\n\n")

# Use the same prior for each accident year
# (In practice, you'd scale by premium or exposure; this is the textbook default)
prior_expected_ultimate <- rep(prior_ultimate_mean, n_years)
names(prior_expected_ultimate) <- rownames(cumulative_triangle)

# ---------------------------------------------------------------------------
# PART C: Compute BF Ultimate and IBNR
#
# For each accident year i that has developed to period k_i:
#
#   IBNR_BF[i] = prior_expected_ultimate[i] × (1 - pct_reported[k_i])
#
#   BF Ultimate[i] = latest_paid[i] + IBNR_BF[i]
#
# The intuition: the reserve equals the portion of expected ultimate that
# hasn't shown up yet. If 70% is already reported, we expect the remaining
# 30% of the prior ultimate to emerge.
# ---------------------------------------------------------------------------

print_section_header("Part C: BF Ultimate and IBNR Reserves")

# Find the current development period for each accident year
current_dev_period <- apply(cumulative_triangle, 1, function(row) sum(!is.na(row)))

bf_ibnr     <- numeric(n_years)
bf_ultimate <- numeric(n_years)

for (i in 1:n_years) {
  k_i <- current_dev_period[i]

  # Unreported fraction at current development stage
  unreported_fraction <- 1 - pct_reported[k_i]

  # BF reserve = expected ultimate × unreported fraction
  bf_ibnr[i] <- prior_expected_ultimate[i] * unreported_fraction

  # BF ultimate = what we've paid + what we expect still to come
  bf_ultimate[i] <- latest_diagonal[i] + bf_ibnr[i]
}

names(bf_ibnr)     <- rownames(cumulative_triangle)
names(bf_ultimate) <- rownames(cumulative_triangle)

cat(sprintf("%-8s  %6s  %10s  %12s  %12s\n",
            "Acc.Year", "Dev", "% Rptd", "BF Ultimate", "BF IBNR"))
cat(strrep("-", 56), "\n")

for (i in 1:n_years) {
  k_i <- current_dev_period[i]
  cat(sprintf("%-8s  %6d  %9.2f%%  %12s  %12s\n",
              rownames(cumulative_triangle)[i],
              k_i,
              pct_reported[k_i] * 100,
              format_currency(bf_ultimate[i]),
              format_currency(bf_ibnr[i])))
}

cat(strrep("-", 56), "\n")
cat(sprintf("%-8s  %6s  %10s  %12s  %12s\n",
            "TOTAL", "", "",
            format_currency(sum(bf_ultimate)),
            format_currency(sum(bf_ibnr))))

cat(sprintf("\nTotal BF IBNR Reserve: $%s thousand\n\n",
            format_currency(sum(bf_ibnr))))

# ---------------------------------------------------------------------------
# Save results for comparison script
# ---------------------------------------------------------------------------
bf_results <- list(
  pct_reported           = pct_reported,
  prior_expected_ultimate = prior_expected_ultimate,
  ultimate               = bf_ultimate,
  ibnr                   = bf_ibnr,
  total_ibnr             = sum(bf_ibnr)
)

cat("Bornhuetter-Ferguson results saved.\n\n")
