# =============================================================================
# 02_chain_ladder.R
# Purpose: Implement the Chain-Ladder (CL) method from scratch.
#
# The Chain-Ladder method is the most widely used loss reserving technique.
# The core idea is simple: look at how losses have developed historically
# (how much they grow from one period to the next), then apply those same
# growth patterns to project incomplete accident years to their ultimate value.
#
# Reference: Mack, T. (1993). Distribution-free calculation of the standard
#   error of chain ladder reserve estimates. ASTIN Bulletin, 23(2), 213-225.
# =============================================================================

source("R/helpers.R")

cat("============================================================\n")
cat(" STEP 2: Chain-Ladder Method\n")
cat("============================================================\n\n")

# ---------------------------------------------------------------------------
# PART A: Calculate Age-to-Age Development Factors
#
# For each pair of adjacent development periods (j, j+1), we compute the
# weighted average factor:
#
#   f_j = sum of all known C[i, j+1] / sum of all known C[i, j]
#
# where C[i,j] is the cumulative loss for accident year i at dev period j.
#
# We use weighted averages (sum/sum) rather than simple averages because
# this gives more weight to larger accident years, which is actuarially
# standard. It also ensures that the factors are consistent with the total
# dollar amounts.
#
# We can only use row i in computing factor f_j if BOTH C[i,j] AND C[i,j+1]
# are known (i.e., neither is NA).
# ---------------------------------------------------------------------------

print_section_header("Part A: Age-to-Age Development Factors")

n_years   <- nrow(cumulative_triangle)
n_periods <- ncol(cumulative_triangle)

dev_factors <- numeric(n_periods - 1)

for (j in 1:(n_periods - 1)) {
  # Find rows where both period j and j+1 are known
  both_known <- !is.na(cumulative_triangle[, j]) &
                !is.na(cumulative_triangle[, j + 1])

  # Weighted average: total of next period / total of current period
  numerator   <- sum(cumulative_triangle[both_known, j + 1])
  denominator <- sum(cumulative_triangle[both_known, j])

  dev_factors[j] <- numerator / denominator
}

names(dev_factors) <- paste0("f", 1:(n_periods - 1))

cat("Age-to-Age Development Factors (weighted averages):\n\n")
cat("  Factor  | Value\n")
cat("  --------|--------\n")
for (j in 1:(n_periods - 1)) {
  cat(sprintf("  f%-6d | %.4f  (losses grow by %.1f%% from period %d to %d)\n",
              j, dev_factors[j],
              (dev_factors[j] - 1) * 100,
              j, j + 1))
}

cat("\nNote: Factors > 1 mean losses are still developing (claims being paid).\n")
cat("      A factor close to 1.000 means development is nearly complete.\n\n")

# ---------------------------------------------------------------------------
# PART B: Project the Triangle to Ultimate
#
# For each accident year i, find the last known development period k_i.
# Then multiply the latest cumulative value by all remaining factors:
#   C[i, ultimate] = C[i, k_i] * f_{k_i} * f_{k_i+1} * ... * f_{n-1}
#
# We also fill in the entire lower-right of the projected triangle for
# completeness (useful for understanding the projection path).
# ---------------------------------------------------------------------------

print_section_header("Part B: Projected Triangle (filling in lower-right)")

# Start with a copy of the triangle; we will fill in the NA cells
projected_triangle <- cumulative_triangle

for (i in 1:n_years) {
  # Find where the known data ends for this accident year
  known_cols    <- which(!is.na(cumulative_triangle[i, ]))
  last_known_col <- max(known_cols)

  # Project forward period by period.
  # Guard: if last_known_col == n_periods the year is fully developed — skip.
  if (last_known_col < n_periods) {
    for (j in last_known_col:(n_periods - 1)) {
      projected_triangle[i, j + 1] <- projected_triangle[i, j] * dev_factors[j]
    }
  }
}

cat("Projected Cumulative Triangle (in $000s):\n")
cat("(Italics in printout = projected values; actuals shown as-is)\n\n")
print(round(projected_triangle), quote = FALSE)

# ---------------------------------------------------------------------------
# PART C: Calculate Ultimate Losses and IBNR Reserves
#
# Ultimate loss for accident year i = rightmost column of projected triangle
#   (this is the final projected cumulative paid amount)
#
# IBNR reserve = Ultimate - Latest known cumulative paid
#   (this is the amount we expect to be PAID IN THE FUTURE)
# ---------------------------------------------------------------------------

print_section_header("Part C: Ultimate Losses and IBNR Reserves")

cl_ultimate <- projected_triangle[, n_periods]
cl_ibnr     <- cl_ultimate - latest_diagonal

cat(sprintf("%-8s  %12s  %12s  %12s\n",
            "Acc.Year", "Latest Paid", "CL Ultimate", "CL IBNR"))
cat(strrep("-", 52), "\n")

for (i in 1:n_years) {
  cat(sprintf("%-8s  %12s  %12s  %12s\n",
              rownames(cumulative_triangle)[i],
              format_currency(latest_diagonal[i]),
              format_currency(cl_ultimate[i]),
              format_currency(cl_ibnr[i])))
}

cat(strrep("-", 52), "\n")
cat(sprintf("%-8s  %12s  %12s  %12s\n",
            "TOTAL",
            format_currency(sum(latest_diagonal)),
            format_currency(sum(cl_ultimate)),
            format_currency(sum(cl_ibnr))))

cat(sprintf("\nTotal Chain-Ladder IBNR Reserve: $%s thousand\n\n",
            format_currency(sum(cl_ibnr))))

# ---------------------------------------------------------------------------
# Save results in a named list for use in 05_comparison.R
# ---------------------------------------------------------------------------
cl_results <- list(
  dev_factors        = dev_factors,
  projected_triangle = projected_triangle,
  ultimate           = cl_ultimate,
  ibnr               = cl_ibnr,
  total_ibnr         = sum(cl_ibnr)
)

cat("Chain-Ladder results saved.\n\n")
