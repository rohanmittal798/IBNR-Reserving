# =============================================================================
# helpers.R
# Purpose: Small utility functions used across multiple scripts.
#
# Keeping these here avoids copy-pasting the same logic into each file and
# makes each method script easier to read.
# =============================================================================

# ---------------------------------------------------------------------------
# percent_reported()
# Given a vector of age-to-age development factors (from dev 1 to ultimate),
# compute what fraction of ultimate losses is expected to be reported at
# each development stage.
#
# How this works:
#   - The cumulative development factor (CDF) at stage k tells us how many
#     times larger the ultimate is compared to what's paid at stage k.
#   - So % reported at stage k = 1 / CDF_k.
#
# Arguments:
#   dev_factors  : numeric vector of length (n_periods - 1), each element is
#                  the factor from period j to period j+1
#
# Returns:
#   A numeric vector of length n_periods where element k is the expected
#   fraction of ultimate losses reported by the END of development period k.
# ---------------------------------------------------------------------------
percent_reported <- function(dev_factors) {
  n <- length(dev_factors) + 1  # number of development periods

  # Start from the tail: at the last development period, 100% is reported.
  # Work backwards multiplying the age-to-age factors to get CDFs.
  cdf <- numeric(n)
  cdf[n] <- 1.0  # ultimate = fully developed = 100% reported

  # CDF at period k = CDF at period k+1 * factor from k to k+1
  for (k in (n - 1):1) {
    cdf[k] <- cdf[k + 1] * dev_factors[k]
  }

  # % reported = reciprocal of the cumulative development factor
  pct_reported <- 1.0 / cdf

  return(pct_reported)
}


# ---------------------------------------------------------------------------
# format_currency()
# Format a number as a dollar amount in thousands with commas.
# Used for clean console output.
# ---------------------------------------------------------------------------
format_currency <- function(x, digits = 0) {
  formatC(round(x, digits), format = "f", digits = digits, big.mark = ",")
}


# ---------------------------------------------------------------------------
# print_section_header()
# Print a formatted section header to the console.
# ---------------------------------------------------------------------------
print_section_header <- function(title) {
  cat("\n")
  cat(strrep("-", 60), "\n")
  cat(" ", title, "\n")
  cat(strrep("-", 60), "\n\n")
}
