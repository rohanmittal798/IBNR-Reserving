# =============================================================================
# 01_load_data.R
# Purpose: Load and display the RAA cumulative loss development triangle.
#
# The RAA (Reinsurance Association of America) triangle is a well-known
# benchmark dataset from Mack (1993). It contains 10 accident years and
# 10 development periods. Each cell represents CUMULATIVE paid losses
# (in thousands of dollars) through that development period.
#
# Rows   = accident (origin) years
# Columns = development periods (age of the accident year in years)
# NA     = data not yet available (future payments)
# =============================================================================

cat("============================================================\n")
cat(" STEP 1: Loading RAA Loss Development Triangle\n")
cat("============================================================\n\n")

# ---------------------------------------------------------------------------
# Hardcode the RAA triangle directly. This is the same data saved in
# data/triangle.csv — we hardcode it here so the script is self-contained
# and doesn't depend on a working directory.
# ---------------------------------------------------------------------------

raw_data <- c(
  # AY1 (fully developed — all 10 periods known)
  5012, 8269, 10907, 11805, 13539, 16181, 18009, 18608, 18662, 18834,
  # AY2 (9 of 10 periods known)
  106,  4285,  5396, 10666, 13782, 15599, 15496, 16169, 16704,    NA,
  # AY3 (8 of 10 periods known)
  3410, 8992, 13873, 16141, 18735, 22214, 22863, 23466,    NA,    NA,
  # AY4
  5655, 11555, 15766, 21266, 23425, 26083, 27067,    NA,    NA,    NA,
  # AY5
  1092,  9565, 15836, 22169, 25955, 26180,    NA,    NA,    NA,    NA,
  # AY6
  1513,  6445, 11702, 12935, 15852,    NA,    NA,    NA,    NA,    NA,
  # AY7
   557,  4020, 10946, 12314,    NA,    NA,    NA,    NA,    NA,    NA,
  # AY8
  1351,  6947, 13112,    NA,    NA,    NA,    NA,    NA,    NA,    NA,
  # AY9
  3133,  5395,    NA,    NA,    NA,    NA,    NA,    NA,    NA,    NA,
  # AY10 (only first development period known)
  2063,    NA,    NA,    NA,    NA,    NA,    NA,    NA,    NA,    NA
)

# Build a 10x10 matrix from the raw vector (filled row by row)
n_years <- 10
n_periods <- 10

cumulative_triangle <- matrix(
  data = raw_data,
  nrow = n_years,
  ncol = n_periods,
  byrow = TRUE
)

# Give meaningful row and column names for readability
rownames(cumulative_triangle) <- paste0("AY", 1982 + 0:(n_years - 1))
colnames(cumulative_triangle) <- paste0("Dev", 1:n_periods)

# ---------------------------------------------------------------------------
# Also write to CSV so the data/ folder is populated
# ---------------------------------------------------------------------------
triangle_df <- as.data.frame(cumulative_triangle)
colnames(triangle_df) <- paste0("dev_", 1:n_periods)
write.csv(triangle_df,
          file = "data/triangle.csv",
          row.names = TRUE,
          na = "")

cat("RAA Cumulative Loss Development Triangle (in $000s)\n")
cat("Rows = Accident Years, Columns = Development Periods\n\n")
print(cumulative_triangle, na.print = ".")
cat("\nNote: '.' indicates future (unknown) values — the lower-right triangle.\n")
cat("      These are the values we will estimate using each reserving method.\n\n")

# ---------------------------------------------------------------------------
# Extract the latest known diagonal (most recent cumulative paid per AY)
# This is what has actually been paid as of the valuation date.
# ---------------------------------------------------------------------------
latest_diagonal <- numeric(n_years)
for (i in 1:n_years) {
  # Find the last non-NA entry in row i
  known_cols <- which(!is.na(cumulative_triangle[i, ]))
  latest_diagonal[i] <- cumulative_triangle[i, max(known_cols)]
}

names(latest_diagonal) <- rownames(cumulative_triangle)

cat("Latest Diagonal (most recent cumulative paid per accident year):\n")
for (i in 1:n_years) {
  dev_reached <- sum(!is.na(cumulative_triangle[i, ]))
  cat(sprintf("  %s: $%8.0f  (at dev period %d)\n",
              names(latest_diagonal)[i],
              latest_diagonal[i],
              dev_reached))
}

cat("\nData loaded successfully.\n\n")
