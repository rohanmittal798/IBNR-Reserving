# =============================================================================
# 05_comparison.R
# Purpose: Compare results from all three methods side by side and produce
#          summary output and publication-quality plots.
#
# This script assumes the previous four scripts have already been run and
# that the following objects exist in the environment:
#   cumulative_triangle, latest_diagonal, n_years (from 01_load_data.R)
#   cl_results                                     (from 02_chain_ladder.R)
#   bf_results                                     (from 03_bornhuetter_ferguson.R)
#   bayes_results                                  (from 04_bayesian_model.R)
# =============================================================================

source("R/helpers.R")

cat("============================================================\n")
cat(" STEP 5: Method Comparison and Visualization\n")
cat("============================================================\n\n")

# ---------------------------------------------------------------------------
# Check whether ggplot2 is available; fall back to base R if not
# ---------------------------------------------------------------------------
use_ggplot <- requireNamespace("ggplot2", quietly = TRUE)

if (use_ggplot) {
  library(ggplot2)
  cat("ggplot2 detected — using ggplot2 for plots.\n\n")
} else {
  cat("ggplot2 not found — using base R graphics for plots.\n\n")
}

# Make sure output directory exists
if (!dir.exists("output")) dir.create("output")

# Accident year labels for plots
ay_labels <- rownames(cumulative_triangle)

# ---------------------------------------------------------------------------
# PART A: Comprehensive Summary Table
# ---------------------------------------------------------------------------

print_section_header("Summary Comparison Table (all $ values in $000s)")

# Build the comparison data frame
comparison_df <- data.frame(
  Origin_Year    = ay_labels,
  Latest_Paid    = round(latest_diagonal),
  CL_Ultimate    = round(cl_results$ultimate),
  CL_IBNR        = round(cl_results$ibnr),
  BF_Ultimate    = round(bf_results$ultimate),
  BF_IBNR        = round(bf_results$ibnr),
  Bayes_Ultimate = round(bayes_results$ultimate),
  Bayes_IBNR     = round(bayes_results$ibnr),
  Bayes_90_Lower = round(bayes_results$lower_90),
  Bayes_90_Upper = round(bayes_results$upper_90),
  stringsAsFactors = FALSE
)

# Add a totals row
totals_row <- data.frame(
  Origin_Year    = "TOTAL",
  Latest_Paid    = sum(comparison_df$Latest_Paid),
  CL_Ultimate    = sum(comparison_df$CL_Ultimate),
  CL_IBNR        = sum(comparison_df$CL_IBNR),
  BF_Ultimate    = sum(comparison_df$BF_Ultimate),
  BF_IBNR        = sum(comparison_df$BF_IBNR),
  Bayes_Ultimate = sum(comparison_df$Bayes_Ultimate),
  Bayes_IBNR     = sum(comparison_df$Bayes_IBNR),
  Bayes_90_Lower = sum(comparison_df$Bayes_90_Lower),
  Bayes_90_Upper = sum(comparison_df$Bayes_90_Upper),
  stringsAsFactors = FALSE
)

full_table <- rbind(comparison_df, totals_row)

# Print with formatting
cat(sprintf("%-10s %12s %12s %10s %12s %10s %14s %12s %12s %12s\n",
            "Orig.Year", "LatestPaid", "CL_Ult", "CL_IBNR",
            "BF_Ult", "BF_IBNR",
            "Bayes_Ult", "Bayes_IBNR", "B90_Lower", "B90_Upper"))
cat(strrep("-", 108), "\n")

for (i in 1:nrow(full_table)) {
  if (i == nrow(full_table)) cat(strrep("-", 108), "\n")
  cat(sprintf("%-10s %12s %12s %10s %12s %10s %14s %12s %12s %12s\n",
              full_table$Origin_Year[i],
              format_currency(full_table$Latest_Paid[i]),
              format_currency(full_table$CL_Ultimate[i]),
              format_currency(full_table$CL_IBNR[i]),
              format_currency(full_table$BF_Ultimate[i]),
              format_currency(full_table$BF_IBNR[i]),
              format_currency(full_table$Bayes_Ultimate[i]),
              format_currency(full_table$Bayes_IBNR[i]),
              format_currency(full_table$Bayes_90_Lower[i]),
              format_currency(full_table$Bayes_90_Upper[i])))
}

# Also save the table as a CSV
write.csv(full_table,
          file = "output/comparison_table.csv",
          row.names = FALSE,
          na = "")

cat("\nComparison table saved to output/comparison_table.csv\n\n")

# ---------------------------------------------------------------------------
# PART B: Reserve Comparison — Grouped Bar Chart
# Compares IBNR by origin year across all three methods
# ---------------------------------------------------------------------------

print_section_header("Plot 1: Reserve Comparison Bar Chart")

ibnr_cl    <- cl_results$ibnr
ibnr_bf    <- bf_results$ibnr
ibnr_bayes <- bayes_results$ibnr

if (use_ggplot) {
  # Reshape to long format for ggplot
  plot_data <- data.frame(
    Origin_Year = rep(ay_labels, 3),
    Method      = rep(c("Chain-Ladder", "Bornhuetter-Ferguson", "Bayesian"),
                      each = n_years),
    IBNR        = c(ibnr_cl, ibnr_bf, ibnr_bayes)
  )
  # Fix factor order so bars appear in natural sequence
  plot_data$Origin_Year <- factor(plot_data$Origin_Year, levels = ay_labels)
  plot_data$Method      <- factor(plot_data$Method,
                                  levels = c("Chain-Ladder",
                                             "Bornhuetter-Ferguson",
                                             "Bayesian"))

  p1 <- ggplot(plot_data, aes(x = Origin_Year, y = IBNR, fill = Method)) +
    geom_bar(stat = "identity", position = "dodge", alpha = 0.85) +
    scale_fill_manual(values = c("Chain-Ladder"          = "#2196F3",
                                 "Bornhuetter-Ferguson"  = "#FF9800",
                                 "Bayesian"              = "#4CAF50")) +
    labs(
      title    = "IBNR Reserve Estimates by Accident Year and Method",
      subtitle = "RAA Triangle — Mack (1993)",
      x        = "Accident Year",
      y        = "IBNR Reserve ($000s)",
      fill     = "Method"
    ) +
    theme_bw(base_size = 12) +
    theme(
      plot.title    = element_text(hjust = 0.5, face = "bold"),
      plot.subtitle = element_text(hjust = 0.5),
      legend.position = "bottom",
      axis.text.x  = element_text(angle = 30, hjust = 1)
    ) +
    scale_y_continuous(labels = scales::comma)

  ggsave("output/reserve_comparison.png", plot = p1,
         width = 10, height = 6, dpi = 150)

} else {
  # Base R grouped bar chart
  bar_matrix <- rbind(ibnr_cl, ibnr_bf, ibnr_bayes)
  png("output/reserve_comparison.png", width = 900, height = 550)
  par(mar = c(6, 6, 4, 2))
  bp <- barplot(
    bar_matrix,
    beside       = TRUE,
    names.arg    = ay_labels,
    col          = c("#2196F3", "#FF9800", "#4CAF50"),
    main         = "IBNR Reserve Estimates by Accident Year and Method",
    sub          = "RAA Triangle — Mack (1993)",
    ylab         = "IBNR Reserve ($000s)",
    las          = 2,
    legend.text  = c("Chain-Ladder", "BF", "Bayesian"),
    args.legend  = list(x = "topright", bty = "n")
  )
  dev.off()
}

cat("Saved: output/reserve_comparison.png\n\n")

# ---------------------------------------------------------------------------
# PART C: Bayesian Credible Intervals — Error Bar Plot
# Shows the Bayesian point estimate with 90% credible intervals
# ---------------------------------------------------------------------------

print_section_header("Plot 2: Bayesian Credible Intervals")

lower_90 <- bayes_results$lower_90
upper_90 <- bayes_results$upper_90

if (use_ggplot) {
  ci_data <- data.frame(
    Origin_Year = factor(ay_labels, levels = ay_labels),
    Mean        = ibnr_bayes,
    Lower       = lower_90,
    Upper       = upper_90
  )

  p2 <- ggplot(ci_data, aes(x = Origin_Year, y = Mean)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    geom_errorbar(aes(ymin = Lower, ymax = Upper),
                  width = 0.35, color = "#4CAF50", linewidth = 0.8) +
    geom_point(size = 3.5, color = "#2E7D32", fill = "#4CAF50", shape = 21) +
    labs(
      title    = "Bayesian IBNR Reserves with 90% Credible Intervals",
      subtitle = "Point = Posterior Mean; Bars = 90% Credible Interval",
      x        = "Accident Year",
      y        = "IBNR Reserve ($000s)"
    ) +
    theme_bw(base_size = 12) +
    theme(
      plot.title    = element_text(hjust = 0.5, face = "bold"),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x   = element_text(angle = 30, hjust = 1)
    ) +
    scale_y_continuous(labels = scales::comma)

  ggsave("output/bayesian_intervals.png", plot = p2,
         width = 9, height = 5.5, dpi = 150)

} else {
  # Base R version
  png("output/bayesian_intervals.png", width = 850, height = 500)
  par(mar = c(6, 6, 4, 2))
  y_min <- min(lower_90) - 500
  y_max <- max(upper_90) + 500
  plot(1:n_years, ibnr_bayes,
       type = "p", pch = 19, col = "#2E7D32", cex = 1.4,
       ylim = c(y_min, y_max),
       xaxt = "n",
       xlab = "Accident Year", ylab = "IBNR Reserve ($000s)",
       main = "Bayesian IBNR Reserves with 90% Credible Intervals")
  axis(1, at = 1:n_years, labels = ay_labels, las = 2)
  abline(h = 0, lty = 2, col = "grey60")
  arrows(x0 = 1:n_years, y0 = lower_90,
         x1 = 1:n_years, y1 = upper_90,
         angle = 90, code = 3, length = 0.08, col = "#4CAF50")
  dev.off()
}

cat("Saved: output/bayesian_intervals.png\n\n")

# ---------------------------------------------------------------------------
# PART D: Ultimate Loss Comparison — Line Chart
# Shows how each method estimates the ultimate loss for each accident year
# ---------------------------------------------------------------------------

print_section_header("Plot 3: Ultimate Loss Comparison Line Chart")

ult_cl    <- cl_results$ultimate
ult_bf    <- bf_results$ultimate
ult_bayes <- bayes_results$ultimate

if (use_ggplot) {
  ult_data <- data.frame(
    Origin_Year = rep(ay_labels, 3),
    Method      = rep(c("Chain-Ladder", "Bornhuetter-Ferguson", "Bayesian"),
                      each = n_years),
    Ultimate    = c(ult_cl, ult_bf, ult_bayes)
  )
  ult_data$Origin_Year <- factor(ult_data$Origin_Year, levels = ay_labels)
  ult_data$Method      <- factor(ult_data$Method,
                                 levels = c("Chain-Ladder",
                                            "Bornhuetter-Ferguson",
                                            "Bayesian"))

  p3 <- ggplot(ult_data, aes(x = Origin_Year, y = Ultimate,
                              color = Method, group = Method)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2.5) +
    scale_color_manual(values = c("Chain-Ladder"          = "#2196F3",
                                  "Bornhuetter-Ferguson"  = "#FF9800",
                                  "Bayesian"              = "#4CAF50")) +
    labs(
      title    = "Ultimate Loss Estimates by Accident Year and Method",
      subtitle = "RAA Triangle — Mack (1993)",
      x        = "Accident Year",
      y        = "Ultimate Loss ($000s)",
      color    = "Method"
    ) +
    theme_bw(base_size = 12) +
    theme(
      plot.title    = element_text(hjust = 0.5, face = "bold"),
      plot.subtitle = element_text(hjust = 0.5),
      legend.position = "bottom",
      axis.text.x   = element_text(angle = 30, hjust = 1)
    ) +
    scale_y_continuous(labels = scales::comma)

  ggsave("output/ultimate_comparison.png", plot = p3,
         width = 10, height = 6, dpi = 150)

} else {
  # Base R line chart
  png("output/ultimate_comparison.png", width = 900, height = 550)
  par(mar = c(6, 6, 4, 2))
  y_range <- range(c(ult_cl, ult_bf, ult_bayes))
  plot(1:n_years, ult_cl,
       type = "b", col = "#2196F3", lwd = 2, pch = 16,
       ylim = y_range + c(-1000, 1000),
       xaxt = "n",
       xlab = "Accident Year", ylab = "Ultimate Loss ($000s)",
       main = "Ultimate Loss Estimates by Accident Year and Method")
  axis(1, at = 1:n_years, labels = ay_labels, las = 2)
  lines(1:n_years, ult_bf,    type = "b", col = "#FF9800", lwd = 2, pch = 17)
  lines(1:n_years, ult_bayes, type = "b", col = "#4CAF50", lwd = 2, pch = 15)
  legend("topright",
         legend = c("Chain-Ladder", "BF", "Bayesian"),
         col    = c("#2196F3", "#FF9800", "#4CAF50"),
         lwd = 2, pch = c(16, 17, 15), bty = "n")
  dev.off()
}

cat("Saved: output/ultimate_comparison.png\n\n")

# ---------------------------------------------------------------------------
# PART E: Final Summary Statistics
# ---------------------------------------------------------------------------

print_section_header("Final Summary: Total IBNR by Method")

cat(sprintf("  %-28s  $%12s thousand\n",
            "Chain-Ladder Total IBNR:",
            format_currency(cl_results$total_ibnr)))
cat(sprintf("  %-28s  $%12s thousand\n",
            "Bornhuetter-Ferguson Total IBNR:",
            format_currency(bf_results$total_ibnr)))
cat(sprintf("  %-28s  $%12s thousand\n",
            "Bayesian Total IBNR:",
            format_currency(bayes_results$total_ibnr)))

cat("\n")
diff_cl_bf    <- cl_results$total_ibnr - bf_results$total_ibnr
diff_cl_bayes <- cl_results$total_ibnr - bayes_results$total_ibnr

cat(sprintf("  CL vs BF difference:      $%s thousand (%.1f%%)\n",
            format_currency(abs(diff_cl_bf)),
            abs(diff_cl_bf) / cl_results$total_ibnr * 100))
cat(sprintf("  CL vs Bayesian difference: $%s thousand (%.1f%%)\n",
            format_currency(abs(diff_cl_bayes)),
            abs(diff_cl_bayes) / cl_results$total_ibnr * 100))

cat("\n")
cat("============================================================\n")
cat(" All outputs saved to the output/ directory.\n")
cat("============================================================\n\n")
