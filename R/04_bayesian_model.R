# =============================================================================
# 04_bayesian_model.R
# Purpose: Implement a simple closed-form Bayesian reserving model.
#
# WHY BAYESIAN?
#   Both Chain-Ladder and BF produce single point estimates. A Bayesian
#   approach gives us a full posterior distribution for each ultimate —
#   meaning we can quantify uncertainty, not just estimate the mean reserve.
#
# MODEL SETUP (Normal-Normal conjugate model):
#   We treat each accident year's TRUE ultimate loss as an unknown quantity θ_i.
#
#   Prior:  θ_i ~ Normal(mu_0, sigma_0^2)
#     - mu_0 = mean of fully-developed ultimates (same prior mean as BF)
#     - sigma_0 = standard deviation of fully-developed ultimates
#     - This encodes our prior belief about the range of plausible ultimates.
#
#   Likelihood:  Y_i | θ_i ~ Normal(θ_i × p_i, (θ_i × p_i × cv)^2)
#     - Y_i = latest cumulative paid for accident year i
#     - p_i = % reported at the current development stage (from Chain-Ladder)
#     - cv  = assumed coefficient of variation of the observation noise
#     - We observe a noisy version of (true ultimate × % reported)
#
#   To use the standard Normal-Normal conjugate formula cleanly, we work on
#   the "re-scaled" observation:  Z_i = Y_i / p_i, which is a noisy estimate
#   of θ_i directly.
#
#   Re-scaled likelihood:  Z_i | θ_i ~ Normal(θ_i, sigma_obs_i^2)
#     where sigma_obs_i = (Y_i / p_i) × cv
#     (observation uncertainty scales with the size of the estimate)
#
# POSTERIOR UPDATE (conjugate Normal-Normal):
#   Given a Normal prior and a Normal likelihood, the posterior is Normal:
#
#   Posterior variance:  sigma_post^2 = 1 / (1/sigma_0^2 + 1/sigma_obs^2)
#   Posterior mean:      mu_post = sigma_post^2 × (mu_0/sigma_0^2 + Z_i/sigma_obs^2)
#
#   This is a precision-weighted average: the posterior mean lies between the
#   prior mean and the observed data, weighted by how "certain" each is.
#
# NO SAMPLING NEEDED — this is all closed-form algebra.
# =============================================================================

source("R/helpers.R")

cat("============================================================\n")
cat(" STEP 4: Bayesian Reserving Model (Normal-Normal Conjugate)\n")
cat("============================================================\n\n")

# ---------------------------------------------------------------------------
# PART A: Set up the Prior Distribution
#
# Prior parameters come from the fully developed accident years —
# same idea as BF, but now we also capture the SPREAD (sigma_0).
# ---------------------------------------------------------------------------

print_section_header("Part A: Prior Distribution Parameters")

# Identify fully developed years (all 10 periods observed)
fully_developed  <- apply(cumulative_triangle, 1, function(row) all(!is.na(row)))
fd_indices       <- which(fully_developed)
actual_ultimates <- cumulative_triangle[fd_indices, n_periods]

# Prior parameters: mean and standard deviation of known ultimates
mu_prior <- mean(actual_ultimates)

# Handle the edge case where only one year is fully developed.
# sd() returns NA for a single observation, so we fall back to a
# conventional 25% of the prior mean as a weakly informative prior
# standard deviation. This is a standard actuarial default when you
# have limited fully-developed data: it says "we believe the true
# ultimate could plausibly vary by roughly ±25% around our mean".
if (length(actual_ultimates) < 2) {
  sigma_prior <- 0.25 * mu_prior
  cat("Note: Only one fully-developed year available.\n")
  cat("      Setting prior σ₀ = 25% of prior mean (weakly informative default).\n\n")
} else {
  sigma_prior <- sd(actual_ultimates)
}

cat(sprintf("Prior distribution: θ ~ Normal(μ₀ = %s, σ₀ = %s)\n\n",
            format_currency(mu_prior),
            format_currency(sigma_prior)))
cat("  μ₀ (prior mean)  = average of fully-developed ultimates\n")
cat("  σ₀ (prior std)   = spread of fully-developed ultimates\n")
cat("  A large σ₀ means we have weak prior beliefs → data gets more weight.\n\n")

# ---------------------------------------------------------------------------
# PART B: Define Observation Uncertainty
#
# We assume the observation noise is proportional to the size of the
# observation (multiplicative error). The coefficient of variation (cv)
# controls how noisy we think the observations are.
# cv = 0.10 means ±10% standard deviation around the expected observation.
# This is a reasonable default for loss reserving.
# ---------------------------------------------------------------------------

cv <- 0.10  # coefficient of variation for observation noise

cat(sprintf("Observation noise assumption: cv = %.0f%%\n", cv * 100))
cat("  sigma_obs[i] = (latest_paid[i] / pct_reported[i]) × cv\n\n")

# ---------------------------------------------------------------------------
# PART C: Compute Posterior Distributions and Reserve Estimates
#
# For each accident year:
#   1. Compute the re-scaled observation: Z_i = latest_paid[i] / pct_reported[i]
#      (This is the data-driven estimate of ultimate — like Chain-Ladder's
#      latest paid ÷ % reported, which equals latest paid × CDF)
#   2. Compute observation uncertainty sigma_obs_i = Z_i × cv
#   3. Apply the Normal-Normal conjugate update formula
#   4. Compute posterior mean (Bayes ultimate) and posterior std dev
#   5. IBNR = posterior mean − latest paid
#   6. 90% credible interval = posterior mean ± 1.645 × posterior std dev
# ---------------------------------------------------------------------------

print_section_header("Part C: Posterior Distributions and Reserves")

# Development period reached for each accident year
current_dev_period <- apply(cumulative_triangle, 1, function(row) sum(!is.na(row)))

# % reported at each development period (from Chain-Ladder in script 02)
pct_reported <- bf_results$pct_reported

# Storage for posterior parameters and reserve estimates
bayes_ultimate    <- numeric(n_years)
bayes_sigma_post  <- numeric(n_years)
bayes_ibnr        <- numeric(n_years)
bayes_lower_90    <- numeric(n_years)
bayes_upper_90    <- numeric(n_years)

# For fully developed years, the posterior mean is just the actual ultimate
# (no uncertainty — everything is observed). We still show the prior vs obs.

cat(sprintf("%-8s  %8s  %12s  %12s  %12s  %10s\n",
            "Acc.Year", "Dev", "Z_i (obs ult)", "Post Mean", "Post Std", "Credibility"))
cat(strrep("-", 72), "\n")

for (i in 1:n_years) {
  k_i <- current_dev_period[i]
  p_i <- pct_reported[k_i]

  # Re-scaled observation: our best data-driven estimate of the ultimate
  # This equals the CL ultimate (latest paid × CDF to ultimate)
  Z_i <- latest_diagonal[i] / p_i

  # Observation standard deviation: proportional to size of the estimate
  sigma_obs_i <- Z_i * cv

  # Normal-Normal conjugate posterior update:
  #   Precision (inverse variance) of prior
  precision_prior <- 1 / sigma_prior^2
  #   Precision of the observation (likelihood)
  precision_obs   <- 1 / sigma_obs_i^2
  #   Posterior precision = sum of precisions
  precision_post  <- precision_prior + precision_obs
  #   Posterior variance and std deviation
  sigma_post_i    <- sqrt(1 / precision_post)
  #   Posterior mean = precision-weighted average of prior mean and observation
  mu_post_i       <- (precision_prior * mu_prior + precision_obs * Z_i) /
                     precision_post

  # Credibility = weight given to the data vs the prior
  # (1 = trust data 100%, 0 = trust prior 100%)
  credibility_i <- precision_obs / precision_post

  # Store posterior parameters
  bayes_ultimate[i]   <- mu_post_i
  bayes_sigma_post[i] <- sigma_post_i

  # IBNR = how much more we expect to pay beyond what's already been paid
  bayes_ibnr[i] <- mu_post_i - latest_diagonal[i]

  # 90% credible interval on the reserve:
  # The reserve itself is uncertain because the ultimate is uncertain.
  # Reserve std dev = posterior std dev (since latest_paid is known)
  bayes_lower_90[i] <- bayes_ibnr[i] - 1.645 * sigma_post_i
  bayes_upper_90[i] <- bayes_ibnr[i] + 1.645 * sigma_post_i

  cat(sprintf("%-8s  %8d  %12s  %12s  %12s  %9.1f%%\n",
              rownames(cumulative_triangle)[i],
              k_i,
              format_currency(Z_i),
              format_currency(mu_post_i),
              format_currency(sigma_post_i),
              credibility_i * 100))
}

cat(strrep("-", 72), "\n")
cat("\nNote: 'Credibility' = weight given to observed data vs prior.\n")
cat("  Young years (low dev) get less credibility → stay closer to prior.\n")
cat("  Mature years (high dev) get high credibility → closer to CL estimate.\n\n")

# ---------------------------------------------------------------------------
# PART D: Summary Table with Credible Intervals
# ---------------------------------------------------------------------------

print_section_header("Part D: Bayesian Reserve Estimates with 90% Credible Intervals")

names(bayes_ultimate)   <- rownames(cumulative_triangle)
names(bayes_ibnr)       <- rownames(cumulative_triangle)
names(bayes_sigma_post) <- rownames(cumulative_triangle)
names(bayes_lower_90)   <- rownames(cumulative_triangle)
names(bayes_upper_90)   <- rownames(cumulative_triangle)

cat(sprintf("%-8s  %12s  %12s  %15s\n",
            "Acc.Year", "Bayes IBNR", "90% Lower", "90% Upper"))
cat(strrep("-", 54), "\n")

for (i in 1:n_years) {
  cat(sprintf("%-8s  %12s  %12s  %12s\n",
              rownames(cumulative_triangle)[i],
              format_currency(bayes_ibnr[i]),
              format_currency(bayes_lower_90[i]),
              format_currency(bayes_upper_90[i])))
}

cat(strrep("-", 54), "\n")
cat(sprintf("%-8s  %12s\n",
            "TOTAL",
            format_currency(sum(bayes_ibnr))))

cat(sprintf("\nTotal Bayesian IBNR Reserve: $%s thousand\n\n",
            format_currency(sum(bayes_ibnr))))

# ---------------------------------------------------------------------------
# Save results for comparison script
# ---------------------------------------------------------------------------
bayes_results <- list(
  prior_mean      = mu_prior,
  prior_sigma     = sigma_prior,
  cv              = cv,
  ultimate        = bayes_ultimate,
  sigma_post      = bayes_sigma_post,
  ibnr            = bayes_ibnr,
  lower_90        = bayes_lower_90,
  upper_90        = bayes_upper_90,
  total_ibnr      = sum(bayes_ibnr)
)

cat("Bayesian results saved.\n\n")
