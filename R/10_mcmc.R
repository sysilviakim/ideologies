source(here::here("R", "utilities.R"))

# Setup ========================================================================
load(here("data", "tidy", "ces_final.Rda"))

# Data sampling ================================================================
set.seed(1234)

# To ensure computational efficiency for MCMC, draw a random sample of 1,000
# respondents per survey wave.
# In total, 1000 * 6 = 6000 respondents
mcmc_sample <- ces_final %>%
  map_dfr(~ sample_n(.x, 1000), .id = "year")

# Response matrix for the 8 policy issues (NA omit)
mcmc_matrix <- mcmc_sample %>%
  select(
    health_repeal_aca, gun_ban_rifles, gun_concealed_carry,
    immigration_legal, abortion_unconditional, environment_emissions,
    environment_renewable, environment_clean
  ) %>%
  na.omit() %>%
  as.matrix()

# Bayesian IRT model estimation ================================================
# Using MCMCpack::MCMCirt1d for a one-dimensional IRT
# Constraints: Set 'health_repeal_aca' + for ideology direction
fit_robust <- MCMCirt1d(
  mcmc_matrix,
  theta.constraints = list(health_repeal_aca = "+"),
  burnin = 1000, # get rid of first 1,000 iterations
  mcmc = 5000, # total MCMC iterations after burn-in
  thin = 10, # Keep every 10th sample to reduce autocorrelation
  verbose = 500,
  store.ability = TRUE,
  store.item = TRUE
)

# Convergence Diagnostics ======================================================
# 1. Visual Inspection ---------------------------------------------------------
# Trace plots and density plots for item parameters 
plot(fit_robust)
summary(fit_robust)

library(coda)
mcmc_samples <- as.mcmc(fit_robust)

# 2. Effective Sample Size (ESS) -----------------------------------------------
# Ensures the MCMC chain provided enough independent information
# (Target > 100-500)
ess_values <- effectiveSize(mcmc_samples)
summary(ess_values)

# 3. Geweke Diagnostic ---------------------------------------------------------
# Tests for convergence by comparing the mean of the start and end of the chain.
# Z-scores within [-1.96, 1.96] indicate that the chain has converged.
gw_res <- geweke.diag(mcmc_samples)

# Check convergence for item parameters (first 16 parameters)
head(gw_res$z, 16)

# Calculate the failure ratio (proportion of parameters with |Z| > 1.96)
# A ratio around or below 5% suggests excellent global convergence.
fail_ratio <- mean(abs(gw_res$z) > 1.96, na.rm = TRUE)
cat("Convergence failure ratio: ", round(fail_ratio * 100, 2), "%")

# Correlation Analysis (MLE vs. MCMC) ==========================================

# Clean the original sample to match the rows used in the MCMC matrix
mcmc_sample_clean <- mcmc_sample %>%
  filter(complete.cases(select(
    .,
    health_repeal_aca, gun_ban_rifles, gun_concealed_carry,
    immigration_legal, abortion_unconditional, environment_emissions,
    environment_renewable, environment_clean
  )))

# Extract posterior means of 'theta' (latent ideology scores) 
# for each respondent
theta_mcmc <- colMeans(fit_robust[, grep("theta", colnames(fit_robust))])
mcmc_sample_clean$theta_mcmc <- theta_mcmc

# Align the polarity of MCMC scores with MLE scores
# (IRT models are identified up to a sign change; 
# we flip the sign to match direction)
mcmc_sample_clean$theta_mcmc_rev <- -mcmc_sample_clean$theta_mcmc

# Calculate final correlation between MLE ability scores 
# and MCMC posterior means
final_cor_positive <- cor(
  mcmc_sample_clean$ability_lzstar,
  mcmc_sample_clean$theta_mcmc_rev
)

cat("Final Correlation (MLE vs. MCMC): ", round(final_cor_positive, 4))
