########################### USED FUNCTIONS!!!!: ###########################
# t6_freq_table_mean: computes the sample mean from a frequency table
# (also estimates Poisson parameter lambda_hat = x_bar)
t6_freq_table_mean <- function(values, freqs) {
  return(sum(values * freqs) / sum(freqs))
}

# t6_goodness_of_fit_group_classes: merges adjacent tail classes whose expected 
# frequency e_i = n * p_i is less than min_exp (default 5) before running a
# Goodness of Fit test.
t6_goodness_of_fit_group_classes <- function(obs, probs, min_exp = 5) {
  n <- sum(obs)
  # Merge from the right tail inward while the last class has e_i < min_exp
  while (length(obs) > 1 && (n * probs[length(probs)]) < min_exp) {
    k <- length(obs)
    obs[k - 1]   <- obs[k - 1] + obs[k]
    probs[k - 1] <- probs[k - 1] + probs[k]
    obs   <- obs[-k]
    probs <- probs[-k]
  }
  # Merge from the left tail inward if the first class has e_i < min_exp
  while (length(obs) > 1 && (n * probs[1]) < min_exp) {
    obs[2]   <- obs[1] + obs[2]
    probs[2] <- probs[1] + probs[2]
    obs   <- obs[-1]
    probs <- probs[-1]
  }
  return(list(obs = obs, probs = probs))
}

# t6_test_goodness_of_fit: Chi-Square Goodness-of-Fit test
# - df = k - m - 1 (k = final classes, m = parameters estimated: 1 for Poisson)
t6_test_goodness_of_fit <- function(obs, probs, m_estimated = 0, alpha = 0.05) {
  n <- sum(obs)
  exp_freq <- n * probs
  stat <- sum((obs - exp_freq)^2 / exp_freq)
  df <- length(obs) - m_estimated - 1
  crit <- qchisq(1 - alpha, df = df)
  p_val <- 1 - pchisq(stat, df = df)
  return(list(expected = exp_freq, stat = stat, critical_value = crit, 
              p_value = p_val, decision = ifelse(p_val <= alpha,
                                                 "Reject H0", "Accept H0")))
}
###########################################################################


# CHAPTER 6 - PAGE 70
# -------------------------------------------------------------------------
# Given grouped data:
lower_bounds <- seq(0, 90, by = 10)
upper_bounds <- seq(10, 100, by = 10)
midpoints <- (lower_bounds + upper_bounds) / 2      # 5, 15, 25, ... , 95
obs <- c(2, 30, 80, 145, 250, 245, 140, 75, 28, 5)
alpha <- 1 - 0.95       # 95% confidence level

# 1.) Estimate Normal parameters (mu and sigma) using interval midpoints:
mu_hat <- t6_freq_table_mean(values = midpoints, freqs = obs)
sd_hat <- sd(rep(midpoints, obs))     # Sample quasi-standard deviation S

cat("Estimated mean (μ̂ ):", round(mu_hat, 4), "\n")
cat("Estimated standard deviation (σ̂ ):", round(sd_hat, 4), "\n\n")


# 2.) Theoretical Normal probabilities for each interval (using -Inf and +Inf
# on the outer tails so probabilities sum up to 1):
breaks <- c(-Inf, seq(10, 90, by = 10), +Inf)
probs_raw <- diff(pnorm(breaks, mean = mu_hat, sd = sd_hat))

# 3.) Check if any expected frequency e_i < 5 (merge if needed) and run test:
grouped <- t6_goodness_of_fit_group_classes(obs = obs, probs = probs_raw)

goodness_of_fit_res <- t6_test_goodness_of_fit(
  obs = grouped$obs,
  probs = grouped$probs,
  m_estimated = 2,
  alpha = alpha
)

cat("Expected frequencies:\n")
print(round(goodness_of_fit_res$expected, 4))
cat("\nChi-square statistic:", round(goodness_of_fit_res$stat, 4), "\n")
cat("Critical value (df = 7):", round(goodness_of_fit_res$critical_value, 4), "\n")
cat("P-value:", round(goodness_of_fit_res$p_value, 4), "\n")
cat("Decision:", goodness_of_fit_res$decision, "\n")










