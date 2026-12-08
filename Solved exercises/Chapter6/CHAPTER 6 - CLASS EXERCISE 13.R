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


# CHAPTER 6 - PAGE 69
# -------------------------------------------------------------------------
# Given data:
x_vals <- 0:6                          # 0, 1, 2, 3, 4, 5, and "6 or more" (as 6)
obs    <- c(200, 220, 150, 68, 25, 10, 4)
alpha  <- 0.05

# 1.) Fit a Poisson distribution (estimate lambda via frequency table mean):
lambda_hat <- t6_freq_table_mean(values = x_vals, freqs = obs)
cat("1.) Estimated Poisson parameter: λ̂  ="  , round(lambda_hat, 4), "\n\n")

# 2.) Compute theoretical probabilities, auto-group classes < 5, and run test:
probs_raw <- c(dpois(0:5, lambda = lambda_hat),
               1 - ppois(5, lambda = lambda_hat))

grouped <- t6_goodness_of_fit_group_classes(obs = obs, probs = probs_raw)

goodness_of_fit_res <- t6_test_goodness_of_fit(
  obs = grouped$obs,
  probs = grouped$probs,
  m_estimated = 1,
  alpha = alpha
)

cat("2.) Combined expected frequencies (0 to >=5):\n")
print(round(goodness_of_fit_res$expected, 2))
cat("\nChi-square statistic:", round(goodness_of_fit_res$stat, 4), "\n")
cat("Critical value (df = 4):", round(goodness_of_fit_res$critical_value, 4), "\n")
cat("p-value:", round(goodness_of_fit_res$p_value, 4), "\n")
cat("Decision:", goodness_of_fit_res$decision, "\n")