########################### USED FUNCTIONS!!!!: ###########################
# t6_intervals_for_mean_normal_distribution: confidence interval for the
# mean of a Normal Distribution N(mu, sigma)
t6_intervals_for_mean_normal_distribution <- function(x_bar, sd_val, n, alpha, 
                                                      known_variance = FALSE) {
  if (known_variance || n > 30) {
    err <- qnorm(1 - alpha / 2) * (sd_val / sqrt(n))
  } else {
    err <- qt(1 - alpha / 2, df = n - 1) * (sd_val / sqrt(n))
  }
  return(c(x_bar - err, x_bar + err))
}


# t6_sample_size_mean: minimum sample size n required to estimate a normal 
# population mean with margin of error E and significance level alpha
t6_sample_size_mean <- function(sigma, E, alpha) {
  n_required <- ((qnorm(1 - alpha / 2) * sigma) / E)^2
  return(ceiling(n_required))
}
###########################################################################


# CHAPTER 6 - PAGE 34
# -------------------------------------------------------------------------
# Given data:
pop_var <- 100              # Known population variance (sigma^2 = 100)
sigma <- sqrt(pop_var)      # Known population standard deviation (sigma = 10)
X_bar <- 160                # Sample mean
n <- 144                    # Current sample size

############################### SECTION 1.) ###############################
# 95% confidence interval for the population mean (alpha = 0.05):
# -------------------------------------------------------------------------
conf_int_95 <- t6_intervals_for_mean_normal_distribution(
  x_bar = X_bar,
  sd_val = sigma,
  n = n,
  alpha = 1 - 0.95,
  known_variance = TRUE
)
cat("1.) 95% Confidence Interval: [", round(conf_int_95[1], 4), ",", 
    round(conf_int_95[2], 4), "]\n")


############################### SECTION 2.) ###############################
# 90% confidence interval for the population mean (alpha = 0.10):
# -------------------------------------------------------------------------
conf_int_90 <- t6_intervals_for_mean_normal_distribution(
  x_bar = X_bar,
  sd_val = sigma,
  n = n,
  alpha = 1 - 0.90,
  known_variance = TRUE
)
cat("2.) 90% Confidence Interval: [", round(conf_int_90[1], 4), ",", 
    round(conf_int_90[2], 4), "]\n")


############################### SECTION 3.) ###############################
# Compare widths (margins of error) of both intervals
# -------------------------------------------------------------------------
width_95 <- conf_int_95[2] - conf_int_95[1]
width_90 <- conf_int_90[2] - conf_int_90[1]
cat("3.) Interval widths:\n    --> 95% CI:", round(width_95, 4),
    "\n    --> 90% CI:", round(width_90, 4), "\n")


############################### SECTION 4.) ###############################
# Additional observations needed for E = 1.2 at 95% confidence level
# -------------------------------------------------------------------------
E_target <- 1.2
n_total <- t6_sample_size_mean(sigma, E = E_target, alpha = 1 - 0.95)
n_add <- n_total - n

cat("4.) Total observations required:", n_total, "\n")
cat("    --> Additional observations needed:", n_add, "\n")
