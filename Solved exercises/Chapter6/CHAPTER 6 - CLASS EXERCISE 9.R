########################### USED FUNCTIONS!!!!: ###########################
# t6_sample_proportion: estimates p: p_hat = n_A / n
t6_sample_proportion <- function(n_A, n) {
  # n_A: number of sample elements satisfying condition A
  # n: total sample size
  return(n_A / n)
}


# t6_intervals_for_proportion: confidence interval for the parameter p 
# (proportion) of B(n, p).
#   I = [ p_hat +- z_(alpha/2) * sqrt((p_hat * (1 - p_hat)) / n) ]
t6_intervals_for_proportion <- function(p_hat, n, alpha) {
  err <- qnorm(1 - alpha / 2) * sqrt((p_hat * (1 - p_hat)) / n)
  return(c(p_hat - err, p_hat + err))
}


# t6_reject_h0_ci: checks if a baseline/no-effect value (null_val) falls
# outside a confidence interval [lower, upper].
#   null_val: baseline value to test against (e.g., 0.5 for a fair coin,
#             or 0 for no difference).
# Returns TRUE if null_val is outside the interval (reject H0), else FALSE.
t6_reject_h0_ci <- function(ci, null_val) {
  return(null_val < ci[1] || null_val > ci[2])
}
###########################################################################


# CHAPTER 6 - PAGE 32
# -------------------------------------------------------------------------
# Given data:
n <- 200                   # no.coin flips
n_heads <- 110             # no. heads observed
conf_level <- 0.99         # 99% confidence level
alpha <- 1 - conf_level    # significance level (alpha = 0.01)

# 1.) Sample proportion of heads:
p_hat <- t6_sample_proportion(n_A = n_heads, n = n)
cat("Sample proportion: p̂ =", round(p_hat, 4), "\n")

# 2.) 99% confidence interval for the true proportion p of heads:
cat("99% Confidence Interval: [", round(conf_int_99[1], 4), ",", 
    round(conf_int_99[2], 4), "]\n")

# 3.) Check if a fair coin (p = 0.5) falls inside the interval:
is_biased <- t6_reject_h0_ci(conf_int_99, 0.5)
cat("Should we assume with 99% confidence that the coin is biased?:",
    is_biased, "\n")
