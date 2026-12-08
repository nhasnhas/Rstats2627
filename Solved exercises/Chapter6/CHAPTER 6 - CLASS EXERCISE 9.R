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
conf_int_99 <- t6_intervals_for_proportion(p_hat, n, alpha)
cat("99% Confidence Interval: [", round(conf_int_99[1], 4), ",", 
    round(conf_int_99[2], 4), "]\n")

# 3.) Check if a fair coin (p = 0.5) falls inside the interval:
is_biased <- !(0.5 >= conf_int_99[1] && 0.5 <= conf_int_99[2])
cat("Should we assume with 99% confidence that the coin is biased?:",
    is_biased, "\n")
