########################### USED FUNCTIONS!!!!: ###########################
# t6_sample_proportion: estimates p: p_hat = n_A / n
t6_sample_proportion <- function(n_A, n) {
  # n_A: number of sample elements satisfying condition A
  # n: total sample size
  return(n_A / n)
}


# t6_hypothesis_testing_proportion_exact: exact hypothesis test for a proportion
# p of B(n, p) alternative can be "greater" (p > p_0), "less" (p < p_0), or 
# "two-sided" (p != p_0)
t6_hypothesis_testing_proportion_exact <- function(k, n, p_0, alpha, 
                                                   alternative = "greater") {
  if (alternative == "greater") {
    p_val <- 1 - pbinom(k - 1, size = n, prob = p_0)
  } else if (alternative == "less") {
    p_val <- pbinom(k, size = n, prob = p_0)
  } else {
    p_val <- binom.test(x = k, n = n, p = p_0, alternative = "two-sided")$p.value
  }
  
  reject_h_0 <- (p_val < alpha)
  return(list(p_value = p_val, reject_h0 = reject_h_0))
}
###########################################################################


# CHAPTER 6 - PAGE 58
# -------------------------------------------------------------------------
# Given data
n <- 20           # no. flips
n_heads <- 15     # observed heads (k = 15)
p_0 <- 0.5        # null hypothesis value (H_0: p = 0.5)
alpha <- 0.05     # sigificance level

# 1.) Sample proportion of heads:
p_hat <- t6_sample_proportion(n_A = n_heads, n = n)
cat("Sample proportion: p̂ =", round(p_hat, 4), "\n")

# 2.) Perform right-tailed exact hypothesis test (H_1: p > 0.5):
test_res <- t6_hypothesis_testing_proportion_exact(
  k = n_heads,
  n = n,
  p_0 = p_0,
  alpha = alpha,
  alternative = "greater"
)

cat("P-value:", round(test_res$p_value, 4), "\n")
cat("Reject H_0 at alpha =", alpha, "?:", test_res$reject_h0, "\n")
