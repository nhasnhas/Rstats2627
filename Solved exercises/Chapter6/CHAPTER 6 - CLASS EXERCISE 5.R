########################### USED FUNCTIONS!!!!: ###########################
# t6_prob_sample_quasivariance: sigma^2 is already known
t6_prob_sample_quasivariance <- function(s2_val, sigma2, n, lower.tail = TRUE) {
  # Returns P(S^2 <= s2_val) if lower.tail = TRUE, or P(S^2 > s2_val) if 
  # lower.tail = FALSE
  chi_stat <- ((n - 1) * s2_val) / sigma2
  return(pchisq(chi_stat, df = n - 1, lower.tail = lower.tail))
}
###########################################################################


# CHAPTER 6 - PAGE 18
# -------------------------------------------------------------------------
# Given data:
sigma <- 1200         # Population standard deviation
sigma_2 <- sigma^2    # Population variance (1200^2 = 1440000)
n <- 25               # Sample size
s_2_val <- 2500       # Target quasi-variance threshold ("greater than 2500")

# Calculate P(S^2 > 2500):
prob_greater_than_2500 <- t6_prob_sample_quasivariance(
  s2_val = s_2_val,
  sigma2 = sigma_2,
  n = n,
  lower.tail = FALSE
)

cat("P(S^2 > 2500) =", round(prob_greater_than_2500, 4), "\n")
