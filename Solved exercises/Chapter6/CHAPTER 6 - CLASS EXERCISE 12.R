########################### USED FUNCTIONS!!!!: ###########################
# t6_intervals_for_ratip_variances: confidence interval for sigma_1^2 / sigma_2^2
t6_intervals_for_ratio_variances <- function(s1_sq, s2_sq, n1, n2, alpha) {
  ratio <- s1_sq / s2_sq
  li <- ratio / qf(1 - alpha / 2, df1 = n1 - 1, df2 = n2 - 1)
  ls <- ratio / qf(alpha / 2, df1 = n1 - 1, df2 = n2 - 1)
  return(c(li, ls))
}


# t6_reject_h0_ci: checks if a baseline value (null_val) falls outside of CI
t6_reject_h0_ci <- function(ci, null_val) {
  return(null_val < ci[1] || null_val > ci[2])
}


# t6_intervals_for_diff_means: confidence interval for (mu1 - mu2)
t6_intervals_for_diff_means <- function(x1, x2, sd1, sd2, n1, n2, alpha,
                                        known_variances = FALSE, equal_variances = FALSE) {
  diff <- x1 - x2
  if (known_variances || (n1 + n2 > 30)) {
    err <- qnorm(1 - alpha / 2) * sqrt((sd1^2 / n1) + (sd2^2 / n2))
  } else if (equal_variances) {
    sp2 <- ((n1 - 1) * sd1^2 + (n2 - 1) * sd2^2) / (n1 + n2 - 2)
    err <- qt(1 - alpha / 2, df = n1 + n2 - 2) * sqrt(sp2) * sqrt((1 / n1) + (1 / n2))
  } else {
    f <- ((sd1^2 / n1 + sd2^2 / n2)^2) /
      (((sd1^2 / n1)^2 / (n1 + 1)) + ((sd2^2 / n2)^2 / (n2 + 1))) - 2
    err <- qt(1 - alpha / 2, df = f) * sqrt((sd1^2 / n1) + (sd2^2 / n2))
  }
  return(c(diff - err, diff + err))
}
###########################################################################


# CHAPTER 6 - PAGE 60
# -------------------------------------------------------------------------
# Given data:
route_A <- c(29.5, 31.3, 28.5, 29.1, 30.9)
route_B <- c(29.98, 29.3, 28.42, 34.5, 32.5, 33.3)
alpha <- 1 - 0.95       # 95% confidence level

# Sample sizes, means, and quasi-standard deviations:
n_A <- length(route_A)
X_A <- mean(route_A)
sd_A <- sd(route_A)

n_B <- length(route_B)
X_B <- mean(route_B)
sd_B <- sd(route_B)

# 1.) Check equality of variances (H_0: sigma_A^2 / sigma_B^2 = 1):
conf_int_var_ratio <- t6_intervals_for_ratio_variances(
  s1_sq = var(route_A),
  s2_sq = var(route_B), 
  n1 = n_A,
  n2 = n_B, 
  alpha = alpha
)

unequal_vars <- t6_reject_h0_ci(ci = conf_int_var_ratio, null_val = 1)

cat("95% CI for ratio of variances: [", round(conf_int_var_ratio[1], 4), ",",
    round(conf_int_var_ratio[2], 4), "]\n")
cat("Equal variances plausible?:", !unequal_vars, "\n\n")

# 2.) 95% CI for (mu_A - mu_B) assuming EQUAL variances (pooled t):
conf_int_diff_equal <- t6_intervals_for_diff_means(
  x1 = X_A, x2 = X_B,
  sd1 = sd_A, sd2 = sd_B,
  n1 = n_A, n2 = n_B,
  alpha = alpha,
  known_variances = FALSE,
  equal_variances = TRUE
)
cat("95% CI for (mu_A - mu_B) [Equal variances]: [", 
    round(conf_int_diff_equal[1], 4), ",", round(conf_int_diff_equal[2], 4), "]\n")

# 3.) 95% CI for (mu_A - mu_B) assuming UNEQUAL variances:
conf_int_diff_unequal <- t6_intervals_for_diff_means(
  x1 = X_A, x2 = X_B,
  sd1 = sd_A, sd2 = sd_B,
  n1 = n_A, n2 = n_B,
  alpha = alpha,
  known_variances = FALSE,
  equal_variances = FALSE
)
cat("95% CI for (mu_A - mu_B) [Unequal variances]: [", 
    round(conf_int_diff_unequal[1], 4), ",", 
    round(conf_int_diff_unequal[2], 4), "]\n")
