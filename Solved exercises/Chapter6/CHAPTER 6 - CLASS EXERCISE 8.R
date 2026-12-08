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

###########################################################################


# CHAPTER 6 - PAGE 29
# -------------------------------------------------------------------------
# Given data (for the same 7 children):
temp_before <- c(39.3, 39.7, 39.9, 40.0, 38.9, 39.7, 39.3)
temp_after <- c(38.1, 38.0, 38.3, 37.9, 38.7, 38.3, 37.0)
alpha <- 0.10

# Compute paired differences (after - before):
diff_temp <- temp_after - temp_before
n <- length(diff_temp)

# Apply single-mean confidence interval to the differences (unknown variance,
#                                                             n = 7 <= 30)
conf_int_paired <- t6_intervals_for_mean_normal_distribution(
  x_bar = mean(diff_temp),
  sd_val = sd(diff_temp),
  n = n,
  alpha = alpha,
  known_variance = FALSE
)

cat("90% Confidence Interval for mean difference (after - before): [", 
    round(conf_int_paired[1], 4), ",", round(conf_int_paired[2], 4), "]\n")
