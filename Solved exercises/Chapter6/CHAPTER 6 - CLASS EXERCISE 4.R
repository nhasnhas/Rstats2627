########################### USED FUNCTIONS!!!!: ###########################
# t6_dist_sample_mean: infinite distribution, simple random sampling
t6_dist_sample_mean <- function(x_bar, mu, sd_val, n, 
                                known_variance = TRUE, lower.tail = TRUE) {
  # Returns P(X_bar <= x_bar) if lower.tail = TRUE, or P(X_bar > x_bar) 
  # if lower.tail = FALSE
  if (known_variance || n >= 30) {
    return(pnorm(x_bar, mean = mu, sd = sd_val / sqrt(n), lower.tail = lower.tail))
  } else {
    t_stat <- (x_bar - mu) / (sd_val / sqrt(n))
    return(pt(t_stat, df = n - 1, lower.tail = lower.tail))
  }
}
###########################################################################


# CHAPTER 6 - PAGE 17
# -------------------------------------------------------------------------
# Given data:
n <- 16                  # sample size (n < 30)
smpl_std_dev <- 10.85    # sample standard deviation (population variance = UNKNOWN)
max_diff <- 8            # max allowed difference |X_bar - mu| <= 8

# NOTE!!: since mu is unknown, we set mu = 0, and evaluate the interval [-8, 8],
# because t_stat = ((mu + diff) - mu) / (smpl_std_dev / sqrt(n)) = 
#             = diff / (smpl_std_dev / sqrt(n)) depends only on the difference

prob_upper <- t6_dist_sample_mean(
  x_bar = max_diff,
  mu = 0,
  sd_val = smpl_std_dev,
  n = n,
  known_variance = FALSE, 
  lower.tail = TRUE
)

prob_lower <- t6_dist_sample_mean(
  x_bar = -max_diff,
  mu = 0,
  sd_val = smpl_std_dev,
  n = n,
  known_variance = FALSE,
  lower.tail = TRUE
)

# P(|X_bar - mu| <= 8) = P(-8 <= X_bar - mu <= 8)
prob_within_8 <- prob_upper - prob_lower

cat("P(|X̅ - μ| <= 8) =", round(prob_within_8, 4), "\n")




