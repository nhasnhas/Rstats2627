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


# CHAPTER 6 - PAGES 15
# -------------------------------------------------------------------------
# Given data:
mu <- 6          # Population mean (months)
sigma <- 2       # Known population standard deviation (months)
n <- 25          # Simple Random Sample size
x_bar <- 6.3     # Target Sample Mean ("at almost 6.3 months", X̅ = 6.3)

# Calculate P(X̅ <= 6.3):
prob <- t6_dist_sample_mean(
  x_bar, 
  mu, 
  sd_val = sigma,
  n,
  known_variance = TRUE,    # The problem statement gives you the true 
                            # population standard deviation directly ("a standard 
                            # deviation of 2 months"), rather than a sample 
                            # standard deviation $s$ calculated from a small group.
  lower.tail = TRUE   # sample average is, AT LEAST, 6.3 months
)

cat("P(X̅ <= 6.3) =", round(prob, 4), "\n")

