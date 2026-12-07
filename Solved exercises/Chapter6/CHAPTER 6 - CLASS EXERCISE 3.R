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


# CHAPTER 6 - PAGE 16
# -------------------------------------------------------------------------
# Given data:
mu <- 12
sigma_2 <- 16
sigma <- sqrt(sigma_2)
cutoff <- 14

############################### SECTION 1.) ###############################
# Probability that a single element X > 14
# -------------------------------------------------------------------------
# A single element is equivalent to a sample of size n = 1:
prob_single <- t6_dist_sample_mean(cutoff, mu, sigma, n = 1, 
                                   known_variance = TRUE, lower.tail = FALSE)
# Alternatively, we can use direct pnorm() (which R's built-in cumulative 
# distribution function (CDF) for the Normal distribution):
# prop_ single <- pnorm(cutoff, mean = mu, sd = sigma, lower.tail = FALSE)
cat("1.) P(X > 14) =", round(prob_single, 4), "\n")


############################### SECTION 2.) ###############################
# Probability that the sample mean X_bar > 14 for n = 9
# -------------------------------------------------------------------------
n <- 9
prob_sample_mean <- t6_dist_sample_mean(
  x_bar = cutoff,
  mu = mu,
  sd_val = sigma,
  n = n,
  known_variance = TRUE, 
  lower.tail = FALSE
)

cat("2.) P(X̅ <= 14) =", round(prob_sample_mean, 4), "\n")


############################### SECTION 3.) ###############################
# Variance of the sample mean (Var(X_bar) = sigma^2 / n): 
# -------------------------------------------------------------------------
var_sample_mean <- sigma_2 / n
cat("3.) Var(X̅) =", round(var_sample_mean, 4), "\n")


############################### SECTION 4.) ###############################
# Dispersion comparison: sample mean (X_bar) vs. population values (X)
# -------------------------------------------------------------------------
# a) Variance drops from sigma^2 = 16 to Var(X_bar) = sigma^2 / n ~ 1.7778
# b) Tail probability above 14 drops from P(X > 14) ~ 0.3085 to 
# P(X_bar > 14) ~ 0.0668 for n = 9

# Conclusion: yes, values of the sample mean are less dispersed around mu = 12
# than the individual population values

is_less_dispersed <- var_sample_mean < sigma_2

cat("4.) Variance comparison: Var(X̅) =", round(var_sample_mean, 4), 
        "vs. σ^2 =", sigma_2, "\n")
cat("    Tail probability > 14: single X =", round(prob_single, 4),
        "vs. sample mean X̅ =", round(prob_sample_mean, 4), "\n")
cat("    Conclusion: is sample mean is less disperse than population values?:",
    is_less_dispersed, "\n")




