########################### USED FUNCTIONS!!!!: ###########################
# t6_intervals_for_proportion: confidence interval for the parameter p 
# (proportion) of B(n, p)

#   I = [ p_hat +- z_(alpha/2) * sqrt((p_hat * (1 - p_hat)) / n) ]

t6_intervals_for_proportion <- function(p_hat, n, alpha) {
  err <- qnorm(1 - alpha / 2) * sqrt((p_hat * (1 - p_hat)) / n)
  return(c(p_hat - err, p_hat + err))
}
###########################################################################


# CHAPTER 6 - PAGE 23
# -------------------------------------------------------------------------
# --->>> Given data: <<<---
alpha <- 0.05

# Neighbourhood A:
n_A <- 500
p_hat_A <- 0.43

# Neighbourhood B:
n_B <- 300
p_hat_B <- 0.42

# Calculate 95% confidence intervals for each neighbourhood separately:
conf_int_A <- t6_intervals_for_proportion(p_hat = p_hat_A, 
                                          n = n_A, alpha = alpha)
conf_int_B <- t6_intervals_for_proportion(p_hat = p_hat_B, 
                                          n = n_B, alpha = alpha)

cat("95% Confidence Interval for Neighbourhood A: [", round(conf_int_A[1], 4), 
    ",", round(conf_int_A[2], 4), "]\n")
cat("95% Confidence Interval for Neighbourhood B: [", round(conf_int_B[1], 4), 
    ",", round(conf_int_B[2], 4), "]\n")
