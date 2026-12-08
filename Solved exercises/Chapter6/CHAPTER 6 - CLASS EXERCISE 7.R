########################### USED FUNCTIONS!!!!: ###########################
# t6_sample_proportion: Sample Proportion (estimates p): p_hat = n_A / n
t6_sample_proportion <- function(n_A, n) {
  # n_A: number of sample elements satisfying condition A
  # n: total sample size
  return(n_A / n)
}


# t6_intervals_for_proportion: confidence interval for the parameter p 
# (proportion) of B(n, p)

#   I = [ p_hat +- z_(alpha/2) * sqrt((p_hat * (1 - p_hat)) / n) ]

t6_intervals_for_proportion <- function(p_hat, n, alpha) {
  err <- qnorm(1 - alpha / 2) * sqrt((p_hat * (1 - p_hat)) / n)
  return(c(p_hat - err, p_hat + err))
}
###########################################################################


# CHAPTER 6 - PAGE 25
# -------------------------------------------------------------------------
# Given data:
n <- 150
n_infested <- 27
alpha <- 0.05

############################### SECTION a.) ###############################
# Point estimate of the proportion of infested fruit:
# -------------------------------------------------------------------------
p_hat <- t6_sample_proportion(n_A = n_infested, n = n)
cat("a) Estimated proportion: p̂ =", round(p_hat, 4), "\n")


############################### SECTION b.) ###############################
# 95% confidence interval for the proportion p:
# -------------------------------------------------------------------------
conf_int_prop <- t6_intervals_for_proportion(p_hat, n, alpha)
cat("b) 95% Confidence Interval: [", round(conf_int_prop[1], 4), ",", 
    round(conf_int_prop[2], 4), "]")
