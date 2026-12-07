########################### USED FUNCTIONS!!!!: ###########################
t6_sample_quasivariance <- function(x) {
  return(var(x))
}
###########################################################################


# CHAPTER 6 - PAGES 11-12
# -------------------------------------------------------------------------
# Define the frequency table from the sample:

scores <- c(0, 1, 2, 3, 4, 5)
n_i <- c(10, 8, 12, 9, 7, 3)

# Expand into raw sample vector x:
x_data <- rep(scores, times = n_i)
n_sample <- length(x_data)
N_population <- 1500

############################### SECTION 1.) ###############################
# Estimate proportion p of students (out of N_population) w score >= 2 
# -------------------------------------------------------------------------
# Using the sample proportion estimator:
n_gr_e_2 <- sum(n_i[scores >= 2])    # 12 + 9 + 7 + 3 = 31
p_hat <- n_gr_e_2 / n_sample

cat("1.) p̅ =",round(p_hat, 4), "\n")


############################### SECTION 2.) ###############################
# Estimate population mean mu (unbiased: sample mean)
# -------------------------------------------------------------------------
x_sample_mean <- mean(x_data)
cat("2.) X̅ =",round(x_sample_mean, 4), "\n")


############################### SECTION 3.) ###############################
# Estimate population variance sigma^2 (unbiased: quasi-variance, S^2)
# -------------------------------------------------------------------------
S_2_quasivariance <- t6_sample_quasivariance(x_data)
cat("3.) S^2 =", round(S_2_quasivariance, 4), "\n")

