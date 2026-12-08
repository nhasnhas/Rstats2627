## FORMULARY

#======================================================================================#
# DEFINITIONS, NOTATIONS & POINT ESTIMATORS 
#======================================================================================#

# Sample Size: n = length(x)
# Sample Mean (estimates mu): mean(x)

# Frequency Table Mean:
# t6_freq_table_mean: computes the sample mean from a frequency table (also
# estimates Poisson parameter lambda_hat = X_bar):
t6_freq_table_mean <- function(values, freqs) {
  return(sum(values * freqs) / sum(freqs))
}


# Sample Quasi-Variance (estimates sigma^2): var(x)  <-- R's var(x) already divides by (n - 1)
# Sample Quasi-Standard Deviation (S): sd(x)         <-- R's sd(x) already uses sqrt(var(x))
# Sample Proportion (estimates p): p_hat = n_A / n
t6_sample_proportion <- function(n_A, n) {
  # n_A: number of sample elements satisfying condition A
  # n: total sample size
  return(n_A / n)
}

#======================================================================================#
# DISTRIBUTIONS OF THE MOST COMMON STATISTICS
#======================================================================================#

# -------------------------------------------------------------------------------------#
# SAMPLE MEAN (X_bar) - INFINITE POPULATION / WITH REPLACEMENT 
# -------------------------------------------------------------------------------------#
#   KNOWN VARIANCE (sigma^2):
#     X_bar ~ N(mu, sigma / sqrt(n))
#   UNKNOWN VARIANCE (S^2):
#     SMALL SAMPLES (n < 30):  (X_bar - mu) / (S / sqrt(n)) ~ t_(n - 1)
#     BIG SAMPLES (n >= 30):   X_bar ~ N(mu, S / sqrt(n))

t6_dist_sample_mean <- function(x_bar, mu, sd_val, n, known_variance = TRUE, lower.tail = TRUE) {
  # Returns P(X_bar <= x_bar) if lower.tail = TRUE, or P(X_bar > x_bar) if lower.tail = FALSE
  if (known_variance || n >= 30) {
    return(pnorm(x_bar, mean = mu, sd = sd_val / sqrt(n), lower.tail = lower.tail))
  } else {
    t_stat <- (x_bar - mu) / (sd_val / sqrt(n))
    return(pt(t_stat, df = n - 1, lower.tail = lower.tail))
  }
}

# -------------------------------------------------------------------------------------#
# SAMPLE MEAN (X_bar) - FINITE POPULATION (N) WITHOUT REPLACEMENT
# -------------------------------------------------------------------------------------#
#   KNOWN VARIANCE:              X_bar ~ N(mu, (sigma / sqrt(n)) * sqrt((N - n) / (N - 1)))
#   UNKNOWN VARIANCE & BIG (n>=30): X_bar ~ N(mu, (S / sqrt(n)) * sqrt((N - n) / (N - 1)))

t6_dist_sample_mean_finite <- function(x_bar, mu, sd_val, n, N, lower.tail = TRUE) {
  sd_finite <- (sd_val / sqrt(n)) * sqrt((N - n) / (N - 1))
  return(pnorm(x_bar, mean = mu, sd = sd_finite, lower.tail = lower.tail))
}

# -------------------------------------------------------------------------------------#
# SAMPLING DISTRIBUTION QUASI-VARIANCE (S^2) 
# -------------------------------------------------------------------------------------#
# NOTE!!: this is to be used when we already know the value of sigma^2, and 
# want to find the probability that a random sample produces a quasi-variance
# S^2 above or below some threshold

#   ((n - 1) * S^2) / sigma^2 ~ Chi^2_(n - 1)

t6_prob_sample_quasivariance <- function(s2_val, sigma2, n, lower.tail = TRUE) {
  # Returns P(S^2 <= s2_val) if lower.tail = TRUE, or P(S^2 > s2_val) if lower.tail = FALSE
  chi_stat <- ((n - 1) * s2_val) / sigma2
  return(pchisq(chi_stat, df = n - 1, lower.tail = lower.tail))
}

# -------------------------------------------------------------------------------------#
# SAMPLE QUASI-VARIANCE (S^2) (POINT ESTIMATION)
# -------------------------------------------------------------------------------------#
# NOTE!!: this will bee used when we have a raw sample data x, and sigma^2 is
# unknown. The built in function var(x) computes the sample quasi-variance S^2,
# which is the point estimate for sigma^2

t6_sample_quasivariance <- function(x) {
  return(var(x))
}

# -------------------------------------------------------------------------------------#
# SAMPLE PROPORTION (p_hat) - BIG SAMPLES (n > 30) (Page 14)
# -------------------------------------------------------------------------------------#
#   p_hat ~ N(p, sqrt((p * (1 - p)) / n))

t6_dist_sample_proportion <- function(p_val, p, n, lower.tail = TRUE) {
  sd_prop <- sqrt((p * (1 - p)) / n)
  return(pnorm(p_val, mean = p, sd = sd_prop, lower.tail = lower.tail))
}


#======================================================================================#
# CONFIDENCE INTERVALS
#======================================================================================#
# Confidence Level = 1 - alpha   |   Significance Level = alpha

# -------------------------------------------------------------------------------------#
# CONFIDENCE INTERVAL FOR THE MEAN OF A NORMAL DISTRIBUTION N(mu, sigma)
# -------------------------------------------------------------------------------------#
#   KNOWN VARIANCE:
#     I = [ x_bar +- z_(alpha/2) * (sigma / sqrt(n)) ]
#   UNKNOWN VARIANCE:
#     BIG SAMPLES (n > 30):
#       I = [ x_bar +- z_(alpha/2) * (s / sqrt(n)) ]
#     SMALL SAMPLES (n <= 30):
#       I = [ x_bar +- t_(alpha/2, n-1) * (s / sqrt(n)) ]

t6_intervals_for_mean_normal_distribution <- function(x_bar, sd_val, n, alpha, known_variance = FALSE) {
  if (known_variance || n > 30) {
    err <- qnorm(1 - alpha / 2) * (sd_val / sqrt(n))
  } else {
    err <- qt(1 - alpha / 2, df = n - 1) * (sd_val / sqrt(n))
  }
  return(c(x_bar - err, x_bar + err))
}

# ^^^ HELPER FUNCTION:
# t6_sample_size_mean: minimum sample size n required to estimate a normal
# population mean with margin of error E and significance level alpha
t6_sample_size_mean <- function(sigma, E, alpha) {
  n_required <- ((qnorm(1 - alpha / 2) * sigma) / E)^2
  return(ceiling(n_required))
}

# -------------------------------------------------------------------------------------#
# CONFIDENCE INTERVAL FOR THE VARIANCE (sigma^2) OF A NORMAL DISTRIBUTION 
# -------------------------------------------------------------------------------------#
#   I = [ ((n - 1) * s^2) / chi^2_(alpha/2, n-1) , ((n - 1) * s^2) / chi^2_(1 - alpha/2, n-1) ]

t6_intervals_for_variance_normal_distribution <- function(s2, n, alpha) {
  num <- (n - 1) * s2
  li <- num / qchisq(1 - alpha / 2, df = n - 1)
  ls <- num / qchisq(alpha / 2, df = n - 1)
  return(c(li, ls))
}

# -------------------------------------------------------------------------------------#
# CONFIDENCE INTERVAL FOR THE PARAMETER p (PROPORTION) OF B(n, p) 
# -------------------------------------------------------------------------------------#
#   I = [ p_hat +- z_(alpha/2) * sqrt((p_hat * (1 - p_hat)) / n) ]

t6_intervals_for_proportion <- function(p_hat, n, alpha) {
  err <- qnorm(1 - alpha / 2) * sqrt((p_hat * (1 - p_hat)) / n)
  return(c(p_hat - err, p_hat + err))
}

# -------------------------------------------------------------------------------------#
# CONFIDENCE INTERVAL FOR THE DIFFERENCE OF MEANS (mu1 - mu2) 
# -------------------------------------------------------------------------------------#
#   KNOWN VARIANCES:
#     I = [ (x1 - x2) +- z_(alpha/2) * sqrt(sigma1^2 / n1 + sigma2^2 / n2) ]
#   UNKNOWN VARIANCES:
#     BIG SAMPLES (n1 + n2 > 30 and n1 ~ n2):
#       I = [ (x1 - x2) +- z_(alpha/2) * sqrt(s1^2 / n1 + s2^2 / n2) ]
#     SMALL SAMPLES (n1 + n2 <= 30 and n1 ~ n2):
#       EQUAL VARIANCES (sigma1^2 = sigma2^2):
#         sp^2 = ((n1 - 1)*s1^2 + (n2 - 1)*s2^2) / (n1 + n2 - 2)
#         I = [ (x1 - x2) +- t_(alpha/2, n1+n2-2) * sp * sqrt(1/n1 + 1/n2) ]
#       DIFFERENT VARIANCES (sigma1^2 != sigma2^2) [Welch]:
#         f = ((s1^2/n1 + s2^2/n2)^2) / ( ((s1^2/n1)^2 / (n1 + 1)) + ((s2^2/n2)^2 / (n2 + 1)) ) - 2
#         I = [ (x1 - x2) +- t_(alpha/2, f) * sqrt(s1^2 / n1 + s2^2 / n2) ]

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

# -------------------------------------------------------------------------------------#
# CONFIDENCE INTERVAL FOR THE RATIO OF VARIANCES (sigma1^2 / sigma2^2) 
# -------------------------------------------------------------------------------------#
#   I = [ (s1^2 / s2^2) / F_(alpha/2; n1-1, n2-1) , (s1^2 / s2^2) / F_(1 - alpha/2; n1-1, n2-1) ]

t6_intervals_for_ratio_variances <- function(s1_sq, s2_sq, n1, n2, alpha) {
  ratio <- s1_sq / s2_sq
  li <- ratio / qf(1 - alpha / 2, df1 = n1 - 1, df2 = n2 - 1)
  ls <- ratio / qf(alpha / 2, df1 = n1 - 1, df2 = n2 - 1)
  return(c(li, ls))
}

# -------------------------------------------------------------------------------------#
# CONFIDENCE INTERVAL FOR THE DIFFERENCE OF PROPORTIONS (p1 - p2) 
# -------------------------------------------------------------------------------------#
#   BIG SAMPLES (n1 + n2 > 30 and n1 ~ n2):
#   I = [ (p1_hat - p2_hat) +- z_(alpha/2) * sqrt(p1_hat*(1-p1_hat)/n1 + p2_hat*(1-p2_hat)/n2) ]

t6_intervals_for_diff_proportions <- function(p1_hat, p2_hat, n1, n2, alpha) {
  err <- qnorm(1 - alpha / 2) * sqrt((p1_hat * (1 - p1_hat)) / n1 + (p2_hat * (1 - p2_hat)) / n2)
  return(c((p1_hat - p2_hat) - err, (p1_hat - p2_hat) + err))
}

# -------------------------------------------------------------------------------------#
# IS A CONFIDENCE INTERVAL BIASED?
# -------------------------------------------------------------------------------------#
# t6_reject_h0_ci: checks if a baseline/no-effect value (null_val) falls
# outside a confidence interval [lower, upper].
#   null_val: baseline value to test against (e.g., 0.5 for a fair coin,
#             or 0 for no difference).
# Returns TRUE if null_val is outside the interval (reject H0), else FALSE.
t6_reject_h0_ci <- function(ci, null_val) {
  return(null_val < ci[1] || null_val > ci[2])
}


#======================================================================================#
#HYPOTHESIS TESTING - BY HAND vs. BUILT-IN R TESTS
#======================================================================================#
# Decision Rules:
# - By p-value: If p_value <= alpha -> REJECT H0 | If p_value > alpha -> ACCEPT H0
# - By Critical Region: Check if test statistic falls in the rejection region for Ha:
#     "two.sided" (Ha: !=) | "less" (Ha: <) | "greater" (Ha: >)

# -------------------------------------------------------------------------------------#
# TEST FOR THE MEAN (mu) OF A NORMAL DISTRIBUTION N(mu, sigma) 
# -------------------------------------------------------------------------------------#
#   KNOWN VARIANCE:          Z = (x_bar - mu0) / (sigma / sqrt(n))
#   UNKNOWN VARIANCE:
#     BIG SAMPLES (n > 30):  Z = (x_bar - mu0) / (s / sqrt(n))
#     SMALL SAMPLES (n <= 30): T = (x_bar - mu0) / (s / sqrt(n))  ~ t_(n-1)
#
#   Built-in R function (when given raw vector x and unknown variance):
#     t.test(x, mu = mu0, alternative = "two.sided", conf.level = 1 - alpha)

t6_test_mean <- function(x_bar, mu0, sd_val, n, alpha = 0.05,
                         alternative = "two.sided", known_variance = FALSE) {
  stat <- (x_bar - mu0) / (sd_val / sqrt(n))
  if (known_variance || n > 30) {
    p_val <- switch(alternative,
                    "two.sided" = 2 * (1 - pnorm(abs(stat))),
                    "less"      = pnorm(stat),
                    "greater"   = 1 - pnorm(stat))
    crit <- switch(alternative,
                   "two.sided" = c(-qnorm(1 - alpha / 2), qnorm(1 - alpha / 2)),
                   "less"      = -qnorm(1 - alpha),
                   "greater"   = qnorm(1 - alpha))
  } else {
    p_val <- switch(alternative,
                    "two.sided" = 2 * (1 - pt(abs(stat), df = n - 1)),
                    "less"      = pt(stat, df = n - 1),
                    "greater"   = 1 - pt(stat, df = n - 1))
    crit <- switch(alternative,
                   "two.sided" = c(-qt(1 - alpha / 2, df = n - 1), qt(1 - alpha / 2, df = n - 1)),
                   "less"      = -qt(1 - alpha, df = n - 1),
                   "greater"   = qt(1 - alpha, df = n - 1))
  }
  return(list(stat = stat, critical_values = crit, p_value = p_val,
              decision = ifelse(p_val <= alpha, "Reject H0", "Accept H0")))
}

# -------------------------------------------------------------------------------------#
# TEST FOR THE VARIANCE (sigma^2) OF A NORMAL DISTRIBUTION
# -------------------------------------------------------------------------------------#
#   Chi2 = ((n - 1) * s^2) / sigma0^2  ~ Chi^2_(n-1)

t6_test_variance <- function(s2, sigma0_sq, n, alpha = 0.05, alternative = "two.sided") {
  stat <- ((n - 1) * s2) / sigma0_sq
  p_val <- switch(alternative,
                  "two.sided" = 2 * min(pchisq(stat, df = n - 1), 1 - pchisq(stat, df = n - 1)),
                  "less"      = pchisq(stat, df = n - 1),
                  "greater"   = 1 - pchisq(stat, df = n - 1))
  crit <- switch(alternative,
                 "two.sided" = c(qchisq(alpha / 2, df = n - 1), qchisq(1 - alpha / 2, df = n - 1)),
                 "less"      = qchisq(alpha, df = n - 1),
                 "greater"   = qchisq(1 - alpha, df = n - 1))
  return(list(stat = stat, critical_values = crit, p_value = p_val,
              decision = ifelse(p_val <= alpha, "Reject H0", "Accept H0")))
}

# -------------------------------------------------------------------------------------#
# TEST FOR THE PARAMETER p (PROPORTION) OF B(n, p)
# -------------------------------------------------------------------------------------#
#   Z = (p_hat - p0) / sqrt((p_hat * (1 - p_hat)) / n)
#
#   Built-in R function (exact Binomial test for small samples like coin flips):
#     binom.test(x_successes, n, p = p0, alternative = "greater", conf.level = 1 - alpha)

t6_test_proportion <- function(p_hat, p0, n, alpha = 0.05, alternative = "two.sided") {
  stat <- (p_hat - p0) / sqrt((p_hat * (1 - p_hat)) / n)
  p_val <- switch(alternative,
                  "two.sided" = 2 * (1 - pnorm(abs(stat))),
                  "less"      = pnorm(stat),
                  "greater"   = 1 - pnorm(stat))
  crit <- switch(alternative,
                 "two.sided" = c(-qnorm(1 - alpha / 2), qnorm(1 - alpha / 2)),
                 "less"      = -qnorm(1 - alpha),
                 "greater"   = qnorm(1 - alpha))
  return(list(stat = stat, critical_values = crit, p_value = p_val,
              decision = ifelse(p_val <= alpha, "Reject H0", "Accept H0")))
}

# -------------------------------------------------------------------------------------#
# HYPOTHESIS TESTING: PROPORTION p (Binomial / Exact)
# -------------------------------------------------------------------------------------#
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

# -------------------------------------------------------------------------------------#
# TEST FOR THE EQUALITY OF MEANS (mu1 = mu2) 
# -------------------------------------------------------------------------------------#
#   KNOWN VARIANCES:         Z = (x1 - x2) / sqrt(sigma1^2/n1 + sigma2^2/n2)
#   UNKNOWN VARIANCES:
#     BIG (n1 + n2 > 30):    Z = (x1 - x2) / sqrt(s1^2/n1 + s2^2/n2)
#     SMALL (n1 + n2 <= 30):
#       EQUAL VARIANCES:     T = (x1 - x2) / (sp * sqrt(1/n1 + 1/n2)), df = n1 + n2 - 2
#       DIFFERENT VARIANCES: T = (x1 - x2) / sqrt(s1^2/n1 + s2^2/n2), df = f (Welch)
#
#   Built-in R function (when given raw vectors x1, x2):
#     t.test(x1, x2, var.equal = TRUE, alternative = "less", conf.level = 1 - alpha)
#     t.test(before, after, paired = TRUE, alternative = "two.sided") # For paired samples

t6_test_diff_means <- function(x1, x2, sd1, sd2, n1, n2, alpha = 0.05,
                               alternative = "two.sided", known_variances = FALSE, equal_variances = FALSE) {
  if (known_variances || (n1 + n2 > 30)) {
    stat <- (x1 - x2) / sqrt((sd1^2 / n1) + (sd2^2 / n2))
    p_val <- switch(alternative,
                    "two.sided" = 2 * (1 - pnorm(abs(stat))),
                    "less"      = pnorm(stat),
                    "greater"   = 1 - pnorm(stat))
    crit <- switch(alternative,
                   "two.sided" = c(-qnorm(1 - alpha / 2), qnorm(1 - alpha / 2)),
                   "less"      = -qnorm(1 - alpha),
                   "greater"   = qnorm(1 - alpha))
  } else if (equal_variances) {
    sp2 <- ((n1 - 1) * sd1^2 + (n2 - 1) * sd2^2) / (n1 + n2 - 2)
    df <- n1 + n2 - 2
    stat <- (x1 - x2) / (sqrt(sp2) * sqrt((1 / n1) + (1 / n2)))
    p_val <- switch(alternative,
                    "two.sided" = 2 * (1 - pt(abs(stat), df = df)),
                    "less"      = pt(stat, df = df),
                    "greater"   = 1 - pt(stat, df = df))
    crit <- switch(alternative,
                   "two.sided" = c(-qt(1 - alpha / 2, df = df), qt(1 - alpha / 2, df = df)),
                   "less"      = -qt(1 - alpha, df = df),
                   "greater"   = qt(1 - alpha, df = df))
  } else {
    f <- ((sd1^2 / n1 + sd2^2 / n2)^2) /
      (((sd1^2 / n1)^2 / (n1 + 1)) + ((sd2^2 / n2)^2 / (n2 + 1))) - 2
    stat <- (x1 - x2) / sqrt((sd1^2 / n1) + (sd2^2 / n2))
    p_val <- switch(alternative,
                    "two.sided" = 2 * (1 - pt(abs(stat), df = f)),
                    "less"      = pt(stat, df = f),
                    "greater"   = 1 - pt(stat, df = f))
    crit <- switch(alternative,
                   "two.sided" = c(-qt(1 - alpha / 2, df = f), qt(1 - alpha / 2, df = f)),
                   "less"      = -qt(1 - alpha, df = f),
                   "greater"   = qt(1 - alpha, df = f))
  }
  return(list(stat = stat, critical_values = crit, p_value = p_val,
              decision = ifelse(p_val <= alpha, "Reject H0", "Accept H0")))
}

# -------------------------------------------------------------------------------------#
# TEST FOR THE EQUALITY OF VARIANCES (sigma1^2 = sigma2^2) 
# -------------------------------------------------------------------------------------#
#   F = s1^2 / s2^2  ~ F_(n1-1, n2-1)
#
#   Built-in R function (when given raw vectors x1, x2):
#     var.test(x1, x2, alternative = "two.sided", conf.level = 1 - alpha)

t6_test_ratio_variances <- function(s1_sq, s2_sq, n1, n2, alpha = 0.05, alternative = "two.sided") {
  stat <- s1_sq / s2_sq
  df1 <- n1 - 1; df2 <- n2 - 1
  p_val <- switch(alternative,
                  "two.sided" = 2 * min(pf(stat, df1, df2), 1 - pf(stat, df1, df2)),
                  "less"      = pf(stat, df1, df2),
                  "greater"   = 1 - pf(stat, df1, df2))
  crit <- switch(alternative,
                 "two.sided" = c(qf(alpha / 2, df1, df2), qf(1 - alpha / 2, df1, df2)),
                 "less"      = qf(alpha, df1, df2),
                 "greater"   = qf(1 - alpha, df1, df2))
  return(list(stat = stat, critical_values = crit, p_value = p_val,
              decision = ifelse(p_val <= alpha, "Reject H0", "Accept H0")))
}

# -------------------------------------------------------------------------------------#
# TEST FOR THE EQUALITY OF PROPORTIONS (p1 = p2) 
# -------------------------------------------------------------------------------------#
#   E = (p1_hat - p2_hat) / sqrt(p1_hat*(1 - p1_hat)/n1 + p2_hat*(1 - p2_hat)/n2)

t6_test_diff_proportions <- function(p1_hat, p2_hat, n1, n2, alpha = 0.05, alternative = "two.sided") {
  stat <- (p1_hat - p2_hat) / sqrt((p1_hat * (1 - p1_hat)) / n1 + (p2_hat * (1 - p2_hat)) / n2)
  p_val <- switch(alternative,
                  "two.sided" = 2 * (1 - pnorm(abs(stat))),
                  "less"      = pnorm(stat),
                  "greater"   = 1 - pnorm(stat))
  crit <- switch(alternative,
                 "two.sided" = c(-qnorm(1 - alpha / 2), qnorm(1 - alpha / 2)),
                 "less"      = -qnorm(1 - alpha),
                 "greater"   = qnorm(1 - alpha))
  return(list(stat = stat, critical_values = crit, p_value = p_val,
              decision = ifelse(p_val <= alpha, "Reject H0", "Accept H0")))
}

# -------------------------------------------------------------------------------------#
# NON-PARAMETRIC CHI-SQUARE TESTS 
# -------------------------------------------------------------------------------------#
# --> AUTOMATIC TAIL-GROUPING HELPER FOR GOODNESS-OF-FIT:
# t6_goodness_of_fit_group_classes: merges adjacent tail clase whose expected
# frequency e_i = n * p_i is less than min_exp (= 5 by default) before running a
# Goodness of Fit test
t6_goodness_of_fit_group_classes <- function(obs, probs, min_exp = 5) {
  n <- sum(obs)
  # Merge from the right tail inward while the last class has e_i < min_exp
  while(length(obs) > 1 && (n * probs[length(probs)]) < min_exp) {
    k <- length(obs)
    obs[k - 1] <- obs[k - 1] + obs[k]
    probs[k - 1] <- probs[k - 1] + probs[k]
    obs <- obs[-k]
    probs <- probs[-k]
  }
  
  # Merge from the left tail inward if the first class has e_i < min_exp
  while(length(obs) > 1 && (n * probs[1]) < min_exp) {
    obs[2] <- obs[1] + obs[2]
    probs[2] <- probs[1] + probs[2]
    obs <- obs[-1]
    probs <- probs[-1]
  }
  
  return(list(obs = obs, probs = probs))
}

# 1. GOODNESS OF FIT (Pages 67-70):
#    - Combine adjacent classes if expected frequency e_i = n * p_i < 5.
#    - df = k - m - 1  (k = final classes, m = parameters estimated from sample: 0, 1 for Poisson, 2 for Normal)
t6_test_goodness_of_fit <- function(obs, probs, m_estimated = 0, alpha = 0.05) {
  n <- sum(obs)
  exp_freq <- n * probs
  stat <- sum((obs - exp_freq)^2 / exp_freq)
  df <- length(obs) - m_estimated - 1
  crit <- qchisq(1 - alpha, df = df)
  p_val <- 1 - pchisq(stat, df = df)
  return(list(expected = exp_freq, stat = stat, critical_value = crit, p_value = p_val,
              decision = ifelse(p_val <= alpha, "Reject H0", "Accept H0")))
}

# Helper: merges adjacent classes so all expected frequencies >= 5
t6_merge_low_expected <- function(obs, probs) {
  probs <- probs / sum(probs)  # <-- Rescales probs so they always sum to 1
  n <- sum(obs)
  exp_f <- n * probs
  
  while (length(exp_f) > 1 && any(exp_f < 5)) {
    idx <- tail(which(exp_f < 5), 1)
    if (idx == length(exp_f)) {
      obs[idx - 1]   <- obs[idx - 1] + obs[idx]
      probs[idx - 1] <- probs[idx - 1] + probs[idx]
      obs   <- obs[-idx]
      probs <- probs[-idx]
    } else {
      obs[idx + 1]   <- obs[idx] + obs[idx + 1]
      probs[idx + 1] <- probs[idx] + probs[idx + 1]
      obs   <- obs[-idx]
      probs <- probs[-idx]
    }
    exp_f <- n * probs
  }
  return(list(obs = obs, probs = probs, expected = exp_f))
}

# 2. CONTINGENCY TABLE / INDEPENDENCE TEST (Pages 71-76):
#    t6_test_independence: runs Chi-Square independence test on a contingency table,
#    checks if all expected frequencies e_ij >= 5, and returns the critical value,
#    p-value, and decision.
t6_test_independence <- function(matrix_table, alpha = 0.05) {
  res <- suppressWarnings(chisq.test(matrix_table))
  df <- as.numeric(res$parameter)
  crit <- qchisq(1 - alpha, df = df)
  p_val <- res$p.value
  return(list(
    expected = res$expected,
    valid_expected = all(res$expected >= 5),
    stat = as.numeric(res$statistic),
    df = df,
    critical_value = crit,
    p_value = p_val,
    decision = ifelse(p_val <= alpha, "Reject H0", "Accept H0")
  ))
}

# -------------------------------------------------------------------------------------#
# 1. POISSON GOODNESS OF FIT (Pages 65, 68-69)
#    x: values (e.g., 0:6); open_last = TRUE if the last value means "x_max or more"
#    lambda: leave NULL to estimate from sample (m = 1), or pass a number if given (m = 0)
# -------------------------------------------------------------------------------------#
t6_fit_poisson <- function(x, obs, lambda = NULL, open_last = TRUE, alpha = 0.05) {
  n <- sum(obs)
  if (is.null(lambda)) {
    lambda <- sum(x * obs) / n
    m <- 1
  } else {
    m <- 0
  }
  
  k_init <- length(x)
  if (open_last) {
    probs <- c(dpois(x[-k_init], lambda), 1 - ppois(x[k_init] - 1, lambda))
  } else {
    probs <- dpois(x, lambda)
  }
  
  merged <- .merge_low_expected(obs, probs)
  df     <- length(merged$obs) - m - 1
  stat   <- sum((merged$obs - merged$expected)^2 / merged$expected)
  crit   <- qchisq(1 - alpha, df = df)
  p_val  <- 1 - pchisq(stat, df = df)
  
  return(list(lambda = lambda, df = df, obs_merged = merged$obs,
              expected = round(merged$expected, 4), stat = stat,
              critical_value = crit, p_value = p_val,
              decision = ifelse(p_val <= alpha, "Reject H0", "Accept H0")))
}

# -------------------------------------------------------------------------------------#
# 2. BINOMIAL GOODNESS OF FIT (Page 65: B(N, p) with N known)
#    x: successes (usually 0:N); N: number of trials
#    p: leave NULL to estimate p_hat = mean(x)/N (m = 1), or pass a number if given (m = 0)
# -------------------------------------------------------------------------------------#
t6_fit_binomial <- function(x, obs, N, p = NULL, alpha = 0.05) {
  n <- sum(obs)
  if (is.null(p)) {
    p <- sum(x * obs) / (n * N)
    m <- 1
  } else {
    m <- 0
  }
  
  probs  <- dbinom(x, size = N, prob = p)
  merged <- .merge_low_expected(obs, probs)
  df     <- length(merged$obs) - m - 1
  stat   <- sum((merged$obs - merged$expected)^2 / merged$expected)
  crit   <- qchisq(1 - alpha, df = df)
  p_val  <- 1 - pchisq(stat, df = df)
  
  return(list(p_hat = p, df = df, obs_merged = merged$obs,
              expected = round(merged$expected, 4), stat = stat,
              critical_value = crit, p_value = p_val,
              decision = ifelse(p_val <= alpha, "Reject H0", "Accept H0")))
}

# -------------------------------------------------------------------------------------#
# 3. NORMAL GOODNESS OF FIT FOR GROUPED INTERVALS (Pages 65, 68, 70)
#    breaks: interval endpoints (e.g., seq(0, 100, by = 10))
#    mean, sd: leave NULL to estimate from interval midpoints (m = 2), or pass values (m = 0)
#    open_tails: TRUE sets first interval to (-Inf, b2] and last to (b_k, +Inf) so probs sum to 1
# -------------------------------------------------------------------------------------#
t6_fit_normal <- function(x, obs, mean = NULL, sd = NULL, open_tails = TRUE, alpha = 0.05) {
  n <- sum(obs)
  m <- 0
  
  if (is.null(mean)) {
    mean <- sum(x * obs) / n
    m <- m + 1
  }
  if (is.null(sd)) {
    # Sample quasi-standard deviation S
    sd <- sqrt(sum(obs * (x - mean)^2) / (n - 1))
    m <- m + 1
  }
  
  # Reconstruct interval endpoints (breaks) halfway between adjacent x values
  k <- length(x)
  inner_breaks <- (x[-k] + x[-1]) / 2
  left_bound   <- x[1] - (x[2] - x[1]) / 2
  right_bound  <- x[k] + (x[k] - x[k - 1]) / 2
  b <- c(left_bound, inner_breaks, right_bound)
  
  if (open_tails) {
    b[1] <- -Inf
    b[length(b)] <- Inf
  }
  
  probs  <- diff(pnorm(b, mean = mean, sd = sd))
  merged <- .merge_low_expected(obs, probs)
  df     <- length(merged$obs) - m - 1
  stat   <- sum((merged$obs - merged$expected)^2 / merged$expected)
  crit   <- qchisq(1 - alpha, df = df)
  p_val  <- 1 - pchisq(stat, df = df)
  
  return(list(mean = mean, sd = sd, df = df, obs_merged = merged$obs,
              expected = round(merged$expected, 4), stat = stat,
              critical_value = crit, p_value = p_val,
              decision = ifelse(p_val <= alpha, "Reject H0", "Accept H0")))
}

# 2. CONTINGENCY TABLE / INDEPENDENCE TEST (Pages 71-76):
#    - Built-in R function (does everything automatically):
#      res <- chisq.test(matrix_table)
#      res$expected   # Expected counts (check that e_ij >= 5)
#      res$statistic  # Chi-square test statistic
#      res$p.value    # p-value (if <= alpha, reject H0 of independence)

# --- CHI-SQUARE DECISION CHEAT SHEET ---
# 1. Get observed statistic & p-value from test object:
# chi_obs <- res$statistic
# p_val   <- res$p.value

# 2. Get critical value for significance level alpha (e.g., 0.05):
# chi_crit <- qchisq(1 - alpha, df = res$parameter)

# 3. Decision Rules (both always give the exact same result):
#    - Critical Value method: If chi_obs > chi_crit -> Reject H0 | Otherwise -> Accept H0
#    - p-value method:        If p_val <= alpha     -> Reject H0 | Otherwise -> Accept H0
