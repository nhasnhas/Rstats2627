## THEORY/FORMULAS -- CHAPTER 5 DISCRETE RANDOM VARIABLES

# Probability Function: f(x) = P(X = x)
# Distribution Function: F(x) = P(X <= x)

#======================================================================================#

# Interval Probabilities (Slide 12):
# Note: F(x-) means the value of F(x) just BEFORE x (excluding x).
# Example: If F(x) = 1/9 for 0<=x<2 and 4/9 for 2<=x<3, then F(2) = 4/9 and F(2-) = 1/9.
#
# P((a,b))  ->  ----](----)[----  ->  F(b-) - F(a)
# P([a,b))  ->  ----)[----)[----  ->  F(b-) - F(a-)
# P([a,b])  ->  ----)[----](----  ->  F(b)  - F(a-)
# P((a,b])  ->  ----](----](----  ->  F(b)  - F(a)


# General Mean, Variance, and Standard Deviation for any discrete table
t5d_general_mean <- function(x, prob) {
  # prob: vector of probabilities f(x) (e.g., c(0.25, 0.5, 0.25))
  return(sum(x * prob))
}

t5d_general_variance <- function(x, prob) {
  mu <- sum(x * prob)
  return(sum((x^2) * prob) - mu^2)
}

t5d_general_sd <- function(x, prob) {
  return(sqrt(t5d_general_variance(x, prob)))
}

#======================================================================================#

# Uniform Distribution  X -> U(a,b)
# When: All k outcomes {x_1, ..., x_k} are equally probable (e.g., rolling a dice)

#--------------------------------------------------------------------------------------#

t5d_uniform_probability <- function(N_possible_outcomes) {
  # P(X = x_i) = 1/k
  return(1 / N_possible_outcomes)
}

#--------------------------------------------------------------------------------------#

t5d_uniform_mean <- function(X) {
  # X: numeric vector with all possible values of xi 
  k <- length(X)
  return(sum(X) * (1 / k))
}
  
#--------------------------------------------------------------------------------------#

t5d_uniform_variance <- function(X) {
  # X: numeric vector with all possible values of xi
  k <- length(X)
  mu <- t5d_uniform_mean(X)
  return(sum((X - mu)^2) * (1 / k))
}

#======================================================================================#

# Bernoulli Distribution  X -> Bernoulli(p,q)
# When: Single trial with only two complementary outcomes: Success A (1) or Failure (0).
# p = P(A), q = 1 - p = P(not A)

#--------------------------------------------------------------------------------------#

t5d_bernoulli_prob <- function(x, p) {
  # x: 1 for success, 0 for failure
  q <- 1 - p
  if (x == 1) return(p)
  if (x == 0) return(q)
}

#--------------------------------------------------------------------------------------#

t5d_bernoulli_mean <- function(p) {
  return(p)
}

#--------------------------------------------------------------------------------------#

t5d_bernoulli_variance <- function(p) {
  q <- 1 - p
  return(p * q)
}

#======================================================================================#

# Binomial Distribution  X -> B(n,p)
# When: Repeating the same independent Bernoulli trial 'n' times.
# X = number of successes in 'n' trials. Range: {0, 1, ..., n}
# n: number of trials
# p: probability of success on a single trial

#--------------------------------------------------------------------------------------#

# Manual Formula: P(X = x) = choose(n, x) * p^x * (1-p)^(n-x)
t5d_binomial_prob_manual <- function(x, n, p) {
  q <- 1 - p
  return(choose(n, x) * (p^x) * (q^(n - x)))
}

# Built-in R Functions for Binomial:
# dbinom(x, size = n, prob = p) -> Exact probability: P(X = x)
# pbinom(x, size = n, prob = p) -> Cumulative probability: P(X <= x)  [i.e. F(x)]
# Note: For P(X > x), use: 1 - pbinom(x, size = n, prob = p)
# Note: For P(X >= x), use: 1 - pbinom(x - 1, size = n, prob = p)

#--------------------------------------------------------------------------------------#

t5d_binomial_mean <- function(n, p) {
  # mu = n * p
  return(n * p)
}

#--------------------------------------------------------------------------------------#

t5d_binomial_variance <- function(n, p) {
  # sigma^2 = n * p * q
  q <- 1 - p
  return(n * p * q)
}

t5d_binomial_sd <- function(n, p) {
  return(sqrt(t5d_binomial_variance(n, p)))
}

#======================================================================================#

# Geometric (or Pascal) Distribution  
# When: Successive independent Bernoulli trials until the FIRST success occurs.
# X = "Position (trial number) of the first occurrence of event A". Range: {1, 2, 3, ...}
# k: trial number where the first success occurs (k >= 1)
# p: probability of success on each trial

#--------------------------------------------------------------------------------------#

# Manual Formula: P(X = k) = q^(k - 1) * p
t5d_geometric_prob_manual <- function(k, p) {
  q <- 1 - p
  return((q^(k - 1)) * p)
}

# WARNING FOR BUILT-IN R FUNCTIONS (dgeom / pgeom):
# R defines Geometric as the number of FAILURES before the first success (k - 1),
# whereas in class we have seen that it defines X as the POSITION of the first success (k).
# Therefore, in R you MUST put (k - 1):
# dgeom(k - 1, prob = p) -> P(X = k)  (First success is on trial k)
# pgeom(k - 1, prob = p) -> P(X <= k) (First success occurs on or before trial k)

#--------------------------------------------------------------------------------------#

t5d_geometric_mean <- function(p) {
  # mu = 1 / p
  return(1 / p)
}

#--------------------------------------------------------------------------------------#

t5d_geometric_variance <- function(p) {
  # V(X) = q / p^2
  q <- 1 - p
  return(q / (p^2))
}

t5d_geometric_sd <- function(p) {
  # sigma = sqrt(q) / p
  q <- 1 - p
  return(sqrt(q) / p)
}

#======================================================================================#

# Poisson Distribution  X -> P(lambda)
# When: Number of discrete events occurring in a fixed interval of time or space.
# Range: {0, 1, 2, ..., infinity}
# lambda: average number of occurrences per unit of time/space

#--------------------------------------------------------------------------------------#

# Manual Formula: P(X = x) = (e^(-lambda) * lambda^x) / x!
t5d_poisson_prob_manual <- function(x, lambda) {
  return((exp(-lambda) * (lambda^x)) / factorial(x))
}

# Built-in R Functions for Poisson:
# dpois(x, lambda) -> Exact probability: P(X = x)
# ppois(x, lambda) -> Cumulative probability: P(X <= x)  [i.e. F(x)]
# Note: For "fewer than x" P(X < x), use: ppois(x - 1, lambda)
# Note: For "more than x" P(X > x), use: 1 - ppois(x, lambda)

#--------------------------------------------------------------------------------------#

t5d_poisson_mean <- function(lambda) {
  # mu = lambda
  return(lambda)
}

#--------------------------------------------------------------------------------------#

t5d_poisson_variance <- function(lambda) {
  # sigma^2 = lambda
  return(lambda)
}

t5d_poisson_sd <- function(lambda) {
  return(sqrt(lambda))
}

#======================================================================================#
# APPROXIMATIONS TO THE BINOMIAL DISTRIBUTION 
#======================================================================================#
# When n is large (n > 30), calculating Binomial directly can be tedious:
# 1. If n > 30 and n*p < 5  --> Approximate with Poisson: X ~ P(lambda = n * p)
# 2. If n > 30 and n*q < 5  --> Approximate with Poisson: X ~ P(lambda = n * q) (counting failures)
# 3. If n > 30, n*p >= 5, and n*q >= 5 --> Approximate with Normal: X ~ N(mu = n*p, sigma = sqrt(n*p*q))

#======================================================================================#
# COMBINATORICS HELPER (When calculating p from scratch without replacement)
#======================================================================================#
# Use when:
# 1. Probability 'p' is NOT given directly.
# 2. Selecting a subset/group WITHOUT replacement.
# 3. Order does NOT matter.
#
# Bucket Formula:
# P = (choose(Group1, want1) * choose(Group2, want2) * ...) / choose(Total, Total_want)
# Check: Group1 + Group2 + ... == Total  AND  want1 + want2 + ... == Total_want