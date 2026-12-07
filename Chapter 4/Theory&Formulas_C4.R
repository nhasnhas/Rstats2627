## THEORY/FORMULAS -- CHAPTER 4 PROBABILITY

#======================================================================#
# RANDOM EXPERIMENTS, SAMPLE SPACE & EVENTS
#----------------------------------------------------------------------#

# Random Experiment: Possible outcomes are known beforehand, specific outcome is unknown.
# Sample Space (E): Set of all possible outcomes (e.g., Die: E = {1, 2, 3, 4, 5, 6}).
# Random Event: Any subset of E.
#   - Impossible event (∅): Empty subset, never occurs -> P(∅) = 0
#   - Elementary event: Subset with 1 outcome (e.g., {a})
#   - Compound event: Subset with 2+ outcomes (e.g., {a, b})
#   - Certain event (E): Sample space itself, always occurs -> P(E) = 1
# Event Space P(E): Set of all possible subsets/events of E (has 2^n elements).
#
# Algebra of Events (Set Rules - Page 9):
#   - Complementary symmetry: A U A_c = E   and   A ∩ A_c = ∅
#   - De Morgan's Laws:
#       !(A U B) = !A ∩ !B   ("Neither A nor B occurs")
#       !(A ∩ B) = !A U !B   ("Not both A and B occur")

# Ex: E = {a, b, c}
# Impossible event: ∅
# Elementary events: {a}, {b}, {c}
# Compound events: {a,b}, {a,c}, {b,c}
# Certain events: {a,b,c}
# P(E) = {∅, {a}, {b}, {c}, {a,b}, {a,c}, {b,c}, {a,b,c}}


#======================================================================#
# CLASSICAL (LAPLACE) & FREQUENTIST DEFINITIONS 
#----------------------------------------------------------------------#

# Classical (Laplace): ONLY when all elements of E are EQUALLY LIKELY.
t4_laplace_prob <- function(favorable_cases, total_possible_cases) {
  return(favorable_cases / total_possible_cases)
}
#----------------------------------------------------------------------#
# Frequentist (Law of Large Numbers): P(A) = lim(n -> inf) (n_A / n)
# As repetitions n grow large, relative frequency stabilizes around P(A).

#======================================================================#
# AXIOMS & CONSEQUENCES OF PROBABILITY
#----------------------------------------------------------------------#

# Kolmogorov's 3 Axioms:
#   1. P(A) >= 0
#   2. If A and B are mutually exclusive (A ∩ B = ∅): P(A U B) = P(A) + P(B)
#   3. P(E) = 1
#
# Key Consequences:
#   - Complement: P(not A) = 1 - P(A)
#   - Bounds:     0 <= P(A) <= 1
#----------------------------------------------------------------------#
# General Union Rule (Compatible Events: A ∩ B != ∅):
t4_union_prob <- function(P_A, P_B, P_A_and_B = 0) {
  # Leave P_A_and_B = 0 if events are mutually exclusive (incompatible)
  return(P_A + P_B - P_A_and_B)
}

#======================================================================#
# CONDITIONAL PROBABILITY & INDEPENDENCE
#----------------------------------------------------------------------#

# Conditional Probability: Probability of A given B has occurred (P(B) != 0)
# Formula: P(A | B) = P(A ∩ B) / P(B)
t4_conditional_prob <- function(P_A_and_B, P_B) {
  return(P_A_and_B / P_B)
}
#----------------------------------------------------------------------#
# General Intersection Rule (Multiplication Rule):
# Formula: P(A ∩ B) = P(A) * P(B | A) = P(B) * P(A | B)
t4_intersection_prob <- function(P_A, P_B_given_A) {
  return(P_A * P_B_given_A)
}
#----------------------------------------------------------------------#
# Independence of Events:
# A and B are independent iff P(A | B) = P(A), which means: P(A ∩ B) = P(A) * P(B)
t4_check_independence <- function(P_A, P_B, P_A_and_B) {
  is_indep <- isTRUE(all.equal(P_A * P_B, P_A_and_B))
  cat("P(A)*P(B) =", P_A * P_B, "| P(A ∩ B) =", P_A_and_B, "\n")
  cat("Independent? ->", is_indep, "\n")
  return(is_indep)
}

#--------------------------------------------------------------------------------------#
# MINIMUM TRIALS FOR "AT LEAST k" SUCCESSES (Independent Trials / Binomial)
#--------------------------------------------------------------------------------------#
# When: Finding how many independent repetitions (n) are needed so that the probability
#       of getting AT LEAST 'k' successes strictly exceeds 'target_prob' (e.g., > 0.5).
# Formula: P(X >= k) = 1 - P(X <= k - 1) > target_prob, where X ~ B(n, p)

t4_min_trials <- function(p_single_trial, min_successes = 1, target_prob = 0.5) {
  # p_single_trial: probability of success on ONE trial (e.g., 1/36 for double 6)
  # min_successes:  minimum number of times you want it to happen (k >= 1)
  # target_prob:    threshold to strictly beat (default 0.5 for "more favourable")
  
  if (p_single_trial <= 0 || p_single_trial > 1) stop("p_single_trial must be in (0, 1]")
  if (target_prob < 0 || target_prob >= 1) stop("target_prob must be in [0, 1)")
  
  n <- min_successes # You need at least k trials to get k successes
  
  # Keep increasing n until P(X >= k) > target_prob
  while ((1 - pbinom(min_successes - 1, size = n, prob = p_single_trial)) <= target_prob) {
    n <- n + 1
  }
  
  return(n)
}
#======================================================================#
# COMPLETE SYSTEM, TOTAL PROBABILITY & BAYES' THEOREM
#----------------------------------------------------------------------#

# Complete System of Events {A_1, ..., A_n}:
#   A partition of E (like a rectangle sliced into vertical strips):
#   1. A_1 U A_2 U ... U A_n = E  (covers 100% of E, sum(P_A) == 1)
#   2. A_i ∩ A_j = ∅              (strips do not overlap)
#
#----------------------------------------------------------------------#
# Theorem of Total Probability:
#   P(B) = sum( P(A_i) * P(B | A_i) )
t4_total_probability <- function(P_A_vec, P_B_given_A_vec) {
  # P_A_vec: vector of prior probabilities c(P(A1), P(A2), ...) [must sum to 1]
  # P_B_given_A_vec: vector of conditional probabilities c(P(B|A1), P(B|A2), ...)
  if (!isTRUE(all.equal(sum(P_A_vec), 1))) {
    warning("P_A_vec does not sum to 1 — check your complete system!")
  }
  return(sum(P_A_vec * P_B_given_A_vec))
}
#----------------------------------------------------------------------#
# Bayes' Theorem :
#   Calculates posterior probabilities P(A_i | B) after observing evidence B.
#   P(A_i | B) = [ P(A_i) * P(B | A_i) ] / P(B)
t4_bayes_theorem <- function(P_A_vec, P_B_given_A_vec) {
  P_B <- t4_total_probability(P_A_vec, P_B_given_A_vec)
  posteriors <- (P_A_vec * P_B_given_A_vec) / P_B
  return(posteriors) # Returns a vector with P(A_i | B) for every hypothesis i
}

#======================================================================#
# DIAGNOSTIC TESTS (EPIDEMIOLOGY)
#----------------------------------------------------------------------#

# Prevalence  = P(Disease)          
# Sensitivity = P(Test + | Disease)    -> True Positive rate
# Specificity = P(Test - | No Disease) -> True Negative rate
# False Positive = 1 - Specificity = P(Test + | No Disease)
# False Negative = 1 - Sensitivity = P(Test - | Disease)

t4_diagnostic_test <- function(prevalence, sensitivity, specificity) {
  p_D <- prevalence
  p_noD <- 1 - prevalence
  
  p_pos_given_D <- sensitivity
  p_pos_given_noD <- 1 - specificity
  
  p_neg_given_D <- 1 - sensitivity
  p_neg_given_noD <- specificity
  
  # Total probability of testing positive and negative
  p_pos <- (p_D * p_pos_given_D) + (p_noD * p_pos_given_noD)
  p_neg <- (p_D * p_neg_given_D) + (p_noD * p_neg_given_noD)
  
  # Bayes: Probability of actually having the disease given Test + (PPV)
  p_D_given_pos <- (p_D * p_pos_given_D) / p_pos
  
  # Bayes: Probability of NOT having the disease given Test - (NPV)
  p_noD_given_neg <- (p_noD * p_neg_given_noD) / p_neg
  
  return(list(
    P_Test_Pos = p_pos,
    P_Disease_given_Pos = p_D_given_pos,
    P_Healthy_given_Neg = p_noD_given_neg
  ))
}


