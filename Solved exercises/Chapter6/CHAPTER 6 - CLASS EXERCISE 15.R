########################### USED FUNCTIONS!!!!: ###########################
# t6_test_independence: runs Chi-Square independence test on a contingency 
# table, checks if all expected frequencies e_ij >= 5, and returns the critical 
# value, p-value, and decision.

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
###########################################################################


# CHAPTER 6 - PAGE 74
# -------------------------------------------------------------------------
observed_table <- matrix(
  c(198, 28, 62,
    39,  6, 12,
    105, 15, 35),
  nrow = 3,
  byrow = TRUE,
  dimnames = list(
    Rust = c("None", "Signs", "Infected"),
    Scab = c("None", "Signs", "Infected")
  )
)

ind_res <- t6_test_independence(matrix_table = observed_table, alpha = 0.05)

cat("Expected frequencies:\n")
print(round(ind_res$expected, 3))
cat("\nAll expected frequencies >= 5?:", ind_res$valid_expected, "\n")
cat("Chi-square statistic:", round(ind_res$stat, 4), "\n")
cat("Critical value (df =", ind_res$df, "):", round(ind_res$critical_value, 4), "\n")
cat("P-value:", round(ind_res$p_value, 4), "\n")
cat("Decision:", ind_res$decision, "\n")