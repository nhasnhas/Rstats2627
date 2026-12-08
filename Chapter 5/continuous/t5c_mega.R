##### terms #####
### Cumulative Distribution Function F(x) (CDF)
# Gives the total probability that a random variable X is less than or equal to x: F(x) = P(X <= x)
# Starts at 0 (far left) and accumulates up to 1 (far right)
# Never goes down as x increases (always stays flat or rises)

### Density Function f(x) (PDF)
# Describes the relative likelihood (density) of a continuous variable taking on a value near x (the height of the curve)
# Cannot have negative values in its range (doesn't exist x such that f(x) < 0)
# The total area under the entire curve must equal 1
# Probability is found by measuring the area under the curve between two points, not by reading the y-value directly (that's why f(x) can be greater than 1)

### How to derivate in R easily
# expr <- expression(cos(x^2) - 5*x +3)
# D(expr, "x")
# Output: -(sin(x^2) * (2 * x) + 5)
# 
# Just in case you want to (simbollically) derivate using R 

### How to integrate
# R cannot find symbolic integrations by itself
# It is your turn to integrate by hand!
# 
# Basic & Power Rules (where C is the constant of integration):
# ∫ 0 dx = C
# ∫ k dx = k * x + C
# ∫ x^p dx = (x^(p + 1)) / (p + 1) + C          (for p != -1)
# ∫ u^p * u' dx = (u^(p + 1)) / (p + 1) + C     (for p != -1)
# ∫ (1 / x) dx = ln(|x|) + C
# ∫ (u' / u) dx = ln(|u|) + C
# 
# Exponential & Logarithmic Rules:
# ∫ e^x dx = e^x + C
# ∫ e^u * u' dx = e^u + C
# ∫ a^u * u' dx = (a^u / ln(a)) + C             (for a > 0, a != 1)
# ∫ ln(x) dx = x * ln(x) - x + C
# 
# Trigonometric Rules:
# ∫ sin(u) * u' dx = -cos(u) + C
# ∫ cos(u) * u' dx = sin(u) + C
# ∫ tan(u) * u' dx = -ln(|cos(u)|) + C = ln(|sec(u)|) + C
# ∫ cot(u) * u' dx = ln(|sin(u)|) + C
# ∫ sec(u) * u' dx = ln(|sec(u) + tan(u)|) + C
# ∫ csc(u) * u' dx = -ln(|csc(u) + cot(u)|) + C
# ∫ sec^2(u) * u' dx = tan(u) + C
# ∫ csc^2(u) * u' dx = -cot(u) + C
# ∫ sec(u) * tan(u) * u' dx = sec(u) + C
# ∫ csc(u) * cot(u) * u' dx = -csc(u) + C
# 
# Inverse Trigonometric Forms (where a is a positive constant):
# ∫ u' / sqrt(a^2 - u^2) dx = arcsin(u / a) + C
# ∫ u' / (a^2 + u^2) dx = (1 / a) * arctan(u / a) + C
# ∫ u' / (u * sqrt(u^2 - a^2)) dx = (1 / a) * arcsec(|u| / a) + C
# 
# General Properties & Techniques:
# ∫ k * f(x) dx = k * ∫ f(x) dx                  (Constant multiple)
# ∫ [f(x) + g(x)] dx = ∫ f(x) dx + ∫ g(x) dx     (Sum/Difference)
# ∫ u dv = u * v - ∫ v du                        (Integration by parts)

### How to integrate a case-when function by hand (this is just in case)
#
# Given:  f(x) = { f1(x)   if x < c
#                { f2(x)   if x >= c
#
# Visual split on the number line:
#   -------[ ∫ f1(x) dx ]-------( c )-------[ ∫ f2(x) dx ]-------> x
#
# 1. Definite integral (from a to b, where a < c < b):
#    Split at the boundary c and add the areas:
#    ∫[a to b] f(x) dx  =  ∫[a to c] f1(x) dx  +  ∫[c to b] f2(x) dx
#
# 2. Indefinite integral (continuous antiderivative F(x)):
#    F(x) = { F1(x) + C1   if x < c
#           { F2(x) + C2   if x >= c   (choose C2 so F1(c) + C1 = F2(c) + C2)


### How to derivate a case-when function by hand (you may use R to help you) (this is just in case)
#
# Visual check at boundary c:
#   f1'(x)  --->  [ Left slope == Right slope? ]  <---  f2'(x)
#
# 1. Differentiate each piece separately (using D() in R):
# f1 <- expression(x^2)
# f2 <- expression(2*x - 1)
#
# df1 <- D(f1, "x")   # 2 * x
# df2 <- D(f2, "x")   # 2
#
# 2. Check the boundary x = c (here c = 1):
#    a) Continuous at c?   eval(f1, list(x=1)) == eval(f2, list(x=1))  -> 1 == 1 (Yes)
#    b) Slopes match at c? eval(df1, list(x=1)) == eval(df2, list(x=1)) -> 2 == 2 (Yes)
#       * If both match: f'(c) = 2
#       * If either fails: f'(c) is undefined (open circle at x = c)






##### +++++++++++ ##############################################################

t5c_distribution_function_from_density_function <- function(fx){
  ############# description ############ 
  # function for obtaining 
  # F(x_i) = 
  # P(X ≤ x_i) =
  # P(X < x_i) =
  # integral from -infinite to x_i of f(x) dx
  # 
  ############# input ##################
  # a case_when density function fx (f(x))
  #
  ############# output (case_when function) #################
  # a case_when distribution function Fx (F(x))
  # 
  ############# usage ##################
  #
  # fx <- function(x){
  #   # x/2 if x between 0 and 2, 0 otherwise
  #
  #   case_when(
  #     x >= 0 & x <= 2 ~ x/2,
  #     x < 0 | x > 2 ~ 0
  #   )
  # }
  #
  # F <- t5c_distribution_function_from_density_function(fx)
  # F(0) # 0
  # F(1) # 0.25
  # F(2) # 1
  #
  ############# notes ############
  # use library dplyr for building the case when fx function
  #
  
  
  Vectorize(function(xi) {
    if (xi <= -Inf) return(0)
    if (xi >= Inf) return(1)
    integrate(fx, lower = -Inf, upper = xi)$value
  })
}

##### +++++ Density functions +++++ ##############################################################

t5c_density_function_mean <- function(fx){
  ############# description ############ 
  # function for obtaining the mean of a density function
  # mean (mu) = expected value E(X) =
  # integral from -Inf to Inf of x * f(x) dx
  #
  ############# input ##################
  # a case_when function fx (f(x))
  #
  ############# output (number) #################
  # its mean
  #
  ############# usage ##################
  #
  # fx <- function(x){
  #   # x/2 if x between 0 and 2, 0 otherwise
  #
  #   case_when(
  #     x >= 0 & x <= 2 ~ x/2,
  #     x < 0 | x > 2 ~ 0
  #   )
  # }
  #
  # t5c_density_function_mean(fx) # 1.333333
  #
  
  func <- function(x_tmp){
    x_tmp * fx(x_tmp)
  }
  
  integrate(func, lower = -Inf, upper = Inf)$value
}

##### +++++++++++ ##############################################################

t5c_density_function_expected_value <- function(fx){
  ############# description ############ 
  # function for obtaining the mean of a density function
  # mean (mu) = expected value E(x) =
  # integral from -Inf to Inf of x * fx dx
  #
  ############# input ##################
  # a case_when function fx (f(x))
  #
  ############# output (number) #################
  # its expected value E(x)
  #
  ############# usage ##################
  #
  # fx <- function(x){
  #   # x/2 if x between 0 and 2, 0 otherwise
  #
  #   case_when(
  #     x >= 0 & x <= 2 ~ x/2,
  #     x < 0 | x > 2 ~ 0
  #   )
  # }
  #
  # t5c_density_function_expected_value(fx) # 1.333333
  #
  
  t5c_density_function_mean(fx)
}

##### +++++++++++ ##############################################################

t5c_density_function_variance <- function(fx){
  ############# description ############ 
  # function for obtaining the variance of a density function
  # sigma^2 = Var(x) =
  # integral from -Inf to Inf of x^2 * f(x) dx - mu^2
  #
  ############# input ##################
  # a case_when function fx (f(x))
  #
  ############# output (number) #################
  # its variance Var(x)
  #
  ############# usage ##################
  #
  # fx <- function(x){
  #   # x/2 if x between 0 and 2, 0 otherwise
  #
  #   case_when(
  #     x >= 0 & x <= 2 ~ x/2,
  #     x < 0 | x > 2 ~ 0
  #   )
  # }
  #
  # t5c_density_function_variance(fx) # 0.2222222
  #
  
  func <- function(x_tmp){
    x_tmp^2 * fx(x_tmp)
  }
  
  integrate(func, lower = -Inf, upper = Inf)$value - t5c_density_function_mean(fx)^2
}
##### +++++++++++ ##############################################################

t5c_density_function_standard_deviation <- function(fx){
  ############# description ############ 
  # function for obtaining the standard deviation of a density function
  # sigma = +sqrt(sigma^2)
  #
  ############# input ##################
  # a case_when function fx (f(x))
  #
  ############# output (number) #################
  # its standard deviation
  #
  ############# usage ##################
  #
  # fx <- function(x){
  #   # x/2 if x between 0 and 2, 0 otherwise
  #
  #   case_when(
  #     x >= 0 & x <= 2 ~ x/2,
  #     x < 0 | x > 2 ~ 0
  #   )
  # }
  #
  # t5c_density_function_standard_deviation(fx) # 0.4714045
  #
  
  
  abs(sqrt(
    t5c_density_function_variance(fx)
  ))
}

##### +++++ P(a⪋x⪋b)=c +++++ ###################################################
t5c_complete_Fx_P_a_x_b_eq_c <- function(Fx, a = NULL, op1 = NULL, op2 = NULL, b = NULL, c = NULL,
                                         search_interval = c(NULL, NULL)){
  ############# description ############ 
  # function for given Fx, op1, op2 and two of a, b or c, and get the full expression P(a⪋x⪋b)=c
  # ⪋ will match whatever you input, I use the ⪋ symbol to express all posibilities
  # Applies F(b) - F(a) using the distribution function Fx
  #
  # P(a ≤ X ≤ b) =
  # integral from a to b of f(x) dx =
  # F (b) − F (a)
  #
  #
  # P(X = a) = 0  (thats why < and <=, as well as > and >=, give the exact same result)
  #
  # P(X <= a) = P(X < a) = integral from -Inf to a of f(x) dx = F(a)
  #
  # P(X >= a) = P(X > a) = integral from a to +Inf of f(x) dx = 1 - P(X < a) = 1 - F(a)
  #
  # P(a <= X <= b) = P(a < X < b) = integral from a to b of f(x) dx = F(b) - F(a)
  #
  # P(X <= a or(the or operation) X >= b) = 1 - P(a <= X <= b) = 1 - (F(b) - F(a)) = F(a) + (1 - F(b))
  #
  # P(A | B) = P(A ∩ B) / P(B)  # read t5c_conditional_prob_Fx for more info about it
  #
  ############# input ##################
  # Fx: a case_when distribution function Fx (F(x))
  # a: left bound number (or NULL if single-sided or solving for a)
  # op1: string ("<", "<=", ">", ">=", "=") or NULL
  # op2: string ("<", "<=", ">", ">=", "=") or NULL
  # b: right bound number (or NULL if single-sided or solving for b)
  # c: probability value in [0, 1] (or NULL if solving for c)
  # search_interval: numeric vector c(min, max) used when solving for missing a or b,
  #                  range in which you suspect missing variable may be, the function's fx input domain works right
  #
  ############# output (number + console log) #################
  # prints the completed probability statement and returns the solved numeric value (a, b, or c)
  #
  ############# usage ##################
  #
  # Fx <- function(x){
  #   case_when(
  #     x < 0 ~ 0,
  #     x >= 0 & x <= 2 ~ x^2 / 4,
  #     x > 2 ~ 1
  #   )
  # }
  #
  # # P(0.5 <= X <= 1.5) = c
  # t5c_complete_Fx_P_a_x_b_eq_c(Fx, a = 0.5, op1 = "<=", op2 = "<=", b = 1.5)
  #
  # # P(X <= 0.5) = c
  # t5c_complete_Fx_P_a_x_b_eq_c(Fx, op2 = "<=", b = 0.5)
  #
  # # P(X > 1.5) = c
  # t5c_complete_Fx_P_a_x_b_eq_c(Fx, op2 = ">", b = 1.5)
  #
  # # P(1.5 <= X) = c  (equivalent to P(X >= 1.5))
  # t5c_complete_Fx_P_a_x_b_eq_c(Fx, a = 1.5, op1 = "<=")
  #
  # # P(1.5 > X) = c  (equivalent to P(X < 1.5))
  # t5c_complete_Fx_P_a_x_b_eq_c(Fx, a = 1.5, op1 = ">")
  #
  # # P(X = 1) = c
  # t5c_complete_Fx_P_a_x_b_eq_c(Fx, op2 = "=", b = 1)
  #
  # # P(X <= b) = 0.5
  # t5c_complete_Fx_P_a_x_b_eq_c(Fx, op2 = "<=", c = 0.5, search_interval = c(0, 2))
  #
  # # P(a <= X <= 1.5) = 0.5
  # t5c_complete_Fx_P_a_x_b_eq_c(Fx, op1 = "<=", op2 = "<=", b = 1.5, c = 0.5, search_interval = c(0, 2))
  #
  ############# related functions ############
  # t5c_complete_fx_P_a_x_b_eq_c applies integral from a to b of density function fx
  #
  
  # Helper to evaluate probability given numeric a and b
  eval_prob <- function(a_val, b_val) {
    # Case 1: Double-sided (both a and b present)
    if (!is.null(a_val) && !is.null(b_val)) {
      if (identical(op1, "=") || identical(op2, "=")) return(0)
      if (op1 %in% c("<", "<=") && op2 %in% c("<", "<=")) {
        return(Fx(b_val) - Fx(a_val))
      } else if (op1 %in% c(">", ">=") && op2 %in% c(">", ">=")) {
        return(Fx(a_val) - Fx(b_val))
      } else {
        stop("For double-sided intervals, op1 and op2 must point in the same direction (e.g. '<=' and '<=').")
      }
    }
    
    # Case 2: Only b is present -> P(X op2 b)
    if (is.null(a_val) && !is.null(b_val)) {
      if (is.null(op2)) stop("op2 must be provided when b is used without a.")
      if (op2 == "=") return(0)
      if (op2 %in% c("<", "<=")) return(Fx(b_val))
      if (op2 %in% c(">", ">=")) return(1 - Fx(b_val))
      stop("Invalid op2.")
    }
    
    # Case 3: Only a is present -> P(a op1 X)
    if (!is.null(a_val) && is.null(b_val)) {
      if (is.null(op1)) stop("op1 must be provided when a is used without b.")
      if (op1 == "=") return(0)
      if (op1 %in% c("<", "<=")) return(1 - Fx(a_val)) # a <= X  <=>  X >= a
      if (op1 %in% c(">", ">=")) return(Fx(a_val))     # a >= X  <=>  X <= a
      stop("Invalid op1.")
    }
    
    stop("At least one bound (a or b) must be specified or solved for.")
  }
  
  # Helper to format and print the expression
  print_expr <- function(a_val, b_val, c_val) {
    left_part  <- if (!is.null(a_val)) paste0(round(a_val, 6), " ", op1, " ") else ""
    right_part <- if (!is.null(b_val)) paste0(" ", op2, " ", round(b_val, 6)) else ""
    expr <- paste0("P(", left_part, "X", right_part, ") = ", round(c_val, 6))
    cat(expr, "\n")
  }
  
  # Determine which parameter (c, b, or a) is missing and solve
  if (is.null(c)) {
    c_solved <- eval_prob(a, b)
    print_expr(a, b, c_solved)
    return(c_solved)
  } else if (is.null(b) && !is.null(op2)) {
    b_solved <- uniroot(function(x) eval_prob(a, x) - c, interval = search_interval)$root
    print_expr(a, b_solved, c)
    return(b_solved)
  } else if (is.null(a) && !is.null(op1)) {
    a_solved <- uniroot(function(x) eval_prob(x, b) - c, interval = search_interval)$root
    print_expr(a_solved, b, c)
    return(a_solved)
  } else {
    stop("Provide either (a, b) to find c, or c with one bound/operator to solve for the missing bound.")
  }
}

##### +++++++++++ ##############################################################

t5c_conditional_prob_Fx <- function(Fx, A, B){
  ############# description ############ 
  # calculates the conditional probability P(A | B) = P(A ∩ B) / P(B)
  # for a continuous random variable using its cumulative distribution function F(x)
  #
  # Hand-calculation steps:
  # 1. Represent event A as interval [a1, b1] and conditioning event B as [a2, b2]
  #    (use -Inf or Inf for unbounded tails, e.g., X <= b is (-Inf, b])
  # 2. Find the intersection interval: A ∩ B = [max(a1, a2), min(b1, b2)]
  #    (if max(a1, a2) >= min(b1, b2), the intersection is empty and P(A ∩ B) = 0)
  # 3. Compute interval probabilities via the CDF: P(low <= X <= high) = F(high) - F(low)
  #    with boundary limits F(-Inf) = 0 and F(Inf) = 1
  # 4. Divide numerator by denominator: P(A | B) = P(A ∩ B) / P(B) (requires P(B) > 0)
  #
  ############# input ##################
  # Fx: cumulative distribution function F(x) (e.g., returned by t5c_get_*_distribution_function)
  # A: numeric vector c(min, max) for target event A (use -Inf or Inf for open bounds)
  # B: numeric vector c(min, max) for conditioning event B (use -Inf or Inf for open bounds)
  #
  ############# output (number + console log) #################
  # prints the step-by-step breakdown P(A ∩ B) / P(B) to console and returns the numeric probability
  #
  ############# usage ##################
  #
  # Fx <- t5c_get_uniform_distribution_distribution_function(0, 10)
  # 
  # # P(X <= 4 | X >= 2)
  # # A: (-Inf, 4]   -> c(-Inf, 4)
  # # B: [2, +Inf)   -> c(2, Inf)
  # t5c_conditional_prob_Fx(Fx, A = c(-Inf, 4), B = c(2, Inf)) # 0.25
  #
  # # P(2 <= X <= 8 | 5 < X)
  # # Target event A:       2 <= X <= 8  -> [2, 8]    -> c(2, 8)
  # # Conditioning event B: 5 <  X       -> (5, +Inf) -> c(5, Inf)
  # # Intersection A ∩ B:   [max(2, 5), min(8, Inf)] = [5, 8]
  # # Calculation:          P(5 <= X <= 8) / P(5 <= X <= Inf) = 0.3 / 0.5 = 0.6
  # t5c_conditional_prob_Fx(Fx, A = c(2, 8), B = c(5, Inf)) # 0.6
  #
  # # P(3 < X | 2 <= X <= 8)
  # # Target event A:       3 <  X       -> (3, +Inf) -> c(3, Inf)
  # # Conditioning event B: 2 <= X <= 8  -> [2, 8]    -> c(2, 8)
  # # Intersection A ∩ B:   [max(3, 2), min(Inf, 8)] = [3, 8]
  # # Calculation:          P(3 <= X <= 8) / P(2 <= X <= 8) = 0.5 / 0.6 = 0.833333
  # t5c_conditional_prob_Fx(Fx, A = c(3, Inf), B = c(2, 8)) # 0.8333333
  #
  #
  ############# notes ############
  # For continuous random variables, P(X < x) = P(X <= x) since P(X = x) = 0,
  # so strict (<, >) and non-strict (<=, >=) inequalities produce identical results.
  #
  if (!is.function(Fx)) stop("'Fx' must be a cumulative distribution function.")
  if (!is.numeric(A) || length(A) != 2 || any(is.na(A))) {
    stop("'A' must be a numeric vector of length 2 without NAs: c(min, max).")
  }
  if (!is.numeric(B) || length(B) != 2 || any(is.na(B))) {
    stop("'B' must be a numeric vector of length 2 without NAs: c(min, max).")
  }
  if (A[1] > A[2]) stop("Lower bound of 'A' cannot exceed its upper bound.")
  if (B[1] > B[2]) stop("Lower bound of 'B' cannot exceed its upper bound.")
  
  # Helper function to safely evaluate P(low <= X <= high) = F(high) - F(low)
  prob_interval <- function(low, high) {
    if (low >= high) return(0)
    f_high <- if (high == Inf) 1 else Fx(high)
    f_low  <- if (low == -Inf) 0 else Fx(low)
    f_high - f_low
  }
  
  # 1. Compute denominator P(B)
  p_B <- prob_interval(B[1], B[2])
  if (p_B <= 0) {
    stop("P(B) is 0: cannot condition on a zero-probability event.")
  }
  
  # 2. Compute intersection A ∩ B and numerator P(A ∩ B)
  inter_low  <- max(A[1], B[1])
  inter_high <- min(A[2], B[2])
  p_inter    <- prob_interval(inter_low, inter_high)
  
  # 3. Compute final conditional probability P(A | B)
  res <- p_inter / p_B
  
  # Print calculation breakdown to console
  message(sprintf(
    "P(%s <= X <= %s | %s <= X <= %s) = P(%s <= X <= %s) / P(%s <= X <= %s) = %.6f / %.6f = %.6f",
    A[1], A[2], B[1], B[2],
    inter_low, inter_high,
    B[1], B[2],
    p_inter, p_B, res
  ))
  
  return(res)
}


t5c_complete_fx_P_a_x_b_eq_c <- function(fx, a = NULL, op1 = NULL, op2 = NULL, b = NULL, c = NULL,
                                         search_interval = c(NULL, NULL)){
  ############# description ############ 
  # function for given fx, op1, op2 and two of a, b or c, and get the full expression P(a⪋x⪋b)=c
  # ⪋ will match whatever you input, I use the ⪋ symbol to express all posibilities
  # check the usage function to see it in action
  # 
  # P(a ≤ X ≤ b) =
  # integral from a to b of f(x) dx =
  # F (b) − F (a)
  # 
  #
  # P(X = a) = 0  (so < and <=, as well as > and >=, give the exact same result)
  #
  # P(X <= a) = P(X < a) = integral from -Inf to a of f(x) dx = F(a)
  #
  # P(X >= a) = P(X > a) = integral from a to +Inf of f(x) dx = 1 - P(X < a) = 1 - F(a)
  #
  # P(a <= X <= b) = P(a < X < b) = integral from a to b of f(x) dx = F(b) - F(a)
  #
  # P(X <= a or(the or operation) X >= b) = 1 - P(a <= X <= b) = 1 - (F(b) - F(a)) = F(a) + (1 - F(b))
  #
  # P(A | B) = P(A ∩ B) / P(B)  # read t5c_conditional_prob_Fx for more info about it
  #
  ############# input ##################
  # fx: a case_when density function fx (f(x))
  # a: left bound number (or NULL if single-sided or solving for a)
  # op1: string ("<", "<=", ">", ">=", "=") or NULL
  # op2: string ("<", "<=", ">", ">=", "=") or NULL
  # b: right bound number (or NULL if single-sided or solving for b)
  # c: probability value in [0, 1] (or NULL if solving for c)
  # search_interval: numeric vector c(min, max) used when solving for missing a or b,
  #                  range in which you suspect missing variable may be, the function's fx input domain works right
  #
  ############# output (number + console log) #################
  # prints the completed statement and returns the solved numeric value (a, b or c)
  #
  ############# usage ##################
  #
  # fx <- function(x){
  #   case_when(
  #     x >= 0 & x <= 2 ~ x/2,
  #     x < 0 | x > 2 ~ 0
  #   )
  # }
  #
  # #P(0.5 <= X <= 1.5) = c
  # t5c_complete_fx_P_a_x_b_eq_c(fx, a = 0.5, op1 = "<=", op2 = "<=", b = 1.5)
  #
  # # P(X <= 0.5) = c
  # t5c_complete_fx_P_a_x_b_eq_c(fx, op2 = "<=", b = 0.5)
  #
  # # P(X >= 1.5) = c
  # t5c_complete_fx_P_a_x_b_eq_c(fx, op2 = ">=", b = 1.5)
  #
  # # P(0.5 < X) = c  (equivalent to P(X > 0.5))
  # t5c_complete_fx_P_a_x_b_eq_c(fx, a = 0.5, op1 = "<")
  #
  # # P(1.5 >= X) = c  (equivalent to P(X <= 1.5))
  # t5c_complete_fx_P_a_x_b_eq_c(fx, a = 1.5, op1 = ">=")
  #
  # # P(1 = X) = 0
  # t5c_complete_fx_P_a_x_b_eq_c(fx, a = 1, op1 = "=")
  #
  # # P(X <= b) = 0.75
  # t5c_complete_fx_P_a_x_b_eq_c(fx, op2 = "<=", c = 0.75, search_interval = c(0, 2))
  #
  # # P(a < X < 1.5) = 0.5
  # t5c_complete_fx_P_a_x_b_eq_c(fx, op1 = "<", op2 = "<", b = 1.5, c = 0.5, search_interval = c(0, 2))
  #
  ############# related functions ############
  # t5c_complete_Fx_P_a_x_b_eq_c applies F(b) - F(a), using the distribution function Fx
  #
  
  # Helper to integrate fx safely
  integrate_fx <- function(lower_lim, upper_lim) {
    if (lower_lim >= upper_lim) return(0)
    integrate(fx, lower = lower_lim, upper = upper_lim)$value
  }
  
  # Helper to evaluate probability given numeric a and b
  eval_prob <- function(a_val, b_val) {
    # Case 1: Double-sided (both a and b present)
    if (!is.null(a_val) && !is.null(b_val)) {
      if (identical(op1, "=") || identical(op2, "=")) return(0)
      if (op1 %in% c("<", "<=") && op2 %in% c("<", "<=")) {
        return(integrate_fx(a_val, b_val))
      } else if (op1 %in% c(">", ">=") && op2 %in% c(">", ">=")) {
        return(integrate_fx(b_val, a_val))
      } else {
        stop("For double-sided intervals, op1 and op2 must point in the same direction (e.g. '<=' and '<=').")
      }
    }
    
    # Case 2: Only b is present -> P(X op2 b)
    if (is.null(a_val) && !is.null(b_val)) {
      if (is.null(op2)) stop("op2 must be provided when b is used without a.")
      if (op2 == "=") return(0)
      if (op2 %in% c("<", "<=")) return(integrate_fx(-Inf, b_val))
      if (op2 %in% c(">", ">=")) return(integrate_fx(b_val, Inf))
      stop("Invalid op2.")
    }
    
    # Case 3: Only a is present -> P(a op1 X)
    if (!is.null(a_val) && is.null(b_val)) {
      if (is.null(op1)) stop("op1 must be provided when a is used without b.")
      if (op1 == "=") return(0)
      if (op1 %in% c("<", "<=")) return(integrate_fx(a_val, Inf))  # a <= X  <=>  X >= a
      if (op1 %in% c(">", ">=")) return(integrate_fx(-Inf, a_val)) # a >= X  <=>  X <= a
      stop("Invalid op1.")
    }
    
    stop("At least one bound (a or b) must be specified or solved for.")
  }
  
  # Helper to format and print the expression
  print_expr <- function(a_val, b_val, c_val) {
    left_part  <- if (!is.null(a_val)) paste0(round(a_val, 6), " ", op1, " ") else ""
    right_part <- if (!is.null(b_val)) paste0(" ", op2, " ", round(b_val, 6)) else ""
    expr <- paste0("P(", left_part, "X", right_part, ") = ", round(c_val, 6))
    cat(expr, "\n")
  }
  
  # Determine which parameter (c, b, or a) is missing and solve
  if (is.null(c)) {
    c_solved <- eval_prob(a, b)
    print_expr(a, b, c_solved)
    return(c_solved)
  } else if (is.null(b) && !is.null(op2)) {
    b_solved <- uniroot(function(x) eval_prob(a, x) - c, interval = search_interval)$root
    print_expr(a, b_solved, c)
    return(b_solved)
  } else if (is.null(a) && !is.null(op1)) {
    a_solved <- uniroot(function(x) eval_prob(x, b) - c, interval = search_interval)$root
    print_expr(a_solved, b, c)
    return(a_solved)
  } else {
    stop("Provide either (a, b) to find c, or c with one bound/operator to solve for the missing bound.")
  }
}
  

##### +++++++++++ ##############################################################
t5c_verify_density_function <- function(fx){
  ############# description ############ 
  # function that checks if a density function is valid, that means:
  # - Cannot have negatives values in its range (doesn't exist x such that f(x)<0) (doesn't produce negative output values)
  # - Area under the curve = 1 (integral from -Inf to Inf of f(x) dx = 1)
  #
  ############# input ##################
  # a density function fx (f(x))
  # it assumes f(x) can take any value from -Inf to Inf
  #
  ############# output (TRUE/FALSE + console log) #################
  # TRUE if valid, FALSE else
  # prints a warning message to let you know this is an approximation,
  # you may need to check by hand 
  #
  ############# usage ##################
  #
  # fx1 <- function(x){
  #   # x/2 if x between 0 and 2, 0 otherwise
  #
  #   case_when(
  #     x >= 0 & x <= 2 ~ x/2,
  #     x < 0 | x > 2 ~ 0
  #   )
  # }
  #
  # fx2 <- function(x){
  #   # always return 1, its area will be infinite
  #
  #   case_when(
  #     TRUE ~ 1
  #   )
  # }
  #
  # fx3 <- function(x){
  #   # -1 at 0 
  #   #  2 at 1 
  #   #  0 otherwise
  #   # its total area is 1, but has negative values in its range
  #
  #   case_when(
  #     x == 0 ~ -1,
  #     x == 1 ~ 2,
  #     TRUE ~ 0
  #   )
  # }
  # 
  # t5c_verify_density_function(fx1) # TRUE + a false positive warining
  # t5c_verify_density_function(fx2) # FALSE + a warning in console
  # t5c_verify_density_function(fx3) # FALSE + a warning in console
  
  # 1. Check for negative values across a dense grid (including exact integers like 0 and 1)
  test_grid <- unique(c(
    seq(-100, 100, by = 0.01),
    seq(-1e4, 1e4, length.out = 10000),
    -10000:10000
  ))
  
  vals <- tryCatch(fx(test_grid), error = function(e) NULL)
  
  if (is.null(vals) || any(is.na(vals)) || any(is.nan(vals))) {
    warning("Invalid density function: produced NA, NaN, or failed to evaluate over the domain.")
    return(FALSE)
  }
  
  if (any(vals < 0)) {
    warning("Invalid density function: contains negative values in its range. (produces negative output values)")
    return(FALSE)
  }
  
  # 2. Check if the integral from -Inf to Inf equals 1
  integral_res <- tryCatch(
    integrate(fx, lower = -Inf, upper = Inf, subdivisions = 1000L),
    error = function(e) NULL
  )
  
  if (is.null(integral_res)) {
    warning("Invalid density function: integral from -Inf to Inf failed to converge or is infinite.")
    return(FALSE)
  }
  
  if (!isTRUE(all.equal(integral_res$value, 1, tolerance = 1e-4))) {
    warning(sprintf("Invalid density function: total area is %.4f instead of 1.", integral_res$value))
    return(FALSE)
  }
  
  warning("The density fuction seems correct, still theres the possibility its a false positive, check for spikes and negative spikes that may be tricking this function")
  return(TRUE)
}

##### +++++++++++ ##############################################################
t5c_represent_case_when_function <- function(function_to_plot, interval = c(-50, 50)){
  ############# description ############ 
  # function for generating the plot of a case when function fx,
  # you can input a density or distribution function,
  # or any other function, as long it is a case when function
  #
  # plot, aka graph, drawing, diagram, representation, ...
  #
  ############# input ##################
  # function_to_plot: the function you want to represent (long ugly name so it doesn't overlap with other names)
  # interval: the range in which you want to represent it
  #
  ############# output (plot) #################
  # it draws the plot
  #
  ############# usage ##################
  # fx <- t5c_get_normal_distribution_density_function(1, 3)
  # t5c_represent_case_when_function(fx, c(-10,10))
  #
  
  curve(function_to_plot(x), from = interval[1], to = interval[2], lwd = 2, col = "blue",
  main = "f(x) representation", xlab = "x", ylab = "f(x)")
  
}

##### +++++++++++ ##############################################################
t5c_density_function_mode <- function(fx, search_interval = c(NULL, NULL)){
  ############# description ############ 
  # finds the mode of a density function
  # 
  # The mode is the highest value in the function's output (domain)
  # to find it you must find the points of the derivative of fx (f'(x)) that equals 0 (local maximums and minimums)
  # and of those points find which is the global maximum
  # 
  # t5c_represent_case_when_function() may help you visualize it and find it visually
  #
  ############# input ##################
  # fx: density function fx (f(x))
  # search_interval: c(min, max), min and max are numbers 
  #                  range in which you suspect mode may be, the function's fx input domain works right
  #
  ############# output (number) #################
  # returns fx's (f(x)) mode
  #
  ############# usage ##################
  #
  # # Example with density function f(x) = 0.5 * x on [0, 2], 0 otherwise
  # fx <- function(x){
  #   dplyr::case_when(
  #     x >= 0 & x <= 2 ~ 0.5 * x,
  #     x < 0 | x > 2   ~ 0
  #   )
  # }
  #
  # t5c_density_function_mode(fx, search_interval = c(0, 2)) # ~2 (1.999959)
  # t5c_density_function_mode(fx, search_interval = c(1, 3)) # 2
  # 
  ############# notes ##################
  # this is an R approximation, accurate if search_interval is correctly defined
  #
  
  optimize(fx, interval = search_interval, maximum = TRUE)$maximum
}


##### +++++++++++ ##############################################################

t5c_distribution_function_quantile <- function(Fx, p, search_interval = c(NULL, NULL)){
  ############# description ############ 
  # finds a quantile (or percentile) of a cumulative distribution function
  # 
  # A quantile for probability p is the value x where the cumulative probability 
  # equals p: F(x) = p (e.g., p = 0.5 is the median, p = 0.25 is Q1, p = 0.75 is Q3)
  #
  # To find it, you must solve the equation F(x) - p = 0 or F(x) = p
  #
  ############# input ##################
  # Fx: cumulative distribution function Fx (F(x))
  # p: probability value between 0 and 1 (e.g., 0.25, 0.5, 0.3333)
  # search_interval: c(min, max), min and max are numbers 
  #                  range in which you suspect the quantile may be, the function's Fx input domain works right
  #
  ############# output (number) #################
  # returns the x value corresponding to the p-th quantile
  #
  ############# usage ##################
  #
  # # Example with F(x) = 0.25 * x^2 on [0, 2]
  # Fx <- function(x){
  #   dplyr::case_when(
  #     x < 0            ~ 0,
  #     x >= 0 & x <= 2  ~ 0.25 * x^2,
  #     x > 2            ~ 1
  #   )
  # }
  #
  # t5c_distribution_function_quantile(Fx, p = 0.5, search_interval = c(0, 2))  # ~1.414214 (sqrt(2))
  # t5c_distribution_function_quantile(Fx, p = 0.25, search_interval = c(0, 2)) # 1
  #
  ############# notes ##################
  # this is an R approximation using root finding, accurate if search_interval is the domain
  #
  
  if (p < 0 || p > 1) {
    stop("Probability 'p' must be between 0 and 1.")
  }
  
  uniroot(function(x) Fx(x) - p, interval = search_interval, extendInt = "yes")$root
}


##### +++++++++++ ##############################################################

t5c_distribution_function_median <- function(Fx, search_interval = c(NULL, NULL)){
  ############# description ############ 
  # finds the median (Me) of a cumulative distribution function
  # 
  # The median is the value x that splits the probability distribution in half,
  # corresponding to the 0.5 quantile (50th percentile): F(x) = 0.5
  #
  ############# input ##################
  # Fx: cumulative distribution function Fx (F(x))
  # search_interval: c(min, max), min and max are numbers 
  #                  range in which you suspect the median may be, the function's Fx input domain works right
  #
  ############# output (number) #################
  # returns the x value corresponding to the median (p = 0.5)
  #
  ############# usage ##################
  #
  ############# notes ############
  # since internally it calls t5c_distribution_function_quantile()
  # this is an R approximation using root finding, accurate if search_interval is the domain
  #
  
  t5c_distribution_function_quantile(Fx, p = 0.5, search_interval = search_interval)
}

##### +++++++++++ ##############################################################
t5c_distribution_function_IQR <- function(Fx, search_interval = c(NULL, NULL)){
  ############# description ############ 
  # finds the interquartile range (IQR or Rc) of a cumulative distribution function
  # 
  # The IQR measures statistical dispersion and is calculated as the difference between 
  # the third quartile (Q3, p = 0.75) and the first quartile (Q1, p = 0.25): IQR = Q3 - Q1
  #
  ############# input ##################
  # Fx: cumulative distribution function Fx (F(x))
  # search_interval: c(min, max), min and max are numbers 
  #                  range in which you suspect the quartiles may be, the function's Fx input domain works right
  #
  ############# output (number) #################
  # returns the interquartile range (Q3 - Q1)
  #
  ############# usage ##################
  # 
  #
  ############# notes ############
  # since internally calls t5c_distribution_function_quantile()
  # this is an R approximation using root finding, accurate if search_interval is the domain
  #
  q1 <- t5c_distribution_function_quantile(Fx, p = 0.25, search_interval = search_interval)
  q3 <- t5c_distribution_function_quantile(Fx, p = 0.75, search_interval = search_interval)
  
  q3 - q1
}

##### +++++ UNIFORM DISTRIBUTION +++++ ##############################################################
t5c_get_uniform_distribution_density_function <- function(from_a, to_b){
  ############# description ############ 
  # function that generates a case_when density function for a continuous uniform distribution
  # f(x) = 1/(b - a) for all x in [a, b], 0 otherwise
  #
  # properties:
  # mean (mu) = (a + b) / 2
  # sigma^2 = (b - a)^2 / 12
  #
  ############# input ##################
  # from_a: lower bound number (a)
  # to_b: upper bound number (b)
  # 
  ############# output (case_when function) #################
  # a case_when density function fx (f(x))
  #
  ############# usage ##################
  #
  # fx <- t5c_get_uniform_distribution_density_function(0, 10)
  # fx(5)  # 0.1
  # fx(-1) # 0
  #
  ############# notes ############
  # requires dplyr library for case_when
  #
  
  if (from_a >= to_b) stop("from_a must be strictly less than to_b.")
  
  function(x){
    dplyr::case_when(
      x >= from_a & x <= to_b ~ 1 / (to_b - from_a),
      x < from_a | x > to_b ~ 0
    )
  }
}

t5c_get_uniform_distribution_distribution_function <- function(from_a, to_b){
  ############# description ############ 
  # function that generates a case_when cumulative distribution function for a continuous uniform distribution
  # F(x) = 0 for x < a
  # F(x) = (x - a)/(b - a) for x in [a, b]
  # F(x) = 1 for x > b
  #
  # properties:
  # mean (mu) = (a + b) / 2
  # sigma^2 = (b - a)^2 / 12
  #
  ############# input ##################
  # from_a: lower bound number (a)
  # to_b: upper bound number (b)
  #
  ############# output (case_when function) #################
  # a case_when distribution function Fx (F(x))
  #
  ############# usage ##################
  #
  # Fx <- t5c_get_uniform_distribution_distribution_function(0, 10)
  # Fx(-1) # 0
  # Fx(2.5) # 0.25
  # Fx(12) # 1
  #
  
  if (from_a >= to_b) stop("from_a must be strictly less than to_b.")
  
  function(x){
    dplyr::case_when(
      x < from_a ~ 0,
      x >= from_a & x <= to_b ~ (x - from_a) / (to_b - from_a),
      x > to_b ~ 1
    )
  }
}

t5c_uniform_distribution_mean <- function(from_a, to_b){
  ############# description ############ 
  # function for obtaining the mean of a continuous uniform distribution
  # median(Me) = mean (mu) = Expected value E(x) = quantile 0.5 = (a + b) / 2
  #
  ############# input ##################
  # from_a: lower bound number (a)
  # to_b: upper bound number (b)
  #
  ############# output (number) #################
  # its mean (mu)
  #
  ############# usage ##################
  #
  # t5c_uniform_distribution_mean(0, 10) # 5
  #
  ############# notes ############
  # exact analytical formula
  #
  
  if (from_a >= to_b) stop("from_a must be strictly less than to_b.")
  
  (from_a + to_b) / 2
}

t5c_uniform_distribution_expected_value <- function(from_a, to_b){
  ############# description ############ 
  # function for obtaining the expected value of a continuous uniform distribution
  # median(Me) = mean (mu) = Expected value E(x) = quantile 0.5 = (a + b) / 2
  #
  #
  ############# input ##################
  # from_a: lower bound number (a)
  # to_b: upper bound number (b)
  #
  ############# output (number) #################
  # its expected value E(X)
  #
  ############# usage ##################
  # t5c_uniform_distribution_expected_value(0, 10) # 5
  #
  
  t5c_uniform_distribution_mean(from_a, to_b)
}

t5c_uniform_distribution_variance <- function(from_a, to_b){
  ############# description ############ 
  # function for obtaining the variance of a continuous uniform distribution
  # sigma^2 = Var(X) = (b - a)^2 / 12
  #
  ############# input ##################
  # from_a: lower bound number (a)
  # to_b: upper bound number (b)
  #
  ############# output (number) #################
  # its variance Var(X)
  #
  ############# usage ##################
  #
  # t5c_uniform_distribution_variance(0, 10) # 8.333333
  #
  ############# notes ############
  # exact analytical formula
  #
  
  if (from_a >= to_b) stop("from_a must be strictly less than to_b.")
  
  ((to_b - from_a)^2) / 12
}

t5c_uniform_distribution_standard_deviation <- function(from_a, to_b){
  ############# description ############ 
  # function for obtaining the standard deviation of a continuous uniform distribution
  # sigma = +sqrt(sigma^2) = (b - a) / sqrt(12)
  #
  ############# input ##################
  # from_a: lower bound number (a)
  # to_b: upper bound number (b)
  #
  ############# output (number) #################
  # its standard deviation (sigma)
  #
  ############# usage ##################
  # t5c_uniform_distribution_standard_deviation(0, 10) # 2.886751
  #
  
  sqrt(t5c_uniform_distribution_variance(from_a, to_b))
}

t5c_uniform_distribution_mode <- function(from_a, to_b){
  ############# description ############ 
  # finds the mode of a continuous uniform distribution
  # Since f(x) = 1/(b - a) is constant across [a, b], every value in [a, b] is a mode
  # THIS MEANS THE WHOLE INTERVAL [a, b] IS THE MODE, THERE IS NO UNIQUE MODE
  #
  ############# input ##################
  # from_a: lower bound number (a)
  # to_b: upper bound number (b)
  #
  ############# output (NA + console message) #################
  # returns NA (or any value in [a, b] mathematically) and prints a clarification message
  #
  ############# usage ##################
  #
  # t5c_uniform_distribution_mode(0, 10)
  #
  ############# notes ############
  # A continuous uniform distribution has no unique mode; any x in [a, b] maximizes f(x)
  #
  
  if (from_a >= to_b) stop("from_a must be strictly less than to_b.")
  
  message(sprintf("No unique mode: any value in [%.4f, %.4f] is a mode.", from_a, to_b))
  return(NA_real_)
}

t5c_uniform_distribution_quantile <- function(from_a, to_b, p){
  ############# description ############ 
  # finds a quantile (or percentile) of a continuous uniform distribution
  # Solves F(x) = p 
  # this is:
  # x = a + p * (b - a)
  #
  ############# input ##################
  # from_a: lower bound number (a)
  # to_b: upper bound number (b)
  # p: probability value between 0 and 1 (e.g., 0.25, 0.5, 0.75)
  #
  ############# output (number) #################
  # returns the x value corresponding to the p-th quantile
  #
  ############# usage ##################
  # t5c_uniform_distribution_quantile(0, 10, p = 0.25) # 2.5
  #
  
  if (from_a >= to_b) stop("from_a must be strictly less than to_b.")
  if (p < 0 || p > 1) stop("Probability 'p' must be between 0 and 1.")
  
  from_a + p * (to_b - from_a)
}

t5c_uniform_distribution_median <- function(from_a, to_b){
  ############# description ############ 
  # finds the median (Me) of a continuous uniform distribution
  # median(Me) = mean (mu) = Expected value E(x) = quantile 0.5 = (a + b) / 2
  # 
  ############# input ##################
  # from_a: lower bound number (a)
  # to_b: upper bound number (b)
  #
  ############# output (number) #################
  # returns the median (Me)
  #
  ############# usage ##################
  # t5c_uniform_distribution_median(0, 10) # 5
  #
  
  t5c_uniform_distribution_mean(from_a, to_b)
}

t5c_uniform_distribution_IQR <- function(from_a, to_b){
  ############# description ############ 
  # finds the interquartile range (IQR or Rc) of a continuous uniform distribution
  # IQR = Q3 - Q1 = (b - a) / 2
  #
  ############# input ##################
  # from_a: lower bound number (a)
  # to_b: upper bound number (b)
  #
  ############# output (number) #################
  # returns the interquartile range (Q3 - Q1)
  #
  ############# usage ##################
  # t5c_uniform_distribution_IQR(0, 10) # 5
  # 
  
  q1 <- t5c_uniform_distribution_quantile(from_a, to_b, p = 0.25)
  q3 <- t5c_uniform_distribution_quantile(from_a, to_b, p = 0.75)
  
  q3 - q1
}

##### +++++ NORMAL DISTRIBUTION +++++ ##############################################################

t5c_get_normal_distribution_density_function <- function(mu, sigma){
  ############# description ############ 
  # function that generates a density function for a normal distribution N(mu, sigma)
  # f(x) = (1 / (sigma * sqrt(2 * pi))) * e^(-0.5 * ((x - mu) / sigma)^2) for all x in (-Inf, Inf)
  #
  # properties:
  # mean (mu) = median (Me) = mode (Mo) = Expected value E(X) = mu
  # determines where it is centered
  # 
  # variance (sigma^2) = sigma^2
  # 
  # standard deviation (sigma) = sigma
  # determines its width
  #
  # it is symmetric with respect to the mean
  # therefore its skewness coeff g_1 = 0
  # its mesokurtic, kurtosis coeff g_2 = 0
  # 
  # it tends to 0 as x tends to +-Inf
  # 
  # P(mu -   sigma <= X <= mu +   sigma) = 0.68
  # P(mu - 2*sigma <= X <= mu + 2*sigma) = 0.95
  # P(mu - 3*sigma <= X <= mu + 3*sigma) = 0.99
  #
  ############# input ##################
  # mu: mean of the distribution (real number)
  # sigma: standard deviation of the distribution (strictly positive number, sigma > 0)
  #
  ############# output (function) #################
  # a density function fx (f(x))
  #
  ############# usage ##################
  #
  # fx <- t5c_get_normal_distribution_density_function(0, 1)
  # fx(0) # 0.3989423
  # fx(1) # 0.2419707
  #
  ############# notes ############
  # you may also use base R stats::dnorm(x, mean = mu, sd = sigma)
  # (example doing the same as the usage section)
  # dnorm(0, mean = 0, sd = 1) # 0.3989423
  # dnorm(1, mean = 0, sd = 1) # 0.2419707
  
  
  if (sigma <= 0) stop("sigma must be strictly greater than 0.")
  function(x){
    (1 / (sigma * sqrt(2 * pi))) * exp(-0.5 * ((x - mu) / sigma)^2)
  }
}


##### +++++++++++ ##############################################################

t5c_get_STANDARD_normal_distribution_density_function <- function(){
  ############# description ############ 
  # standard normal distribution = N(0,1)
  # this is a macro for t5c_get_normal_distribution_density_function(0,1)
  #
  # properties:
  # mean (mu) = median (Me) = mode (Mo) = Expected value E(X) = 0
  # variance (sigma^2) = 1
  # standard deviation (sigma) = 1
  #
  ############# input ##################
  # none
  #
  ############# output (function) #################
  # the standard normal density function fz (f(z))
  #
  ############# usage ##################
  #
  # fz <- t5c_get_STANDARD_normal_distribution_density_function()
  # fz(0) # 0.3989423
  #
  ############# notes ############
  # macro wrapper for N(0, 1)
  #
  t5c_get_normal_distribution_density_function(0, 1)
}

t5c_get_normal_distribution_distribution_function <- function(mu, sigma){
  ############# description ############ 
  # function that generates a cumulative distribution function (CDF) for a normal distribution
  # F(x) = P(X <= x) = Phi((x - mu) / sigma) for all x in (-Inf, Inf)
  #
  # properties:
  # it has an S shape
  # mean (mu) = median (Me) = mode (Mo) = mu
  # variance (sigma^2) = sigma^2
  #
  ############# input ##################
  # mu: mean of the distribution (real number)
  # sigma: standard deviation of the distribution (strictly positive number, sigma > 0)
  #
  ############# output (function) #################
  # a cumulative distribution function Fx (F(x))
  #
  ############# usage ##################
  #
  # Fx <- t5c_get_normal_distribution_distribution_function(100, 15)
  # Fx(100) # 0.5
  # Fx(115) # 0.8413447
  #

  if (sigma <= 0) stop("sigma must be strictly greater than 0.")
  function(x){
    stats::pnorm(x, mean = mu, sd = sigma)
  }
}


t5c_normal_distribution_mean <- function(mu, sigma){
  ############# description ############ 
  # function for obtaining the mean of a normal distribution
  # median(Me) = mean(mu) = mode(Mo) = Expected value E(X) = quantile 0.5 = mu
  #
  ############# input ##################
  # mu: mean of the distribution (real number)
  # sigma: standard deviation of the distribution (strictly positive number, sigma > 0)
  #
  ############# output (number) #################
  # its mean (mu)
  #
  ############# usage ##################
  #
  # t5c_normal_distribution_mean(10, 2) # 10
  #
  ############# notes ############
  # exact analytical parameter
  #
  if (sigma <= 0) stop("sigma must be strictly greater than 0.")
  mu
}


t5c_normal_distribution_expected_value <- function(mu, sigma){
  ############# description ############ 
  # function for obtaining the expected value of a normal distribution
  # median(Me) = mean(mu) = mode(Mo) = Expected value E(X) = quantile 0.5 = mu
  #
  ############# input ##################
  # mu: mean of the distribution (real number)
  # sigma: standard deviation of the distribution (strictly positive number, sigma > 0)
  #
  ############# output (number) #################
  # its expected value E(X)
  #
  ############# usage ##################
  # t5c_normal_distribution_expected_value(10, 2) # 10

  t5c_normal_distribution_mean(mu, sigma)
}


t5c_normal_distribution_standard_deviation <- function(mu, sigma){
  ############# description ############ 
  # function for obtaining the standard deviation of a normal distribution
  # sigma = +sqrt(sigma^2)
  #
  ############# input ##################
  # mu: mean of the distribution (real number)
  # sigma: standard deviation of the distribution (strictly positive number, sigma > 0)
  #
  ############# output (number) #################
  # its standard deviation (sigma)
  #
  ############# usage ##################
  # t5c_normal_distribution_standard_deviation(10, 2) # 2
  #
  ############# notes ############
  # exact analytical parameter
  
  if (sigma <= 0) stop("sigma must be strictly greater than 0.")
  sigma
}


t5c_normal_distribution_variance <- function(mu, sigma){
  ############# description ############ 
  # function for obtaining the variance of a normal distribution
  # sigma^2 = Var(X)
  #
  ############# input ##################
  # mu: mean of the distribution (real number)
  # sigma: standard deviation of the distribution (strictly positive number, sigma > 0)
  #
  ############# output (number) #################
  # its variance Var(X)
  #
  ############# usage ##################
  # t5c_normal_distribution_variance(10, 2) # 4
  #
  
  if (sigma <= 0) stop("sigma must be strictly greater than 0.")
  sigma^2
}


t5c_normal_distribution_mode <- function(mu, sigma){
  ############# description ############ 
  # finds the mode of a normal distribution
  # median(Me) = mean(mu) = mode(Mo) = mu
  #
  ############# input ##################
  # mu: mean of the distribution (real number)
  # sigma: standard deviation of the distribution (strictly positive number, sigma > 0)
  #
  ############# output (number) #################
  # returns the unique mode (Mo)
  #
  ############# usage ##################
  # t5c_normal_distribution_mode(10, 2) # 10
  # 
  if (sigma <= 0) stop("sigma must be strictly greater than 0.")
  mu
}


t5c_normal_distribution_quantile <- function(mu, sigma, p){
  ############# description ############ 
  # finds a quantile (or percentile) of a normal distribution
  # Solves F(x) = p using the inverse cumulative distribution function (CDF) (probit / qnorm):
  # x = mu + sigma * Phi^(-1)(p)
  #
  # Phi(z): Takes a z-score and gives you the probability p (area to the left under the standard normal curve). In R, this is pnorm(z).
  # Phi^(-1)(p): The inverse CDF (also called the probit or quantile function). It takes a probability p and gives you the corresponding z-score. In R, this is qnorm(p).
  #
  #
  #
  ############# input ##################
  # mu: mean of the distribution (real number)
  # sigma: standard deviation of the distribution (strictly positive number, sigma > 0)
  # p: probability value between 0 and 1 (e.g., 0.25, 0.5, 0.75)
  #
  ############# output (number) #################
  # returns the x value corresponding to the p-th quantile
  #
  ############# usage ##################
  # t5c_normal_distribution_quantile(100, 15, p = 0.5) # 100
  # t5c_normal_distribution_quantile(0, 1, p = 0.975)  # 1.959964
  #
  
  if (sigma <= 0) stop("sigma must be strictly greater than 0.")
  if (p < 0 || p > 1) stop("Probability 'p' must be between 0 and 1.")
  stats::qnorm(p, mean = mu, sd = sigma)
}


t5c_normal_distribution_median <- function(mu, sigma){
  ############# description ############ 
  # finds the median (Me) of a normal distribution
  # median(Me) = mean(mu) = mode(Mo) = Expected value E(X) = quantile 0.5 = mu
  #
  ############# input ##################
  # mu: mean of the distribution (real number)
  # sigma: standard deviation of the distribution (strictly positive number, sigma > 0)
  #
  ############# output (number) #################
  # returns the median (Me)
  #
  ############# usage ##################
  # t5c_normal_distribution_median(10, 2) # 10
  #
  
  mu
}


t5c_normal_distribution_IQR <- function(mu, sigma){
  ############# description ############ 
  # finds the interquartile range (IQR or Rc) of a normal distribution
  #
  ############# input ##################
  # mu: mean of the distribution (real number)
  # sigma: standard deviation of the distribution (strictly positive number, sigma > 0)
  #
  ############# output (number) #################
  # returns the interquartile range (Q3 - Q1)
  #
  ############# usage ##################
  # t5c_normal_distribution_IQR(0, 1) # 1.34898
  #
  ############# notes ############
  # computed via Q3 - Q1 using t5c_normal_distribution_quantile
  #
  q1 <- t5c_normal_distribution_quantile(mu, sigma, p = 0.25)
  q3 <- t5c_normal_distribution_quantile(mu, sigma, p = 0.75)
  q3 - q1
}

##### +++++ CHI SQUARE DISTRIBUTION +++++ ##############################################################

t5c_get_chi_distribution_density_function <- function(n){
  ############# description ############ 
  # function that generates a density function for a chi-square distribution X ~ chi^2(n)
  #
  # it is the sum of n independent standard normal random variables
  #
  # properties:
  # mean (mu) = n
  # variance (sigma^2) = 2 * n
  # mode (Mo) = max(n - 2, 0)
  # 
  # it does not take negative values
  # if X ~ chi2(n) and Y ~ chi2(m) then X+Y ~ chi2(n+m)
  # 
  # as n increases, it aproaches a normal distribution
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (function) #################
  # a density function fx (f(x))
  #
  ############# usage ##################
  #
  # fx <- t5c_get_chi_distribution_density_function(n = 4)
  # fx(2)  # 0.1839397
  # fx(-1) # 0
  #
  
  if (n <= 0) stop("Degrees of freedom 'n' must be strictly greater than 0.")
  
  function(x){
    stats::dchisq(x, df = n)
  }
}

t5c_get_chi_distribution_distribution_function <- function(n){
  ############# description ############ 
  # function that generates a cumulative distribution function (CDF) for a chi-square distribution
  #
  # properties:
  # mean (mu) = n
  # variance (sigma^2) = 2 * n
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (function) #################
  # a cumulative distribution function Fx (F(x))
  #
  ############# usage ##################
  # Fx <- t5c_get_chi_distribution_distribution_function(n = 4)
  # Fx(-1)   # 0
  # Fx(3.36) # 0.5005013
  #

  if (n <= 0) stop("Degrees of freedom 'n' must be strictly greater than 0.")
  
  function(x){
    stats::pchisq(x, df = n)
  }
}


t5c_chi_distribution_mean <- function(n){
  ############# description ############ 
  # function for obtaining the mean of a chi-square distribution
  # mean (mu) = Expected value E(X) = n
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (number) #################
  # its mean (mu)
  #
  ############# usage ##################
  #
  # t5c_chi_distribution_mean(n = 5) # 5
  #
  ############# notes ############
  # exact analytical formula
  #
  if (n <= 0) stop("Degrees of freedom 'n' must be strictly greater than 0.")
  
  n
}

t5c_chi_distribution_expected_value <- function(n){
  ############# description ############ 
  # function for obtaining the expected value of a chi-square distribution
  # Expected value E(X) = mean (mu) = n
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (number) #################
  # its expected value E(X)
  #
  ############# usage ##################
  # t5c_chi_distribution_expected_value(n = 5) # 5
  #
  
  t5c_chi_distribution_mean(n)
}

t5c_chi_distribution_variance <- function(n){
  ############# description ############ 
  # function for obtaining the variance of a chi-square distribution
  # sigma^2 = Var(X) = 2 * n
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (number) #################
  # its variance Var(X)
  #
  ############# usage ##################
  # t5c_chi_distribution_variance(n = 5) # 10
  #
  
  if (n <= 0) stop("Degrees of freedom 'n' must be strictly greater than 0.")
  
  2 * n
}

t5c_chi_distribution_standard_deviation <- function(n){
  ############# description ############ 
  # function for obtaining the standard deviation of a chi-square distribution
  # sigma = +sqrt(sigma^2) = sqrt(2 * n)
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (number) #################
  # its standard deviation (sigma)
  #
  ############# usage ##################
  # t5c_chi_distribution_standard_deviation(n = 8) # 4
  #
  
  sqrt(t5c_chi_distribution_variance(n))
}

t5c_chi_distribution_mode <- function(n){
  ############# description ############ 
  # finds the mode of a chi-square distribution
  # Mode (Mo) = max(n - 2, 0)
  # For n <= 2, the density is strictly decreasing for x > 0, so the mode is at 0.
  # For n > 2, the distribution has a unique interior peak at n - 2.
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (number) #################
  # returns the mode (Mo)
  #
  ############# usage ##################
  #
  # t5c_chi_distribution_mode(n = 5) # 3
  # t5c_chi_distribution_mode(n = 1) # 0
  #
  ############# notes ############
  # exact analytical formula; note that for n < 2, density approaches Inf as x -> 0+
  #
  if (n <= 0) stop("Degrees of freedom 'n' must be strictly greater than 0.")
  
  max(n - 2, 0)
}

t5c_chi_distribution_quantile <- function(n, p){
  ############# description ############ 
  # finds a quantile (or percentile) of a chi-square distribution
  # Solves F(x) = p using the inverse cumulative distribution function (qchisq)
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  # p: probability value between 0 and 1 (e.g., 0.25, 0.5, 0.75)
  #
  ############# output (number) #################
  # returns the x value corresponding to the p-th quantile
  #
  ############# usage ##################
  # t5c_chi_distribution_quantile(n = 4, p = 0.95) # 9.487729
  #
  if (n <= 0) stop("Degrees of freedom 'n' must be strictly greater than 0.")
  if (p < 0 || p > 1) stop("Probability 'p' must be between 0 and 1.")
  
  stats::qchisq(p, df = n)
}

t5c_chi_distribution_median <- function(n){
  ############# description ############ 
  # finds the median (Me) of a chi-square distribution
  # No closed-form expression exists
  # Computed exactly via the quantile function at p = 0.5
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (number) #################
  # returns the median (Me)
  #
  ############# usage ##################
  #
  # t5c_chi_distribution_median(n = 4) # 3.356694
  #
  ############# notes ############
  # unlike uniform and normal distributions, chi-square is right-skewed: mode <= median < mean
  #
  t5c_chi_distribution_quantile(n, p = 0.5)
}

t5c_chi_distribution_IQR <- function(n){
  ############# description ############ 
  # finds the interquartile range (IQR or Rc) of a chi-square distribution
  # IQR = Q3 - Q1
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (number) #################
  # returns the interquartile range (Q3 - Q1)
  #
  ############# usage ##################
  #
  # t5c_chi_distribution_IQR(n = 4) # 3.455779
  #
  ############# notes ############
  # computed via Q3 - Q1 using t5c_chi_distribution_quantile
  #
  q1 <- t5c_chi_distribution_quantile(n, p = 0.25)
  q3 <- t5c_chi_distribution_quantile(n, p = 0.75)
  q3 - q1
}

##### +++++ STUDENT'S T-DISTRIBUTION +++++ ##############################################################

t5c_get_studentst_distribution_density_function <- function(n){
  ############# description ############ 
  # function that generates a density function for a Student's t-distribution T ~ t(n)
  # 
  # If Z ~ N(0,1) and X ~ chi2(n), both independent T distribution is defined as
  # T(n) = Z / sqrt(X/n)
  # 
  # properties:
  # mean (mu) = 0 for n > 1 (undefined otherwise)
  # median (Me) = mode (Mo) = 0 for all n > 0
  # variance (sigma^2) = n / (n - 2) for n > 2 (Inf for 1 < n <= 2, undefined for n <= 1)
  # 
  # also symetric with respect its mean mu
  # slightly more platykurtic than standard normal distribution
  # as n increases, it tends towards the standard normal distribution, almost identical for n>=30
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (function) #################
  # a density function fx (f(x))
  #
  ############# usage ##################
  #
  # fx <- t5c_get_studentst_distribution_density_function(n = 5)
  # fx(0) # 0.3796067
  # fx(1) # 0.2196798
  #
  
  if (n <= 0) stop("Degrees of freedom 'n' must be strictly greater than 0.")
  
  function(x){
    stats::dt(x, df = n)
  }
}

t5c_get_studentst_distribution_distribution_function <- function(n){
  ############# description ############ 
  # function that generates a cumulative distribution function (CDF) for a Student's t-distribution
  # F(x) = P(T <= x) for all x in (-Inf, Inf)
  #
  # properties:
  # mean (mu) = 0 for n > 1
  # median (Me) = mode (Mo) = 0
  # variance (sigma^2) = n / (n - 2) for n > 2
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (function) #################
  # a cumulative distribution function Fx (F(x))
  #
  ############# usage ##################
  #
  # Fx <- t5c_get_studentst_distribution_distribution_function(n = 5)
  # Fx(0)    # 0.5
  # Fx(2.015) # 0.9499944
  #
  
  if (n <= 0) stop("Degrees of freedom 'n' must be strictly greater than 0.")
  
  function(x){
    stats::pt(x, df = n)
  }
}


t5c_studentst_distribution_mean <- function(n){
  ############# description ############ 
  # function for obtaining the mean of a Student's t-distribution
  # mean (mu) = Expected value E(X) = 0 for n > 1, undefined (NaN) for n <= 1
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (number or NaN + message) #################
  # its mean (0) if n > 1, or NaN with a message if n <= 1
  #
  ############# usage ##################
  #
  # t5c_studentst_distribution_mean(n = 5) # 0
  # t5c_studentst_distribution_mean(n = 1) # NaN (Cauchy distribution)
  #
  ############# notes ############
  # For n = 1, the mean does not exist
  #
  if (n <= 0) stop("Degrees of freedom 'n' must be strictly greater than 0.")
  
  if (n <= 1) {
    message("Mean is undefined (NaN) for n <= 1.")
    return(NaN)
  }
  
  0
}

t5c_studentst_distribution_expected_value <- function(n){
  ############# description ############ 
  # function for obtaining the expected value of a Student's t-distribution
  # Expected value E(X) = mean (mu) = 0 for n > 1, undefined (NaN) for n <= 1
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (number or NaN + message) #################
  # its expected value E(X)
  #
  ############# usage ##################
  # t5c_studentst_distribution_expected_value(n = 5) # 0
  
  t5c_studentst_distribution_mean(n)
}

t5c_studentst_distribution_variance <- function(n){
  ############# description ############ 
  # function for obtaining the variance of a Student's t-distribution
  # sigma^2 = Var(X) = n / (n - 2) for n > 2
  # For 1 < n <= 2, variance is Inf; for n <= 1, variance is undefined (NaN)
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (number, Inf, or NaN + message) #################
  # its variance Var(X)
  #
  ############# usage ##################
  # t5c_studentst_distribution_variance(n = 4) # 2
  # t5c_studentst_distribution_variance(n = 2) # Inf
  # t5c_studentst_distribution_variance(n = 1) # NaN
  #
  ############# notes ############
  # exact analytical piecewise definition based on degrees of freedom
  
  if (n <= 0) stop("Degrees of freedom 'n' must be strictly greater than 0.")
  
  if (n <= 1) {
    message("Variance is undefined (NaN) for n <= 1.")
    return(NaN)
  }
  
  if (n <= 2) {
    message("Variance is infinite (Inf) for 1 < n <= 2.")
    return(Inf)
  }
  
  n / (n - 2)
}

t5c_studentst_distribution_standard_deviation <- function(n){
  ############# description ############ 
  # function for obtaining the standard deviation of a Student's t-distribution
  # sigma = +sqrt(sigma^2) = sqrt(n / (n - 2)) for n > 2
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (number, Inf, or NaN + message) #################
  # its standard deviation (sigma)
  #
  ############# usage ##################
  # t5c_studentst_distribution_standard_deviation(n = 4) # 1.414214
  #
  
  sqrt(t5c_studentst_distribution_variance(n))
}

t5c_studentst_distribution_mode <- function(n){
  ############# description ############ 
  # finds the mode of a Student's t-distribution
  # Because the t-distribution is unimodal and symmetric around 0 for all n > 0,
  # Mode (Mo) = Median (Me) = 0
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (number) #################
  # returns the unique mode (0)
  #
  ############# usage ##################
  # t5c_studentst_distribution_mode(n = 5) # 0
  # t5c_studentst_distribution_mode(n = 1) # 0
  # 
  
  if (n <= 0) stop("Degrees of freedom 'n' must be strictly greater than 0.")
  
  0
}

t5c_studentst_distribution_quantile <- function(n, p){
  ############# description ############ 
  # finds a quantile (or percentile) of a Student's t-distribution
  # Solves F(x) = p using the inverse CDF (qt)
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  # p: probability value between 0 and 1 (e.g., 0.25, 0.5, 0.75)
  #
  ############# output (number) #################
  # returns the x value corresponding to the p-th quantile
  #
  ############# usage ##################
  # t5c_studentst_distribution_quantile(n = 5, p = 0.975) # 2.570582
  #
  
  if (n <= 0) stop("Degrees of freedom 'n' must be strictly greater than 0.")
  if (p < 0 || p > 1) stop("Probability 'p' must be between 0 and 1.")
  
  stats::qt(p, df = n)
}

t5c_studentst_distribution_median <- function(n){
  ############# description ############ 
  # finds the median (Me) of a Student's t-distribution
  # Because the distribution is symmetric around 0 for all n > 0,
  # Median (Me) = Mode (Mo) = quantile 0.5 = 0
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (number) #################
  # returns the median (0)
  #
  ############# usage ##################
  #
  # t5c_studentst_distribution_median(n = 5) # 0
  #
  ############# notes ############
  # Exists and equals 0 for all n > 0, even when n <= 1 (where mean is undefined)
  #
  
  if (n <= 0) stop("Degrees of freedom 'n' must be strictly greater than 0.")
  
  0
}

t5c_studentst_distribution_IQR <- function(n){
  ############# description ############ 
  # finds the interquartile range (IQR or Rc) of a Student's t-distribution
  # IQR = Q3 - Q1
  #
  ############# input ##################
  # n: degrees of freedom, strictly positive number (n > 0)
  #
  ############# output (number) #################
  # returns the interquartile range (Q3 - Q1)
  #
  ############# usage ##################
  # t5c_studentst_distribution_IQR(n = 5) # 1.453388
  #
  
  q1 <- t5c_studentst_distribution_quantile(n, p = 0.25)
  q3 <- t5c_studentst_distribution_quantile(n, p = 0.75)
  q3 - q1
}
##### +++++ FISHER-SNEDECOR F-DISTRIBUTION +++++ ##############################################################

t5c_get_fisherf_distribution_density_function <- function(m, n){
  ############# description ############ 
  # function that generates a density function for a Fisher-Snedecor F-distribution X ~ F(m, n)
  # 
  # If X ~ chi2(m) and Y ~ chi2(n), both independent
  # F = (X/m) / (Y/n)
  # following a distribution with m and n degrees of freedom 
  #
  # properties:
  # mean (mu) = n/(n-2)
  # sigma^2 = 2n^2 * (m+n-2) / (m * (n - 2)^2 * (n-4)) if n>4
  # 
  # it is not defined for negative values
  # 
  # (by definition) F(m,n) = 1/F(n,m)
  # 
  # (using that last definition) if we call f(m,n)_p the value that satisfies
  # P(F(m,n) <= f(m,n)_p) = p then it holds that
  # f(m,n)_p = 1 / f(n,m)_(1-p)
  #
  ############# input ##################
  # m: numerator degrees of freedom (d1), strictly positive number (m > 0)
  # n: denominator degrees of freedom (d2), strictly positive number (n > 0)
  #
  ############# output (function) #################
  # a density function fx (f(x))
  #
  ############# usage ##################
  #
  # fx <- t5c_get_fisherf_distribution_density_function(m = 5, n = 10)
  # fx(1)  # 0.5629393
  # fx(-1) # 0
  #
  
  if (m <= 0) stop("Numerator degrees of freedom 'm' must be strictly greater than 0.")
  if (n <= 0) stop("Denominator degrees of freedom 'n' must be strictly greater than 0.")
  
  function(x){
    stats::df(x, df1 = m, df2 = n)
  }
}

t5c_get_fisherf_distribution_distribution_function <- function(m, n){
  ############# description ############ 
  # function that generates a cumulative distribution function (CDF) for a Fisher-Snedecor F-distribution
  # F(x) = P(X <= x) = I_{(d1 * x) / (d1 * x + d2)}(d1 / 2, d2 / 2) for x > 0, 0 for x <= 0
  #
  # properties:
  # mean (mu) = d2 / (d2 - 2) for d2 > 2
  # variance (sigma^2) = (2 * d2^2 * (d1 + d2 - 2)) / (d1 * (d2 - 2)^2 * (d2 - 4)) for d2 > 4
  #
  ############# input ##################
  # m: numerator degrees of freedom (d1), strictly positive number (m > 0)
  # n: denominator degrees of freedom (d2), strictly positive number (n > 0)
  #
  ############# output (function) #################
  # a cumulative distribution function Fx (F(x))
  #
  ############# usage ##################
  #
  # Fx <- t5c_get_fisherf_distribution_distribution_function(m = 5, n = 10)
  # Fx(-1)   # 0
  # Fx(3.33) # 0.9501538
  #
  
  if (m <= 0) stop("Numerator degrees of freedom 'm' must be strictly greater than 0.")
  if (n <= 0) stop("Denominator degrees of freedom 'n' must be strictly greater than 0.")
  
  function(x){
    stats::pf(x, df1 = m, df2 = n)
  }
}


t5c_fisherf_distribution_mean <- function(m, n){
  ############# description ############ 
  # function for obtaining the mean of a Fisher-Snedecor F-distribution
  # mean (mu) = Expected value E(X) = d2 / (d2 - 2) for d2 > 2, undefined (NaN) for d2 <= 2
  #
  ############# input ##################
  # m: numerator degrees of freedom (d1), strictly positive number (m > 0)
  # n: denominator degrees of freedom (d2), strictly positive number (n > 0)
  #
  ############# output (number or NaN + message) #################
  # its mean (mu) if n > 2, or NaN with a message if n <= 2
  #
  ############# usage ##################
  #
  # t5c_fisherf_distribution_mean(m = 5, n = 10) # 1.25
  # t5c_fisherf_distribution_mean(m = 5, n = 2)  # NaN
  #
  ############# notes ############
  # Depends only on denominator degrees of freedom n; undefined when n <= 2
  #
  if (m <= 0) stop("Numerator degrees of freedom 'm' must be strictly greater than 0.")
  if (n <= 0) stop("Denominator degrees of freedom 'n' must be strictly greater than 0.")
  
  if (n <= 2) {
    message("Mean is undefined (NaN) for n <= 2.")
    return(NaN)
  }
  
  n / (n - 2)
}

t5c_fisherf_distribution_expected_value <- function(m, n){
  ############# description ############ 
  # function for obtaining the expected value of a Fisher-Snedecor F-distribution
  # Expected value E(X) = mean (mu) = d2 / (d2 - 2) for d2 > 2, undefined (NaN) for d2 <= 2
  #
  ############# input ##################
  # m: numerator degrees of freedom (d1), strictly positive number (m > 0)
  # n: denominator degrees of freedom (d2), strictly positive number (n > 0)
  #
  ############# output (number or NaN + message) #################
  # its expected value E(X)
  #
  ############# usage ##################
  # t5c_fisherf_distribution_expected_value(m = 5, n = 10) # 1.25
  #
  
  t5c_fisherf_distribution_mean(m, n)
}

t5c_fisherf_distribution_variance <- function(m, n){
  ############# description ############ 
  # function for obtaining the variance of a Fisher-Snedecor F-distribution
  # sigma^2 = Var(X) = (2 * d2^2 * (d1 + d2 - 2)) / (d1 * (d2 - 2)^2 * (d2 - 4)) for d2 > 4
  # For 2 < n <= 4, variance is Inf; for n <= 2, variance is undefined (NaN)
  #
  ############# input ##################
  # m: numerator degrees of freedom (d1), strictly positive number (m > 0)
  # n: denominator degrees of freedom (d2), strictly positive number (n > 0)
  #
  ############# output (number, Inf, or NaN + message) #################
  # its variance Var(X)
  #
  ############# usage ##################
  # t5c_fisherf_distribution_variance(m = 5, n = 10) # 0.5078125
  # t5c_fisherf_distribution_variance(m = 5, n = 4)  # Inf
  # t5c_fisherf_distribution_variance(m = 5, n = 2)  # NaN
  #
  ############# notes ############
  # exact analytical piecewise definition based on denominator degrees of freedom n
  #
  if (m <= 0) stop("Numerator degrees of freedom 'm' must be strictly greater than 0.")
  if (n <= 0) stop("Denominator degrees of freedom 'n' must be strictly greater than 0.")
  
  if (n <= 2) {
    message("Variance is undefined (NaN) for n <= 2.")
    return(NaN)
  }
  
  if (n <= 4) {
    message("Variance is infinite (Inf) for 2 < n <= 4.")
    return(Inf)
  }
  
  (2 * (n^2) * (m + n - 2)) / (m * ((n - 2)^2) * (n - 4))
}

t5c_fisherf_distribution_standard_deviation <- function(m, n){
  ############# description ############ 
  # function for obtaining the standard deviation of a Fisher-Snedecor F-distribution
  # sigma = +sqrt(sigma^2) for n > 4
  #
  ############# input ##################
  # m: numerator degrees of freedom (d1), strictly positive number (m > 0)
  # n: denominator degrees of freedom (d2), strictly positive number (n > 0)
  #
  ############# output (number, Inf, or NaN + message) #################
  # its standard deviation (sigma)
  #
  ############# usage ##################
  # t5c_fisherf_distribution_standard_deviation(m = 5, n = 10) # 0.7126096
  #
  
  sqrt(t5c_fisherf_distribution_variance(m, n))
}

t5c_fisherf_distribution_mode <- function(m, n){
  ############# description ############ 
  # finds the mode of a Fisher-Snedecor F-distribution
  # Mode (Mo) = ((d1 - 2) / d1) * (d2 / (d2 + 2)) for d1 > 2, and 0 for d1 <= 2
  #
  ############# input ##################
  # m: numerator degrees of freedom (d1), strictly positive number (m > 0)
  # n: denominator degrees of freedom (d2), strictly positive number (n > 0)
  #
  ############# output (number) #################
  # returns the mode (Mo)
  #
  ############# usage ##################
  #
  # t5c_fisherf_distribution_mode(m = 5, n = 10) # 0.5
  # t5c_fisherf_distribution_mode(m = 2, n = 10) # 0
  #
  ############# notes ############
  # exact analytical formula; for m < 2, density approaches Inf as x -> 0+
  #
  
  if (m <= 0) stop("Numerator degrees of freedom 'm' must be strictly greater than 0.")
  if (n <= 0) stop("Denominator degrees of freedom 'n' must be strictly greater than 0.")
  
  if (m <= 2) {
    return(0)
  }
  
  ((m - 2) / m) * (n / (n + 2))
}

t5c_fisherf_distribution_quantile <- function(m, n, p){
  ############# description ############ 
  # finds a quantile (or percentile) of a Fisher-Snedecor F-distribution
  # Solves F(x) = p using the inverse CDF (qf)
  #
  ############# input ##################
  # m: numerator degrees of freedom (d1), strictly positive number (m > 0)
  # n: denominator degrees of freedom (d2), strictly positive number (n > 0)
  # p: probability value between 0 and 1 (e.g., 0.25, 0.5, 0.75)
  #
  ############# output (number) #################
  # returns the x value corresponding to the p-th quantile
  #
  ############# usage ##################
  # t5c_fisherf_distribution_quantile(m = 5, n = 10, p = 0.95) # 3.325835
  #
  
  if (m <= 0) stop("Numerator degrees of freedom 'm' must be strictly greater than 0.")
  if (n <= 0) stop("Denominator degrees of freedom 'n' must be strictly greater than 0.")
  if (p < 0 || p > 1) stop("Probability 'p' must be between 0 and 1.")
  
  stats::qf(p, df1 = m, df2 = n)
}

t5c_fisherf_distribution_median <- function(m, n){
  ############# description ############ 
  # finds the median (Me) of a Fisher-Snedecor F-distribution
  # Computed via the quantile function at p = 0.5 (no elementary closed-form expression)
  #
  ############# input ##################
  # m: numerator degrees of freedom (d1), strictly positive number (m > 0)
  # n: denominator degrees of freedom (d2), strictly positive number (n > 0)
  #
  ############# output (number) #################
  # returns the median (Me)
  #
  ############# usage ##################
  # t5c_fisherf_distribution_median(m = 5, n = 10) # 0.9319332
  
  t5c_fisherf_distribution_quantile(m, n, p = 0.5)
}

t5c_fisherf_distribution_IQR <- function(m, n){
  ############# description ############ 
  # finds the interquartile range (IQR or Rc) of a Fisher-Snedecor F-distribution
  # IQR = Q3 - Q1
  #
  ############# input ##################
  # m: numerator degrees of freedom (d1), strictly positive number (m > 0)
  # n: denominator degrees of freedom (d2), strictly positive number (n > 0)
  #
  ############# output (number) #################
  # returns the interquartile range (Q3 - Q1)
  #
  ############# usage ##################
  # t5c_fisherf_distribution_IQR(m = 5, n = 10) # 1.07778
  #
  
  q1 <- t5c_fisherf_distribution_quantile(m, n, p = 0.25)
  q3 <- t5c_fisherf_distribution_quantile(m, n, p = 0.75)
  q3 - q1
}


##### +++++ STANDARDIZATION (Z-SCORE TRANSFORMATION) +++++ ##############################################################

t5c_standardize_normal_value <- function(x, mu, sigma){
  ############# description ############ 
  # standardizes a value x from a normal distribution X ~ N(mu, sigma)
  # into a standard normal variable Z ~ N(0, 1)
  # 
  #
  # Theorem (Standardization):
  # If X ~ N(mu, sigma), then Z = (X - mu) / sigma ~ N(0, 1)
  #
  # usage:
  # given that z = (x - mu) / sigma
  # 
  # use z to look up probabilities in the Standard Normal table Phi(z) 
  # (use t5c_get_STANDARD_normal_distribution_distribution_function(), it is Phi(z) in reality)
  #
  # Inverse transformation (un-standarizing / finding x from z):
  # x = mu + z * sigma
  #
  ############# input ##################
  # x: numeric value (or numeric vector) from X ~ N(mu, sigma) to standardize
  # mu: mean of the normal distribution (real number)
  # sigma: standard deviation of the normal distribution (strictly positive number, sigma > 0)
  #
  ############# output (number + console log) #################
  # prints the step-by-step z-score calculation and returns the standardized value z
  #
  ############# usage ##################
  #
  # # Example 1: X ~ N(mu = 100, sigma = 15), find z for x = 130
  # z <- t5c_standardize_normal_value(x = 130, mu = 100, sigma = 15) # 2
  #
  # # Then query the standard normal CDF Fz(z) = P(Z <= 2):
  # Fz <- t5c_get_normal_distribution_distribution_function(0, 1)
  # t5c_complete_Fx_P_a_x_b_eq_c(Fz, op2 = "<=", b = z) # P(Z <= 2) = 0.9772499
  #
  #
  # # Example 2: Vectorized standardization of multiple values
  # t5c_standardize_normal_value(x = c(85, 100, 115), mu = 100, sigma = 15) # -1, 0, 1
  #
  
  if (!is.numeric(x) || any(is.na(x))) stop("'x' must be a numeric value or vector without NAs.")
  if (!is.numeric(mu) || length(mu) != 1 || is.na(mu)) stop("'mu' must be a single real number.")
  if (!is.numeric(sigma) || length(sigma) != 1 || is.na(sigma) || sigma <= 0) {
    stop("'sigma' must be a single strictly positive number (sigma > 0).")
  }
  
  z <- (x - mu) / sigma
  
  if (length(x) == 1) {
    message(sprintf(
      "Z = (X - mu) / sigma = (%.4f - %.4f) / %.4f = %.6f  ~ N(0, 1)",
      x, mu, sigma, z
    ))
  } else {
    message(sprintf(
      "Standardized %d values using Z = (X - %.4f) / %.4f  ~ N(0, 1)",
      length(x), mu, sigma
    ))
  }
  
  return(z)
}

##### +++++ APPROXIMATIONS +++++ ##############################################################

t5c_aproximate_binomial_distribution_to_normal_distribution <- function(n, p, type = "density"){
  ############# description ############ 
  # approximates a discrete Binomial distribution X ~ Bin(n, p)
  # with a continuous Normal distribution Y ~ N(mu = n * p, sigma = sqrt(n * p * (1 - p)))
  # 
  # q = (1 - p)
  #
  # validity check:
  # Approximation accurate when 
  # n * p >= 5
  # n * (1 - p) >= 5 
  # n large (n >= 30 maomeno)
  # 
  # IMPORTANT: Continuity Correction (discrete X -> continuous Y):
  # When computing probabilities with t5c_complete_Fx_P_a_x_b_eq_c(Fx, ...),
  # you MUST adjust integer bounds by +-0.5 before querying the continuous CDF Fx:
  #   P(X = a)      -> P(a - 0.5 <= Y <= a + 0.5)
  #   P(a < X < b)  -> P(a + 0.5 <= Y <= b - 0.5)
  #   P(a <= X <= b)-> P(a - 0.5 <= Y <= b + 0.5)
  #   P(a < X <= b) -> P(a + 0.5 <= Y <= b + 0.5)
  #   P(a <= X < b) -> P(a - 0.5 <= Y <= b - 0.5)
  #   P(X <= b)     -> P(Y <= b + 0.5)
  #   P(X < b)      -> P(Y <= b - 0.5)
  #   P(X >= a)     -> P(Y >= a - 0.5)
  #   P(X > a)      -> P(Y >= a + 0.5)
  #
  ############# input ##################
  # n: number of independent trials (positive integer, n >= 1)
  # p: probability of success on each trial (0 < p < 1)
  # type: "density" to return PDF fx (default), or "distribution" to return CDF Fx
  #       (set type = "distribution" when passing directly into t5c_complete_Fx_P_a_x_b_eq_c)
  #
  ############# output (function + console reminder) #################
  # prints approximation parameters and continuity correction reminder to console,
  # and returns the approximated Normal PDF fx or CDF Fx
  #
  ############# usage ##################
  #
  # # Example: X ~ Binomial(n = 100, p = 0.4), approximate P(35 <= X <= 45)
  # Fx <- t5c_aproximate_binomial_distribution_to_normal_distribution(n = 100, p = 0.4, type = "distribution")
  #
  # # Apply continuity correction: P(35 <= X <= 45) -> P(34.5 <= Y <= 45.5)
  # t5c_complete_Fx_P_a_x_b_eq_c(Fx, a = 34.5, op1 = "<=", op2 = "<=", b = 45.5)
  #
  # # Example: approximate P(X = 40) -> P(39.5 <= Y <= 40.5)
  # t5c_complete_Fx_P_a_x_b_eq_c(Fx, a = 39.5, op1 = "<=", op2 = "<=", b = 40.5)
  #
  
  type <- match.arg(type)
  
  if (n <= 0 || n %% 1 != 0) stop("'n' must be a positive integer.")
  if (p <= 0 || p >= 1) stop("'p' must be strictly between 0 and 1 (0 < p < 1).")
  
  mu <- n * p
  sigma <- sqrt(n * p * (1 - p))
  
  if (n * p < 5 || n * (1 - p) < 5) {
    warning(sprintf(
      "Binomial-to-Normal approximation may be inaccurate: n*p = %.2f and n*(1-p) = %.2f (both should typically be >= 5).",
      n * p, n * (1 - p)
    ))
  }
  
  message(sprintf(
    paste0(
      "Approximating Bin(n = %d, p = %.4f) -> Normal(mu = %.4f, sigma = %.4f)\n",
      "REMINDER (Continuity Correction for t5c_complete_Fx_P_a_x_b_eq_c):\n",
      "  P(X = a)       -> P(a - 0.5 <= Y <= a + 0.5)\n",
      "  P(a < X < b)   -> P(a + 0.5 <= Y <= b - 0.5)\n",
      "  P(a <= X <= b) -> P(a - 0.5 <= Y <= b + 0.5)\n",
      "  P(a < X <= b)  -> P(a + 0.5 <= Y <= b + 0.5)\n",
      "  P(a <= X < b)  -> P(a - 0.5 <= Y <= b - 0.5)\n",
      "  P(X <= b)      -> P(Y <= b + 0.5)   |   P(X < b) -> P(Y <= b - 0.5)\n",
      "  P(X >= a)      -> P(Y >= a - 0.5)   |   P(X > a) -> P(Y >= a + 0.5)"
    ),
    n, p, mu, sigma
  ))
  
  if (type == "distribution") {
    return(t5c_get_normal_distribution_distribution_function(mu = mu, sigma = sigma))
  }
  
  t5c_get_normal_distribution_density_function(mu = mu, sigma = sigma)
}


##### +++++++++++ ##############################################################

t5c_aproximate_poisson_distribution_to_normal_distribution <- function(lambda, type = "density"){
  ############# description ############ 
  # approximates a discrete Poisson distribution X ~ Pois(lambda)
  # with a continuous Normal distribution Y ~ N(mu = lambda, sigma = sqrt(lambda))
  #
  # validity check:
  # Approximation cacurate when lambda >= 10
  #
  # IMPORTANT: Continuity Correction (discrete X -> continuous Y):
  # When computing probabilities with t5c_complete_Fx_P_a_x_b_eq_c(Fx, ...),
  # you MUST adjust integer bounds by +-0.5 before querying the continuous CDF Fx:
  #   P(X = a)      -> P(a - 0.5 <= Y <= a + 0.5)
  #   P(a < X < b)  -> P(a + 0.5 <= Y <= b - 0.5)
  #   P(a <= X <= b)-> P(a - 0.5 <= Y <= b + 0.5)
  #   P(a < X <= b) -> P(a + 0.5 <= Y <= b + 0.5)
  #   P(a <= X < b) -> P(a - 0.5 <= Y <= b - 0.5)
  #   P(X <= b)     -> P(Y <= b + 0.5)
  #   P(X < b)      -> P(Y <= b - 0.5)
  #   P(X >= a)     -> P(Y >= a - 0.5)
  #   P(X > a)      -> P(Y >= a + 0.5)
  #
  ############# input ##################
  # lambda: rate / mean parameter of the Poisson distribution (strictly positive number, lambda > 0)
  # type: "density" to return PDF fx (default), or "distribution" to return CDF Fx
  #       (set type = "distribution" when passing directly into t5c_complete_Fx_P_a_x_b_eq_c)
  #
  ############# output (function + console reminder) #################
  # prints approximation parameters and continuity correction reminder to console,
  # and returns the approximated Normal PDF fx or CDF Fx
  #
  ############# usage ##################
  #
  # # Example: X ~ Pois(lambda = 25), approximate P(20 <= X <= 30)
  # Fx <- t5c_aproximate_poisson_distribution_to_normal_distribution(lambda = 25, type = "distribution")
  #
  # # Apply continuity correction: P(20 <= X <= 30) -> P(19.5 <= Y <= 30.5)
  # t5c_complete_Fx_P_a_x_b_eq_c(Fx, a = 19.5, op1 = "<=", op2 = "<=", b = 30.5)
  #
  # # Example: approximate P(X > 28) -> P(Y >= 28.5)
  # t5c_complete_Fx_P_a_x_b_eq_c(Fx, op2 = ">=", b = 28.5)
  #
  
  type <- match.arg(type)
  
  if (lambda <= 0) stop("'lambda' must be strictly greater than 0.")
  
  mu <- lambda
  sigma <- sqrt(lambda)
  
  if (lambda < 10) {
    warning(sprintf(
      "Poisson-to-Normal approximation may be inaccurate: lambda = %.2f (typically requires lambda >= 10).",
      lambda
    ))
  }
  
  message(sprintf(
    paste0(
      "Approximating Pois(lambda = %.4f) -> Normal(mu = %.4f, sigma = %.4f)\n",
      "REMINDER (Continuity Correction for t5c_complete_Fx_P_a_x_b_eq_c):\n",
      "  P(X = a)       -> P(a - 0.5 <= Y <= a + 0.5)\n",
      "  P(a < X < b)   -> P(a + 0.5 <= Y <= b - 0.5)\n",
      "  P(a <= X <= b) -> P(a - 0.5 <= Y <= b + 0.5)\n",
      "  P(a < X <= b)  -> P(a + 0.5 <= Y <= b + 0.5)\n",
      "  P(a <= X < b)  -> P(a - 0.5 <= Y <= b - 0.5)\n",
      "  P(X <= b)      -> P(Y <= b + 0.5)   |   P(X < b) -> P(Y <= b - 0.5)\n",
      "  P(X >= a)      -> P(Y >= a - 0.5)   |   P(X > a) -> P(Y >= a + 0.5)"
    ),
    lambda, mu, sigma
  ))
  
  if (type == "distribution") {
    return(t5c_get_normal_distribution_distribution_function(mu = mu, sigma = sigma))
  }
  
  t5c_get_normal_distribution_density_function(mu = mu, sigma = sigma)
}
