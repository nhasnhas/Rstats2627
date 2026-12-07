##### terms #####
### Distribution function F(x)
#
### Density function f(x)
# Cannot have negatives values in its domain (doesn't exist x such that f(x)<0)
# 
### How to integrate a case-when function by hand
#
#





##### +++++++++++ ##############################################################

t5c_distribution_function_from_density_function <- function(fx){
  ############# description ############ 
  # function for obtaining 
  # F(x_i) = 
  # P(X ≤ x_i) =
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
  # use library deplyr for building the case when fx function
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
  
  # todo: include normal/uniform distribution formulas?
  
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
  
  # todo: include normal/uniform distribution formulas?
  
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
  
  # todo: include normal/uniform distribution formulas?
  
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
t5c_complete_Fx_P_a_x_b_eq_c <- function(Fx, a, op1, op2, b, c){
  ############# description ############ 
  # function for given Fx, op1, op2 and two of a, b or c, and get the full expression P(a⪋x⪋b)=c
  # ⪋ will match whatever you input, I use the ⪋ symbol to express all posibilities
  #
  ############# input ##################
  # a case_when distribution function Fx (F(x))
  #
  ############# output #################
  # todo
  #
  ############# usage ##################
  # todo
  #
  ############# related functions ############
  # t5c_complete_fx_P_a_x_b_eq_c applies integral from a to b of density function fx
  #
  
  # todo: include normal/uniform distribution formulas?
  
}

t5c_complete_fx_P_a_x_b_eq_c <- function(fx, a, op1, op2, b, c){
  ############# description ############ 
  # function for given fx, op1, op2 and two of a, b or c, and get the full expression P(a⪋x⪋b)=c
  # ⪋ will match whatever you input, I use the ⪋ symbol to express all posibilities
  #
  ############# input ##################
  # a case_when distribution function Fx (F(x))
  #
  ############# output #################
  # todo
  #
  ############# usage ##################
  # todo
  #
  ############# related functions ############
  # t5c_complete_Fx_P_a_x_b_eq_c applies F(b) - F(a), using the distribution function Fx
  #
  
  # todo: include normal/uniform distribution formulas?
}

##### +++++ todo +++++ ##############################################################
t5c_verify_density_function <- function(fx){
  ############# description ############ 
  # function that checks if a density function is valid, that means:
  # - Cannot have negatives values in its domain (doesn't exist x such that f(x)<0)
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
  #   # its total area is 1, but has negative values in its domain
  #
  #   case_when(
  #     x = 0 ~ -1,
  #     x = 1 ~ 2,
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
    warning("Invalid density function: contains negative values in its domain.")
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
t5c_represent_case_when_function <- function(fx){
  ############# description ############ 
  # function for generating the plot of a case when function fx,
  # you can input a density or distribution function,
  # or any other function, as long it is a case when function
  #
  # plot, aka graph, drawing, diagram, representation, ...
  #
  ############# input ##################
  # todo
  #
  ############# output #################
  # todo
  #
  ############# usage ##################
  # todo
  #
  ############# notes ############
  # todo
  #
  
}

##### +++++++++++ ##############################################################
t5c_density_function_mode <- function(fx){
  ############# description ############ 
  # todo
  #
  ############# input ##################
  # todo
  #
  ############# output #################
  # todo
  #
  ############# usage ##################
  # todo
  #
  ############# notes ############
  # todo
  #
  
  # todo: include normal distribution formulas?
  
}

##### +++++++++++ ##############################################################
t5c_distribution_function_median <- function(Fx){
  ############# description ############ 
  # todo
  #
  ############# input ##################
  # todo
  #
  ############# output #################
  # todo
  #
  ############# usage ##################
  # todo
  #
  ############# notes ############
  # todo
  #
  
  # todo: include normal distribution formula?
}

##### +++++++++++ ##############################################################
t5c_distribution_function_IQR <- function(Fx){
  ############# description ############ 
  # todo
  #
  ############# input ##################
  # todo
  #
  ############# output #################
  # todo
  #
  ############# usage ##################
  # todo
  #
  ############# notes ############
  # todo
  #
  
}

##### +++++++++++ ##############################################################
t5c_get_uniform_distribution_density_function <- function(from_a, to_b){
  ############# description ############ 
  # function that generates a when_case density function for a continuous density distribution
  # f(x) = 1/(b − a) for all x in [a, b]
  #
  # properties:
  # mean (mu) = (a + b)/2
  # sigma^2 = (b − a)^2 /12
  #
  ############# input ##################
  # todo
  #
  ############# output #################
  # todo
  #
  ############# usage ##################
  # todo
  #
  ############# notes ############
  # todo
  #
  
}

##### +++++++++++ ##############################################################
t5c_get_normal_distribution_density_function <- function(mu, sigma){
  ############# description ############ 
  # todo
  #
  # properties:
  # todo
  #
  ############# input ##################
  # todo
  #
  ############# output #################
  # todo
  #
  ############# usage ##################
  # todo
  #
  ############# notes ############
  # todo
  #
  
}

##### +++++++++++ ##############################################################
t5c_get_STANDARD_normal_distribution_density_function <- function(){
  ############# description ############ 
  # standard normal distribution = N(0,1)
  # this is a macro for t5c_get_normal_distribution_density_function(0,1)
  #
  # properties:
  # todo
  #
  ############# input ##################
  # todo
  #
  ############# output #################
  # todo
  #
  ############# usage ##################
  # todo
  #
  ############# notes ############
  # todo
  #
  
  t5c_get_normal_distribution_density_function(0,1)
}

##### +++++++++++ ##############################################################

#### todo: decide what to do with standarization, page 27 ####

##### +++++++++++ ##############################################################
t5c_aproximate_binomial_distribution_to_normal_distribution <- function(){
  ############# description ############ 
  # todo
  #
  ############# input ##################
  # todo
  #
  ############# output #################
  # todo
  #
  ############# usage ##################
  # todo
  #
  ############# notes ############
  # todo
  #
 
  
  #todo: REMEMBER THE CONTINUITY CORRECTION PAGE 31!! 
}

##### +++++++++++ ##############################################################
t5c_aproximate_binomial_distribution_to_normal_distribution <- function(){
  ############# description ############ 
  # todo
  #
  ############# input ##################
  # todo
  #
  ############# output #################
  # todo
  #
  ############# usage ##################
  # todo
  #
  ############# notes ############
  # todo
  #
  
  
  #todo: REMEMBER THE CONTINUITY CORRECTION PAGE 31!! 
}

##### +++++++++++ ##############################################################
t5c_ <- function(){
  ############# description ############ 
  # todo
  #
  ############# input ##################
  # todo
  #
  ############# output #################
  # todo
  #
  ############# usage ##################
  # todo
  #
  ############# notes ############
  # todo
  #
  
}

# todo: add chi square Distribution
# todo: add student's T-Distribution
# todo: add Fisher-Snedecor F-Distribution