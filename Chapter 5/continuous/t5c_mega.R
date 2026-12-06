##### terms #####
### Distribution function
#
### Density function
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
  # integral from -infinite to x_i of fx dx
  # 
  ############# input ##################
  # a case_when density function fx
  #
  ############# output (case_when function) #################
  # a case_when distribution function F(x)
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
  # mu = mean = expected value = E(X)
  # integral from -Inf to Inf of x * fx dx
  #
  ############# input ##################
  # a case_when function fx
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
  # t5c_density_function_mean(fx) #1.333333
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
  # mu = mean = expected value = E(x) =
  # integral from -Inf to Inf of x * fx dx
  #
  ############# input ##################
  # a case_when function fx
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
  # t5c_density_function_expected_value(fx) #1.333333
  #
  
  t5c_density_function_mean(fx)
}

##### +++++++++++ ##############################################################

t5c_density_function_variance <- function(fx){
  ############# description ############ 
  # function for obtaining the variance of a density function
  # sigma^2 = Var(x) =
  # integral from -Inf to Inf of x^2 * fx dx - mu^2
  #
  ############# input ##################
  # a case_when function fx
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
  # t5c_density_function_variance(fx) #0.2222222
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
  # a case_when function fx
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
