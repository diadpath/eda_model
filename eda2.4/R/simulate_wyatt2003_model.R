################################################################################
#                       simulate_wyatt2003_model                               #
################################################################################
#
# This function is used to simulate data from the electrofishing model by Wyatt et al. 2003
#

# Define a function to simulate data from the model
simulate_data <- function(M, max_Ki=4, a_mean = 100, a_sd = 25, n_mean = 10, n_sd = 2, c_mean = 5, c_sd = 1) {
  
  # Generate data for simulation
  a <- rnorm(M, mean = a_mean, sd = a_sd) # area for each site
  Ki <- sample(1:max_Ki, M, replace = TRUE) # number of passess site i

  # Define empty lists to store simulated data
  pi <- numeric(M)
  ni <- matrix(NA, nrow = M, ncol = max_Ki + 1)
  data <- data.frame()
  
  # Simulate data according to the model
  for (i in 1:M) {

    pi[i] <- 1 / (1 + exp(-rnorm(1, mean = -0.4, sd = 0.05)))  # Simulate capture probability
    ni[i,1] <- rpois(1,exp(rnorm(1, mean = -2, sd = 1) + log(a[i])))  # Population size before first pass(density*area)
    # loop over the number of passes
    for (j in 1:Ki[i]) {
      ni[i,j+1] <- ni[i,j] - rbinom(1, size = ni[i,j], prob = pi[i])  # Number of fish remaining after each pass
    }
    ci <- ni[,1:max_Ki] - ni[,2:(max_Ki+1)]
    ci[is.na(ci)] <- 0

  }
  # Return simulated data
  return(list(Ki = Ki, max_Ki=max_Ki, pi = pi, ni = ni, M=M, a = a, 
              ci= ci))
}

