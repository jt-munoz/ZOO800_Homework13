###################
### Homework 13 ###
###################

# Joseph Munoz
# Date: 12/1/2025

# Load in required libraries
library(tidyverse)

# ===== Objective 1 ===== # 

# Load in the dragon data
dragon_data <- read.csv("dragon_data.csv")

# Optional: uncomment to view data
#View(dragon_data)

# Define x and y
x <- dragon_data$size
y <- dragon_data$acres_on_fire

# Create the design matrix X
X <- cbind(1, x)

# Calculate beta_hat using the analytical formula
beta_hat <- solve(t(X) %*% X) %*% (t(X) %*% y)
beta_hat

# Compare with lm() function
dragon_model <- lm(acres_on_fire ~ size, data = dragon_data)
coef(dragon_model)

#The coefficients match, confirming our manual calculation is correct.

# ===== Objective 2 ===== #
#Estimate the parameters of the linear regression of area burned on dragon size using: 

#2a. Grid Search

# Define Sum of Squared Errors (SSE) function
sse <- function(beta0, beta1, x, y) {
  y_hat <- beta0 + beta1 * x
  sum((y - y_hat)^2)
}

# Use the analytical solution to define  search range
b0_center <- coef(dragon_model)[1]
b1_center <- coef(dragon_model)[2]

# Grid of intercept and slope values (step size = 0.1)
beta0_seq <- seq(b0_center - 20, b0_center + 20, by = 0.1)
beta1_seq <- seq(b1_center - 5,  b1_center + 5,  by = 0.1)

grid <- expand.grid(beta0 = beta0_seq,
                    beta1 = beta1_seq)

# Compute SSE for each pair
grid$SSE <- mapply(
  FUN = function(b0, b1) sse(b0, b1, x = x, y = y),
  b0 = grid$beta0,
  b1 = grid$beta1
)

# Best (beta0, beta1) from the grid
best_grid <- grid[which.min(grid$SSE), ]
best_grid

#2b. Optimization using the optim() function

# Define SSE function for optim
sse_par <- function(par, x, y) {
  beta0 <- par[1]
  beta1 <- par[2]
  y_hat <- beta0 + beta1 * x
  sum((y - y_hat)^2)
}

# Starting values for (beta0, beta1)
start_vals <- c(0, 0)

# Optimize using optim()
dragon_optim <- optim(
  par = start_vals,
  fn  = sse_par,
  x   = x,
  y   = y
)

# Estimated parameters from optim
dragon_optim$par        
#c(beta0_hat, beta1_hat)

dragon_optim$convergence 
# Comes back as 0, meaning successful convergence

#c. Verify that optimization routine converged and isn't sensitive to starting values

# Different starting values to test sensitivity
start_list <- list(
  c(0, 0),
  c(-100, 100),
  c(50, -5),
  c(10, 10),
  c(-50, -10)
)

# Function to run optim with given starting parameters
run_optim <- function(start_par) {
  fit <- optim(
    par = start_par,
    fn  = sse_par,
    x   = x,
    y   = y
  )
  c(
    start_beta0 = start_par[1],
    start_beta1 = start_par[2],
    est_beta0   = fit$par[1],
    est_beta1   = fit$par[2],
    convergence = fit$convergence
  )
}

# Run optim for each set of starting values
results_sensitivity <- t(sapply(start_list, run_optim))
results_sensitivity
# Verified that convergence values remain 0 across all starting beta values

# ===== Objective 3 ===== #
#Estimate the parameters of the linear regression of area burned on dragon size using maximum likelihood assuming that the residuals are normally distributed:

#3a. Grid search

# Define Negative Log Likelihood (NLL) function
nll <- function(beta0, beta1, x, y) {
  y_hat <- beta0 + beta1 * x
  residuals <- y - y_hat
  sigma2 <- var(residuals)
  n <- length(y)
  n/2 * log(2 * pi * sigma2) + sum(residuals^2) / (2 * sigma2)
}

# Compute NLL for each pair
grid$NLL <- mapply(
  FUN = function(b0, b1) nll(b0, b1, x = x, y = y),
  b0 = grid$beta0,
  b1 = grid$beta1
)

# Best (beta0, beta1) from the grid
best_grid_nll <- grid[which.min(grid$NLL), ]
best_grid_nll

#3b. Optimization using the optim() function

# Define NLL function for optim
nll_par <- function(par, x, y) {
  beta0 <- par[1]
  beta1 <- par[2]
  y_hat <- beta0 + beta1 * x
  residuals <- y - y_hat
  sigma2 <- var(residuals)
  n <- length(y)
  n/2 * log(2 * pi * sigma2) + sum(residuals^2) / (2 * sigma2)
}

# Optimize using optim()
dragon_nll_optim <- optim(
  par = start_vals,
  fn  = nll_par,
  x   = x,
  y   = y
)

# Estimated parameters from optim
dragon_nll_optim$par        # c(beta0_hat, beta1_hat)
dragon_nll_optim$convergence # Comes back as 0, meaning successful convergence

#3c. Estimate the parameters of the linear regression of area burned on dragon size using maximum likelihood assuming that the residuals are normally distributed and verify that optimization routine converged and isn't sensitive to starting values

# Run optim for each set of starting values
run_nll_optim <- function(start_par) {
  fit <- optim(
    par = start_par,
    fn  = nll_par,
    x   = x,
    y   = y
  )
  c(
    start_beta0 = start_par[1],
    start_beta1 = start_par[2],
    est_beta0   = fit$par[1],
    est_beta1   = fit$par[2],
    convergence = fit$convergence
  )
}

# Different sets of starting values
start_par_list <- list(
  c(-100, -10),
  c(0, 0),
  c(10, 1),
  c(100, -5)
)

# Apply run_nll_optim to each set of starting values
dragon_nll_optim_sensitivity <- t(sapply(start_par_list, run_nll_optim))
dragon_nll_optim_sensitivity
# Verified that convergence values remain 0 across all starting beta values

#Objective 4
#Compare the slope and intercept estimates from the three approaches. Are they the same?
# Combine results into a data frame for comparison
comparison_df <- data.frame(
  Method = c("Analytical", "Grid Search (SSE)", "Optim (SSE)", "Grid Search (NLL)", "Optim (NLL)"),
  Beta0 = c(coef(dragon_model)[1], best_grid$beta0, dragon_optim$par[1], best_grid_nll$beta0, dragon_nll_optim$par[1]),
  Beta1 = c(coef(dragon_model)[2], best_grid$beta1, dragon_optim$par[2], best_grid_nll$beta1, dragon_nll_optim$par[2])
)

# Print comparison
print(comparison_df)
# The estimates from all three approaches are very similar within 0.1, all methods work well for estimating linear regression parameters.

