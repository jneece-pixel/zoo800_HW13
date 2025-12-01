library(tidyverse)

dragons <- read.csv("dragon_data.csv")

## Objective 1: Estimate the parameters of the linear regression of
## area burned on dragon size using the analytical solution to the LR 

plot(dragons$size, dragons$acres_on_fire)

#making the matrix of x values (size)
X_mat <- matrix(data = c(rep(1, 50), dragons$size), 
                nrow = 50, ncol = 2, 
                byrow = F)

# solving for beta_hat
b_analytical<- solve(t(X_mat)%*%X_mat) %*% 
  (t(X_mat)%*%dragons$acres_on_fire)

print(b_analytical)

## Objective 2: Estimate the parameters using orginary least
## squares based on: 

## A grid search: estimate slope and intercept to nearest 0.1
grid_intercept <- c(-1.1, -1.2, -1.3, -1.4, -1.5)
grid_slope <- c(1.1, 1.2, 1.3, 1.4, 1.5)

ss_err <- function(intercept, slope, x, y) {
  sum((intercept + slope*x-y)^2)
}

grid_matrix <- data.frame()
for (i in 1:length(grid_intercept)) {
  for (j in 1:length(grid_slope)) { 
   resid_ss <- ss_err(intercept = grid_intercept[i], 
                       slope = grid_slope[j], 
                       x = dragons$size, 
                       y = dragons$acres_on_fire)
   grid_matrix[i,j] <- resid_ss
   resid_ss <- NULL
  }
}

colnames(grid_matrix) <- grid_slope
row.names(grid_matrix)<- grid_intercept

## having R give me the name of the row and column where the minimum value is 
## stored
min(grid_matrix)
## Minimum sum of squared residuals was 1144.264, which occurred when 
## slope = 1.3 and intercept = -1.1

## Based on Optimization using the optim() function
min_RSS <- function(par, data) {
  with(data, sum((par[1] + par[2]*x-y)^2))
} # objective function

initial_params <- c(-1,1) # initial parameters

result<- optim(par = initial_params, fn = min_RSS, 
               data = data.frame(x = dragons$size, y = dragons$acres_on_fire))
print(result$par) 

## Checking that optimization converged and is not sensitive to starting vals
print(result$convergence) # convergence looks good

plot(dragons$size, dragons$acres_on_fire)
abline(-1.38, 1.35)
## looks pretty good!

least.squares.mod <- lm(acres_on_fire~size, data = dragons)

## Objective 3: Estimate the parameters using maximum likelihood
## based on:

## for objective 3, ML will also include variance, so just use the variance of 
## the residuals from the answer of objective 2

## grid search: 

## making new function to calculate the maximum log likelihood
max_lik <- function(intercept, slope, sigma.squared, x, y) {
  (-length(x)/2)*log(2*3.1415)- (length(x)/2)*log(sigma.squared) - 1/(2*sigma.squared)*sum((y - (intercept+slope*x))^2)
}

grid_likelihood <- data.frame()
for (i in 1:length(grid_intercept)) {
  for (j in 1:length(grid_slope)) { 
    likelihood <- max_lik(intercept = grid_intercept[i], 
                       slope = grid_slope[j], 
                       sigma.squared = var(dragons$acres_on_fire),
                       x = dragons$size, 
                       y = dragons$acres_on_fire)
    grid_likelihood[i,j] <- likelihood
    likelihood <- NULL
  }
}

colnames(grid_likelihood) <- grid_intercept
row.names(grid_likelihood)<- grid_slope

## having R give me the name of the row and column where the maximum likelihood
## val is stored
max(grid_likelihood)
## Maximum likelihood was -182.98, which occurred when 
## slope = 1.1 and intercept = -1.3


## Based on Optimization using the optim() function
initial_params <- c(-1, 1)
sigma.squared = var(dragons$acres_on_fire) # initial parameters
min.loglik <- function(par, data) {
  with(data, (-length(x)/2)*log(2*3.1415)- (length(x)/2)*log(sigma.squared) - 1/(2*sigma.squared)*sum((y - (par[1]+par[2]*x))^2))
} # objective function

result<- optim(par = initial_params, fn = min.loglik,
              data = data.frame(x = dragons$size, y = dragons$acres_on_fire))
print(result$par) ## something funky is definitely going on with the optim method here. 
print(result$value)
print(result$convergence) ## we don't have convergence

## The grid search yielded the same parameter estimates as the least squares method, but there is something
## not right about my optim() function. All other methods of estimating the slope and intercept gave very 
## similar outputs. 
