library(tidyverse)

dragons <- read.csv("dragon_data.csv")

## Objective 1: Estimate the parameters of the linear regression of
## area burned on dragon size using the analytical solution to the LR 

#making the matrix of x values (size)
X_mat <- matrix(data = c(rep(1, 50), dragons$size), 
                nrow = 50, ncol = 2, 
                byrow = F)

# solving for beta_hat
b_analytical<- solve(t(X_mat)%*%X_mat) %*% 
  (t(X_mat)%*%dragons$acres_on_fire)

print(b_analytical)

