library(tidyverse)
library(caret)
library(dplyr)
library(Metrics)

# get rmse of linear model
get_rmse <- function(dat) {
  
  # partition data
  test_index <- createDataPartition(dat$y, times=1, p=0.5, list=FALSE)
  test <- dat[test_index,]
  train <- dat[-test_index,]
  
  # train linear model
  fit <- lm(y ~ x, data = train)
  
  # predict using test data
  y_hat <- predict(fit, newdata = data.frame(x = test$x))
  
  # find rmse
  rmse(test$y, y_hat)
}

# get mean and sd of RMSE from linear models
set.seed(1)
n <- c(100, 500, 1000, 5000, 10000)

simulate <- function(n) {
  
  # create data set
  Sigma <- 9*matrix(c(1.0, 0.5, 0.5, 1.0), 2, 2)
  dat <- MASS::mvrnorm(n = n, c(69, 69), Sigma) %>%
    data.frame() %>% setNames(c("x", "y"))
  
  # get mean and sd of rmse of 100 linear models
  rmse_vals <- replicate(100, get_rmse(dat)) 
  c(mean(rmse_vals), sd(rmse_vals))
}

results <- sapply(n, simulate)
results

# Repeat with higher corr between x and y
set.seed(1)
n <- 100
Sigma <- 9*matrix(c(1.0, 0.95, 0.95, 1.0), 2, 2)
dat <- MASS::mvrnorm(n = 100, c(69, 69), Sigma) %>%
  data.frame() %>% setNames(c("x", "y"))
rmse_vals <- replicate(100, get_rmse(dat)) 
mean(rmse_vals)
sd(rmse_vals)

# multivariate data with 3 variables
set.seed(1)
Sigma <- matrix(c(1.0, 0.75, 0.75, 0.75, 1.0, 0.25, 0.75, 0.25, 1.0), 3, 3)
dat <- MASS::mvrnorm(n = 100, c(0, 0, 0), Sigma) %>%
  data.frame() %>% setNames(c("y", "x_1", "x_2"))
set.seed(1)
test_index <- createDataPartition(dat$y, times=1, p=0.5, list=FALSE)
test <- dat[test_index,]
train <- dat[-test_index,]

# compare rmse of linear models using different variables
fit_x1 <- lm(y ~ x_1, data = train)
fit_x2 <- lm(y ~ x_2, data = train)
fit_x1x2 <- lm(y ~ x_1 + x_2, data = train)

y_hat_x1 <- predict(fit_x1, newdata = data.frame(x_1 = test$x_1))
y_hat_x2 <- predict(fit_x2, newdata = data.frame(x_2 = test$x_2))
y_hat_x1x2 <- predict(fit_x1x2, newdata = data.frame(x_1 = test$x_1, x_2 = test$x_2))

rmse(test$y, y_hat_x1)
rmse(test$y, y_hat_x2)
rmse(test$y, y_hat_x1x2)

# increase corr between vars and repeat
set.seed(1)
Sigma <- matrix(c(1.0, 0.75, 0.75, 0.75, 1.0, 0.95, 0.75, 0.95, 1.0), 3, 3)
dat <- MASS::mvrnorm(n = 100, c(0, 0, 0), Sigma) %>%
  data.frame() %>% setNames(c("y", "x_1", "x_2"))
set.seed(1)
test_index <- createDataPartition(dat$y, times=1, p=0.5, list=FALSE)
test <- dat[test_index,]
train <- dat[-test_index,]

# compare rmse of linear models using different variables
fit_x1 <- lm(y ~ x_1, data = train)
fit_x2 <- lm(y ~ x_2, data = train)
fit_x1x2 <- lm(y ~ x_1 + x_2, data = train)

y_hat_x1 <- predict(fit_x1, newdata = data.frame(x_1 = test$x_1))
y_hat_x2 <- predict(fit_x2, newdata = data.frame(x_2 = test$x_2))
y_hat_x1x2 <- predict(fit_x1x2, newdata = data.frame(x_1 = test$x_1, x_2 = test$x_2))

rmse(test$y, y_hat_x1)
rmse(test$y, y_hat_x2)
rmse(test$y, y_hat_x1x2)

# When the predictors are highly correlated with each other, 
# adding addtional predictors does not improve the model substantially, 
# thus RMSE stays roughly the same.
