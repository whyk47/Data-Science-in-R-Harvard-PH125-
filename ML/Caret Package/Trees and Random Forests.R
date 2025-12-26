library(rpart)
library(dslabs)
library(dplyr)
library(caret)

# Create a dataset where the y grows 0.75 units on average for every increase in x
n <- 1000
sigma <- 0.25
set.seed(1)
x <- rnorm(n, 0, 1)
y <- 0.75 * x + rnorm(n, 0, sigma)
dat <- data.frame(x = x, y = y)

# fit regression tree
fit <- rpart(y ~ ., data = dat) 

# display the decision tree
plot(fit, margin = 0.1)
text(fit, cex = 0.75)

# scatter plot of y versus x along with the predicted values based on the fit
dat %>% 
  mutate(y_hat = predict(fit)) %>% 
  ggplot() +
  geom_point(aes(x, y)) +
  geom_step(aes(x, y_hat), col=2)

# repeat with random forest
library(randomForest)
fit <- randomForest(y ~ x, data = dat)
  dat %>% 
  mutate(y_hat = predict(fit)) %>% 
  ggplot() +
  geom_point(aes(x, y)) +
  geom_step(aes(x, y_hat), col = "red")

plot(fit)

# for smoother estimate, redo random forest with node size 50 and max 25 nodes
library(randomForest)
fit <- randomForest(y ~ x, data = dat, nodesize = 50, maxnodes = 25)
dat %>% 
  mutate(y_hat = predict(fit)) %>% 
  ggplot() +
  geom_point(aes(x, y)) +
  geom_step(aes(x, y_hat), col = "red")

plot(fit)
