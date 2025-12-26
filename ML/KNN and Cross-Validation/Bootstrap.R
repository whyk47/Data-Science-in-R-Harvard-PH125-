library(dslabs)
library(caret)
library(dplyr)

data(mnist_27)

# bootstrap sampling
set.seed(1995)
indexes <- createResample(mnist_27$train$y, 10)

table(indexes[1])
sapply(indexes, function(sample) {
  length(which(sample == 3))
}) %>% sum()


set.seed(1)
# estimate 75th quantile from Monte Carlo simulation
n <- 10000
sample <- replicate(n, {
  y <- rnorm(100, 0, 1)
  quantile(y, 0.75)
})

# get Expected value and SE of sample
mean(sample)
sd(sample) / sqrt(n)

# use bootstrap sampling to get Expected value and SE of 75th quantile
set.seed(1)
y <- rnorm(100, 0, 1)
set.seed(1)
indices <- createResample(y, n)
samples <- sapply(indices, function(sample) {
  quantile(y[sample], 0.75)
})

mean(samples)
sd(samples)
