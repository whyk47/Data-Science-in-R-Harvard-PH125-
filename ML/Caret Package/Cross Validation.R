library(tidyverse)
library(caret)
library(ggplot2)

# Generate a random set of predictors and outcomes
set.seed(1996)
n <- 1000
p <- 10000
x <- matrix(rnorm(n*p), n, p)
colnames(x) <- paste("x", 1:ncol(x), sep = "_")
y <- rbinom(n, 1, 0.5) %>% factor()

x_subset <- x[ ,sample(p, 100)]

# train logistic regression model using random subset or vars and get accuracy
set.seed(1)
fit <- train(x_subset, y, method = "glm")
fit$results


# select predictors by comparing the values for y=1 to those in y=0, for each predictor, using a t-test
pvals <- rep(0, ncol(x))
for (i in 1:ncol(x)) {
  pvals[i] <- t.test(x[,i][y==0], x[,i][y==1], var.equal=TRUE)$p.value
}

# col no.s of predictors with pval < 0.01
ind <- which(pvals < 0.01)
length(ind)

# re-run the cross-validation using predictors with pval < 0.01
set.seed(1)
x_subset <- x[, ind]
fit <- train(x_subset, y, method = "glm")
fit$results

# re-run cross-validation using knn
set.seed(1)
fit <- train(x_subset, y, method = "knn", tuneGrid = data.frame(k = seq(101, 301, 25)))
ggplot(fit)


# Even though x and y are completely independent, our accuracy > 0.7 as we used the entire dataset to select model parameters
# he selection step needs to be included as part of the cross-validation algorithm, and then the cross-validation itself is performed after the column selection step.