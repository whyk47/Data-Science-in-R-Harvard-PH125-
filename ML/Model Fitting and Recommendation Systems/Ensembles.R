library(caret)
library(dslabs)
library(dplyr)
library(tidyverse)
library(ggplot2)

set.seed(1)
data("mnist_27")

# train models
models <- c("glm", "lda", "naive_bayes", "knn", "gamLoess", "qda", "rf")
fits <- lapply(models, function(model){ 
  print(model)
  train(y ~ ., method = model, data = mnist_27$train)
}) 

names(fits) <- models

y_hats <- sapply(fits, function(fit) {
  predict(fit, mnist_27$test)
})

# get mean accuracy
accuracies <- apply(y_hats, 2, function(y_hat) {
  mean(y_hat == mnist_27$test$y)
})
mean(accuracies)


# ensemble prediction by majority vote
y_hat <- apply(y_hats, 1, function(row) {
  ifelse(mean(row == "2") > 0.5, "2", 7)
})
ensemble_accuracy <- mean(y_hat == mnist_27$test$y)

# compare performance of models
data.frame(model = models, accuracy = accuracies) %>% 
  ggplot(aes(model, accuracy)) +
  geom_bar(stat="identity") +
  geom_hline(yintercept = ensemble_accuracy)

# min accuracy estimates from cross validation
train_accuracy <- sapply(fits, function(fit) {
  fit$results$Accuracy %>% max()
})
mean(train_accuracy)

# ensemble prediction with methods with train_accuracy > 0.8
y_hat <- apply(y_hats[, which(train_accuracy > 0.8)], 1, function(row) {
  ifelse(mean(row == "2") > 0.5, "2", 7)
})
ensemble_accuracy <- mean(y_hat == mnist_27$test$y)
