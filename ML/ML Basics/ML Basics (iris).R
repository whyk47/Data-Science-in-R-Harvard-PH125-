library(caret)
library(dplyr)
data(iris)
iris <- iris[-which(iris$Species=='setosa'),]
y <- iris$Species

# partition data
set.seed(76)
test_index <- createDataPartition(y, times=1, p=0.5, list=FALSE)
test <- iris[test_index,]
train <- iris[-test_index,]

# find the feature which produces greatest accuracy
accuracy <- function(cutoff, feature, reference) {
  y_hat <- ifelse(feature > cutoff, "virginica", "versicolor") %>%
    factor(levels = levels(train$Species))
  mean(y_hat == reference)
}

max_accuracy <- function(feature) {
  cutoff <- seq(min(feature), max(feature), 0.1)
  train_accuracy <- sapply(cutoff, function(cut){
    accuracy(cut, feature, train$Species)
  })
  c(max(train_accuracy), cutoff[which.max(train_accuracy)])
}

feature_accuracy <- train[, !colnames(train) %in% c("Species")] %>%
  apply(MARGIN = 2, FUN = max_accuracy)

name <- colnames(feature_accuracy)[which.max(feature_accuracy[1, ])]
train_accuracy <- max_accuracy(train[, name])[1]
cutoff <- max_accuracy(train[, name])[2]


# accuracy of model on test data
accuracy(cutoff, test[, name], test$Species)

# scatterplots of data with different features as x and y axes
plot(iris, pch=21, bg=iris$Species)

# new model with cutoff for both petal length and width
y_hat <- ifelse(test$Petal.Width > cutoff & test$Petal.Length > feature_accuracy[2, "Petal.Length"], "virginica", "versicolor") %>%
  factor(levels = levels(train$Species))
mean(y_hat == test$Species)
