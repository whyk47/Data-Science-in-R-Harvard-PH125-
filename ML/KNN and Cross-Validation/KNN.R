library(dplyr)
library(caret)
library(dslabs)
data("heights")

# partition data
set.seed(1)
test_index <- createDataPartition(heights$sex, times=1, p=0.5, list=FALSE)
test <- heights[test_index, ]
train <- heights[-test_index, ]

# Perform KNN for a range of values of k and calculate F1 scores on test set
k_vals <- seq(1, 101, 3)
F_1 <- sapply(k_vals, function(k) {
  knn_fit <- knn3(sex ~ height, data = train, k = k)
  y_hat_knn <- predict(knn_fit, data.frame(height = test$height), type = "class")
  F_meas(y_hat_knn, test$sex)
})

# max value of F1 and corresponding k
max(F_1)
k[which.max(F_1)]

# partition data
data("tissue_gene_expression")
set.seed(1)
x <- tissue_gene_expression$x
y <- tissue_gene_expression$y
test_index <- createDataPartition(y, times=1, p=0.5, list=FALSE)
test_x <- x[test_index, ]
train_x <- x[-test_index, ]
test_y <- y[test_index]
train_y <- y[-test_index]

# Perform KNN for a range of values of k and calculate accuracy on test set
k_vals <- seq(1, 11, 2)
accuracy <- sapply(k_vals, function(k) {
  knn_fit <- knn3(train_x, train_y, k = k)
  y_hat_knn <- predict(knn_fit, test_x, type = "class")
  mean(y_hat_knn == test_y)
})
results <- data.frame(k = k_vals, accuracy = accuracy)


