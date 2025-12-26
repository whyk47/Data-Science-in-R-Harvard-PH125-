library(titanic)    # loads titanic_train data frame
library(caret)
library(tidyverse)
library(rpart)
library(dplyr)
library(ggplot2)
library(gam)

# 3 significant digits
options(digits = 3)

# clean the data - `titanic_train` is loaded with the titanic package
titanic_clean <- titanic_train %>%
  mutate(Survived = factor(Survived),
         Embarked = factor(Embarked),
         Age = ifelse(is.na(Age), median(Age, na.rm = TRUE), Age), # NA age to median age
         FamilySize = SibSp + Parch + 1) %>%    # count family members
  select(Survived,  Sex, Pclass, Age, Fare, SibSp, Parch, FamilySize, Embarked)

# train test split
set.seed(42)
test_idx <- createDataPartition(
  titanic_clean$Survived,
  times = 1,
  p = 0.2,
  list = FALSE
)
test <- titanic_clean[test_idx, ]
train <- titanic_clean[-test_idx, ]
str(train)
str(test)
mean(train$Survived == "1")

# guess the outcome (baseine)
set.seed(3)
y_hat <- sample(c(0, 1), nrow(test), replace = TRUE) %>% factor(levels = levels(test$Survived))
confusionMatrix(y_hat, test$Survived)$overall[["Accuracy"]]

# find proportion of survivors for each sex
train %>% group_by(Sex) %>%
  summarise(proportion_survived = mean(Survived == "1"))

# predict survival by sex
y_hat <- ifelse(test$Sex == "female", 1, 0) %>% factor(levels = levels(test$Survived))
confusionMatrix(y_hat, test$Survived)
F_meas(y_hat, test$Survived)

# find proportion of survivors for each passenger class
train %>% group_by(Pclass) %>% 
  summarise(proportion_survived = mean(Survived == "1"))

# predict survival by Pclass
y_hat <- ifelse(test$Pclass == 1, 1, 0) %>% factor(levels = levels(test$Survived))
confusionMatrix(y_hat, test$Survived)
F_meas(y_hat, test$Survived)

# predict survival by both Pclass and sex
train %>% group_by(Sex, Pclass) %>% 
  summarise(proportion_survived = mean(Survived == "1"))

y_hat <- ifelse(test$Pclass %in% c(1, 2) & test$Sex == "female", 1, 0) %>% 
  factor(levels = levels(test$Survived))
confusionMatrix(y_hat, test$Survived)
F_meas(y_hat, test$Survived)

# predict survival using loess model with fare as the predictor
set.seed(1)
fit <- caret::train(Survived ~ Fare, data = train, method = "gamLoess")
y_hat <- predict(fit, data.frame(Fare = test$Fare))
confusionMatrix(y_hat, test$Survived)

# predict survival with logistic regression model with age as factor
set.seed(1)
fit <- caret::train(Survived ~ Age, data = train, method = "glm")
y_hat <- predict(fit, data.frame(Age = test$Age))
confusionMatrix(y_hat, test$Survived)

# repeat with predictors (sex, class, fare, and age)
set.seed(1)
fit <- caret::train(Survived ~ Age + Sex + Pclass + Fare, data = train, method = "glm")
y_hat <- predict(fit, test)
confusionMatrix(y_hat, test$Survived)

# repeat with all predictors
set.seed(1)
fit <- caret::train(Survived ~ ., data = train, method = "glm")
y_hat <- predict(fit, test)
confusionMatrix(y_hat, test$Survived)

# knn model
set.seed(6)
fit <- caret::train(
  Survived ~ .,
  data = train,
  method = "knn",
  tuneGrid = data.frame(k = seq(3, 51, 2))
)
ggplot(fit, highlight = TRUE)
fit$finalModel

y_hat <- predict(fit, test)
confusionMatrix(y_hat, test$Survived)

# knn with 10 fold cross validation
set.seed(8)
control <- trainControl(method = "cv", number = 10, p = .9)
fit <- caret::train(
  Survived ~ .,
  data = train,
  method = "knn",
  tuneGrid = data.frame(k = seq(3, 51, 2)),
  trControl = control
)
ggplot(fit, highlight = TRUE)
fit$finalModel

y_hat <- predict(fit, test)
confusionMatrix(y_hat, test$Survived)

# classification tree model
set.seed(10)
cp = seq(0, 0.05, 0.002)
fit <- caret::train(
  Survived ~ .,
  data = train,
  method = "rpart",
  tuneGrid = data.frame(cp = cp)
)
ggplot(fit, highlight = TRUE)
plot(fit$finalModel, margin = 0.1)
text(fit$finalModel)
fit$bestTune

y_hat <- predict(fit, test)
confusionMatrix(y_hat, test$Survived)

# random forest model
set.seed(14)
fit <- caret::train(
  Survived ~ .,
  data = train,
  method = "rf",
  tuneGrid = data.frame(mtry = seq(1:7)),
  ntree = 100
)
ggplot(fit)
fit$bestTune

y_hat <- predict(fit, test)
confusionMatrix(y_hat, test$Survived)
