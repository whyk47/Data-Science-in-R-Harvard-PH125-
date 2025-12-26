library(dslabs)
library(dplyr)
library(caret)
library(rpart)
data("tissue_gene_expression")
x <- tissue_gene_expression$x
y <- tissue_gene_expression$y

# fit a classification tree and plot accuracy against complexity parameter (cp)
set.seed(1991)
fit <- caret::train(
  x,
  y,
  method = "rpart", 
  tuneGrid = data.frame(cp = seq(0, 0.1, 0.01))
  )
ggplot(fit)
confusionMatrix(fit)

# fit another tree, but set min no of observations in a partition (minsplit) to 0
set.seed(1991)
fit <- caret::train(
  x,
  y,
  method = "rpart", 
  control = rpart.control(minsplit = 0),
  tuneGrid = data.frame(cp = seq(0, 0.1, 0.01))
)
ggplot(fit)
confusionMatrix(fit)

# view the final decision tree
plot(fit$finalModel, margin = 0.1)
text(fit$finalModel)


# fit random forest
set.seed(1991)
fit <- caret::train(
  x,
  y,
  method = "rf",
  tuneGrid = data.frame(mtry = seq(50, 200, 25)),
  nodesize = 1
)
ggplot(fit)
