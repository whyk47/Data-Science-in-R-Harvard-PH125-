library(data.table)
library(tidyverse)
library(dplyr)
library(dslabs)
data(heights)
options(digits = 3)    # report 3 significant digits for all answers

avg = mean(heights$height, na.rm = TRUE)
ind <- heights$height > avg & heights$sex == 'Female'
sum(ind)

counts <- heights %>% group_by(sex) %>% tally() %>% pull(n)
counts[1]/sum(counts)

shortest <- min(heights$height)
ind <- match(shortest, heights$height)

heights$sex[ind]

tallest <- max(heights$height)

x <- 50:82

sum(!(x %in% heights$height))

heights2 <- mutate(heights, ht_cm = heights$height * 2.54)
heights2$ht_cm[18]
mean(heights2$ht_cm, na.rm = TRUE)

females <- heights2 %>% filter(sex == 'Female')
nrow(females)
mean(females$ht_cm, na.rm = TRUE)

data(olive)
head(olive)
plot(olive$palmitic, olive$palmitoleic)
hist(olive$eicosenoic)
boxplot(palmitic~region, data = olive)
