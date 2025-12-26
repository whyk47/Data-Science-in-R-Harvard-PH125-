set.seed(1989) #if you are using R 3.5 or earlier
set.seed(1989, sample.kind="Rounding") #if you are using R 3.6 or later
library("dplyr")
library(HistData)
data("GaltonFamilies")

female_heights <- GaltonFamilies%>%     
  filter(gender == "female") %>%     
  group_by(family) %>%     
  sample_n(1) %>%     
  ungroup() %>%     
  select(mother, childHeight) %>%     
  rename(daughter = childHeight)

mother <- female_heights$mother
daughter <- female_heights$daughter

mu_x <- mean(mother)
mu_y <- mean(daughter)
s_x <- sd(mother)
s_y <- sd(daughter)
r <- cor(mother, daughter)

m <- r * s_y / s_x
b <- mu_y - m * mu_x

# Percent variability in daughter height explained by mother height
r_square <- r ^ 2 * 100

# Expected height of daughter given mother's height is 60"
x <- 60
expected_y <- b + m * x

#linear model predicting mother height using daughter height
fit <- lm(mother ~ daughter, data = female_heights)
y_hat <- predict(fit)
head(y_hat)
head(female_heights)




