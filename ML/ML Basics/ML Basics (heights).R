library(dslabs)
library(dplyr)
library(lubridate)
library(caret)
data(reported_heights)

dat <- mutate(reported_heights, date_time = ymd_hms(time_stamp)) %>%
  filter(date_time >= make_date(2016, 01, 25) & date_time < make_date(2016, 02, 1)) %>%
  mutate(type = ifelse(day(date_time) == 25 & hour(date_time) == 8 & between(minute(date_time), 15, 30), "inclass","online")) %>%
  select(sex, type)

y <- factor(dat$sex, c("Female", "Male"))
x <- dat$type

str(dat)

# find proportion of females in each type
dat %>% filter(type == "inclass") %>% 
  group_by(sex) %>%
  summarise(n = n()) %>%
  mutate(proportion = n / sum(n))

dat %>% filter(type == "online") %>%
  group_by(sex) %>%
  summarise(n = n()) %>%
  mutate(proportion = n / sum(n))

# Predict sex using type
y_hat <- ifelse(x == "inclass", "Female", "Male") %>%
  factor(levels = levels(y))
mean(y_hat == y)

# Confusion matrix
table(predicted = y_hat, actual = y)

# Sensitivity, specificity and prevalence
sensitivity(data = y_hat, reference = y)
specificity(data = y_hat, reference = y)
mean(y == "Female")
  
  