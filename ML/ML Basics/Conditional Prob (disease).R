library(dplyr)

set.seed(1) 
disease <- sample(c(0,1), size=1e6, replace=TRUE, prob=c(0.98,0.02))
test <- rep(NA, 1e6)
test[disease==0] <- sample(c(0,1), size=sum(disease==0), replace=TRUE, prob=c(0.90,0.10))
test[disease==1] <- sample(c(0,1), size=sum(disease==1), replace=TRUE, prob=c(0.15, 0.85))
dat <- data.frame(test = test, disease = disease)

p_positive <- mean(test)
p_disease_given_negative <- dat %>% filter(test == 0) %>% 
  pull(disease) %>% mean()
p_disease_given_positive <- dat %>% filter(test == 1) %>% 
  pull(disease) %>% mean()
p_disease <- mean(disease)
p_disease_given_positive / p_disease
