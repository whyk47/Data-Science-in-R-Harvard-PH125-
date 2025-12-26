library(dplyr)
library(ggplot2)
library(Metrics)
options(digits=7)

# no. of students in a school
set.seed(1986)
n <- round(2^rnorm(1000, 8, 1))

# true quality of school (independent of num students)
set.seed(1)
mu <- round(80 + 2*rt(1000, 5))
range(mu)
schools <- data.frame(id = paste("PS",1:1000),
                      size = n,
                      quality = mu,
                      rank = rank(-mu))

# top 10 schools by quality
top_quality <- schools %>% top_n(10, quality) %>% arrange(desc(quality))

# simulate normally distributed test results
set.seed(1)
mu <- round(80 + 2*rt(1000, 5))

scores <- sapply(1:nrow(schools), function(i){
  scores <- rnorm(schools$size[i], schools$quality[i], 30)
  scores
})
schools <- schools %>% mutate(score = sapply(scores, mean))

# top 10 schools by score
top_scores <- schools %>% top_n(10, score) %>% arrange(desc(score))

# median school size 
median(schools$size)

# median school size of top and bottom 10 schools by score
median(top_scores$size)

bottom_scores <- schools %>% top_n(10, -score) %>% arrange(score)
median(bottom_scores$size)

# plot avg score against school size
schools %>% ggplot(aes(size, score)) +
  geom_point() +
  geom_point(
    data = top_quality,
    aes(size, score),
    color = 'red',
    size = 3
  )

# apply regularisation
overall <- mean(sapply(scores, mean))
alpha <- 25
schools %>% 
  mutate(reg = (score - overall) * size / (size + alpha) + overall) %>%
  top_n(10, reg) %>% arrange(desc(reg))

# find alpha which minimises rmse
alphas <- 10:250
alpha_rmse <- sapply(alphas, function(alpha) {
  schools <- schools %>% 
    mutate(reg = (score - overall) * size / (size + alpha) + overall)
    rmse(schools$quality, schools$reg)
})
alpha <- alphas[which.min(alpha_rmse)]

# rank schools based on regularised scores with best alpha
schools %>% 
  mutate(reg = (score - overall) * size / (size + alpha) + overall) %>%
  top_n(10, reg) %>% arrange(desc(reg))

# repeat, but don't subtract overall avg before shrinking
alpha_rmse <- sapply(alphas, function(alpha) {
  schools <- schools %>% 
    mutate(reg = score * size / (size + alpha))
  rmse(schools$quality, schools$reg)
})
alpha <- alphas[which.min(alpha_rmse)]
alpha

# when performing regularisation, we only shrink values towards 0 if 
# they are centered around 0