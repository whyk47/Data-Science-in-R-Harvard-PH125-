##########################################################
# Create edx and final_holdout_test sets 
##########################################################

# Note: this process could take a couple of minutes

if(!require(tidyverse)) install.packages("tidyverse", repos = "http://cran.us.r-project.org")
if(!require(caret)) install.packages("caret", repos = "http://cran.us.r-project.org")

library(dplyr)
library(ggplot2)
library(ggridges)
library(tidyverse)
library(caret)
library(lubridate)

# MovieLens 10M dataset:
# https://grouplens.org/datasets/movielens/10m/
# http://files.grouplens.org/datasets/movielens/ml-10m.zip

options(timeout = 120)

dl <- "ml-10M100K.zip"
if(!file.exists(dl))
  download.file("https://files.grouplens.org/datasets/movielens/ml-10m.zip", dl)

ratings_file <- "ml-10M100K/ratings.dat"
if(!file.exists(ratings_file))
  unzip(dl, ratings_file)

movies_file <- "ml-10M100K/movies.dat"
if(!file.exists(movies_file))
  unzip(dl, movies_file)

ratings <- as.data.frame(str_split(read_lines(ratings_file), fixed("::"), simplify = TRUE),
                         stringsAsFactors = FALSE)
colnames(ratings) <- c("userId", "movieId", "rating", "timestamp")
ratings <- ratings %>%
  mutate(userId = as.integer(userId),
         movieId = as.integer(movieId),
         rating = as.numeric(rating),
         timestamp = as.integer(timestamp))

movies <- as.data.frame(str_split(read_lines(movies_file), fixed("::"), simplify = TRUE),
                        stringsAsFactors = FALSE)
colnames(movies) <- c("movieId", "title", "genres")
movies <- movies %>%
  mutate(movieId = as.integer(movieId))

movielens <- left_join(ratings, movies, by = "movieId")

# Final hold-out test set will be 10% of MovieLens data
set.seed(1, sample.kind="Rounding") # if using R 3.6 or later
# set.seed(1) # if using R 3.5 or earlier
test_index <- createDataPartition(y = movielens$rating, times = 1, p = 0.1, list = FALSE)
edx <- movielens[-test_index,]
temp <- movielens[test_index,]

# Make sure userId and movieId in final hold-out test set are also in edx set
final_holdout_test <- temp %>% 
  semi_join(edx, by = "movieId") %>%
  semi_join(edx, by = "userId")

# Add rows removed from final hold-out test set back into edx set
removed <- anti_join(temp, final_holdout_test)
edx <- rbind(edx, removed)

rm(dl, ratings, movies, test_index, temp, movielens, removed)

str(edx)

# partition data
set.seed(1, sample.kind="Rounding")
test_index <- createDataPartition(y=edx$rating, times=1, p=0.1, list=FALSE)
test <- edx[test_index,]
train <- edx[-test_index,]

# look at distribution of ratings for all movies
rating_dist <- train %>% group_by(rating) %>% summarise(n = n()) 
rating_dist %>% ggplot(aes(x = rating, y = n)) + geom_line()
rating_dist %>% filter(n == max(n))
mean(train$rating)

# base models: rating = mean & rating = mode
mu <- mean(train$rating)
RMSE(test$rating, mu)

mo <- rating_dist %>% filter(n == max(n)) %>% pull(rating)
RMSE(test$rating, mo)

##########################################################
# visualise data
##########################################################

# distribution of ratings for each movie
movie_avg <- train %>% 
  group_by(movieId, title, genres) %>% 
  summarise(n = n(), avg_rating = mean(rating)) 
movie_avg %>% 
  filter(n > 100) %>% 
  ggplot(aes(x = avg_rating)) + 
  geom_histogram(bins = 30, color = I("black"))

# distribution of ratings for each user
user_avg <- train %>% 
  group_by(userId) %>% 
  summarise(n = n(), avg_rating = mean(rating))
user_avg %>% 
  filter(n > 100) %>% 
  ggplot(aes(x = avg_rating)) + 
  geom_histogram(bins = 30, color = I("black"))

# distribution of ratings for each genre
genre_avg <- movie_avg %>% 
  group_by(genres) %>% mutate(n = n()) %>% 
  filter(n > 30) %>%
  ungroup() 
genre_avg %>% 
  ggplot(aes(x = reorder(genres, avg_rating), y = avg_rating)) + 
  geom_boxplot() + 
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1)) +
  geom_hline(yintercept = mu)

# visualise avg ratings for different years
train %>% mutate(year = year(as_datetime(timestamp))) %>% 
  group_by(year) %>% 
  summarise(n = n(), avg_rating = mean(rating)) %>% 
  filter(n > 100) %>%
  ggplot(aes(x = year, y = avg_rating)) + 
  geom_point() +
  ylim(range(train$rating))

# visualise avg ratings for different months
train %>% mutate(month = month(as_datetime(timestamp))) %>% 
  group_by(month) %>% 
  summarise(avg_rating = mean(rating), sd = sd(rating)) %>% 
  ggplot(aes(x = month, y = avg_rating)) + 
  geom_point() +
  ylim(range(train$rating))

# visualise avg ratings for different days of the month
train %>% mutate(day = day(as_datetime(timestamp))) %>% 
  group_by(day) %>% 
  summarise(avg_rating = mean(rating), sd = sd(rating)) %>% 
  ggplot(aes(x = day, y = avg_rating)) + 
  geom_point() +
  ylim(range(train$rating))

# visualise avg ratings for different genres over time
top_genres <- train %>% 
  group_by(genres) %>%
  summarise(n = n()) %>%
  top_n(50, n) %>%
  pull(genres)

genres_vs_year <- train %>% 
  filter(genres %in% top_genres) %>%
  mutate(year = year(as_datetime(timestamp))) %>% 
  group_by(genres, year) %>%
  summarise(n = n(), avg_rating = mean(rating)) 

genres_vs_year %>%
  ggplot(aes(x = year, y = avg_rating, col = genres)) + 
  geom_line() +
  geom_hline(yintercept = mu) +
  ylim(range(train$rating))

# see the spread of avg ratings for different genres
genres_vs_year %>% group_by(genres) %>%
  summarise(max = max(avg_rating), min = min(avg_rating), spread = max - min, avg_rating = mean(avg_rating)) %>%
  ggplot(aes(x = reorder(genres, spread), y = spread)) + 
  geom_point() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))

# see dist of movie ratings within each genre
movie_avg %>% filter(genres %in% top_genres & n > 10) %>%
  ggplot(aes(x = avg_rating, y = genres)) +
  geom_density_ridges(jittered_points = TRUE)
  

##########################################################
# create model
##########################################################

# add movie effect
movie_effect <- train %>%
  group_by(movieId) %>% 
  summarise(movie_effect = mean(rating - mu), n = n()) 
pred <- test %>% left_join(movie_effect, by = "movieId") %>%
  mutate(pred = mu + movie_effect) %>%
  select(rating, pred) %>%
  na.omit()
pred %>% summarise(rmse = RMSE(rating, pred))

# add user effect
user_effect <- train %>%
  left_join(movie_effect, by = "movieId") %>%
  group_by(userId) %>% 
  summarise(user_effect = mean(rating - mu - movie_effect), n = n())
pred <- test %>% 
  left_join(movie_effect, by = "movieId") %>%
  left_join(user_effect, by = "userId") %>%
  mutate(pred = mu + movie_effect + user_effect) %>%
  select(rating, pred) %>%
  na.omit()
pred %>% summarise(rmse = RMSE(rating, pred))

# add genre effect
genre_effect <- train %>%
  left_join(movie_effect, by = "movieId") %>%
  left_join(user_effect, by = "userId") %>%
  group_by(genres) %>%
  summarise(genre_effect = mean(rating - mu - movie_effect - user_effect), n = n())
pred <- test %>% 
  left_join(movie_effect, by = "movieId") %>%
  left_join(user_effect, by = "userId") %>%
  left_join(genre_effect, by = "genres") %>%
  mutate(pred = mu + movie_effect + user_effect + genre_effect) %>%
  na.omit()
pred %>% summarise(rmse = RMSE(rating, pred))

# apply regularisation to movie_effect, user_effect and genre_effect
base_model <- pred
reg <- function(lambda, dat, effect) {
  # for each column ending with the effect name, create a new column with the regularised values with "reg" as the suffix
  regularised <- dat %>% mutate(across(ends_with(effect), .fns = list(reg = ~ . *  n / (lambda + n))))
  if (effect == "movie_effect") {
    regularised <- regularised %>% mutate(reg_pred = mu + movie_effect_reg + user_effect + genre_effect)
  } else if (effect == "user_effect") {
    regularised <- regularised %>% mutate(reg_pred = mu + movie_effect_reg + user_effect_reg + genre_effect)
  } else {
    regularised <- regularised %>% mutate(reg_pred = mu + movie_effect_reg + user_effect_reg + genre_effect_reg)
  }
  regularised
}

lambdas <- seq(0, 10, 0.1)
effects <- c("movie_effect", "user_effect", "genre_effect")

# recursively optimise lambda for each effect
optimise_lambda <- function(dat, i) {
  effect <- effects[i]
  rmses <- sapply(lambdas, function(lambda) {
    pred <- reg(lambda, dat, effect) %>% 
      select(rating, reg_pred) %>%
      na.omit()
    pred %>% summarise(rmse = RMSE(rating, reg_pred)) %>% pull(rmse)
  })
  print(qplot(lambdas, rmses, geom = "line", color = I("blue")))
  print(data.frame(lambda = lambdas[which.min(rmses)], rmse = min(rmses)))
  optimal_lambda <- lambdas[which.min(rmses)]
  dat <- reg(optimal_lambda, dat, effect)
  if (i < length(effects)) {
    optimise_lambda(dat, i + 1)
  } else {
    dat
  }
}

dat <- optimise_lambda(base_model, 1)

movie_effect <- dat %>%
 select(movieId, movie_effect_reg) %>% 
 group_by(movieId) %>%
 summarise(movie_effect_reg = mean(movie_effect_reg))

user_effect <- dat %>% 
  select(userId, user_effect_reg) %>%
  group_by(userId) %>%
  summarise(user_effect_reg = mean(user_effect_reg))

genre_effect <- dat %>% 
  select(genres, genre_effect_reg) %>%
  group_by(genres) %>%
  summarise(genre_effect_reg = mean(genre_effect_reg))

# final holdout test
final_holdout_test %>% left_join(movie_effect, by = "movieId") %>% 
  left_join(user_effect, by = "userId") %>%
  left_join(genre_effect, by = "genres") %>%
  mutate(pred = mu + movie_effect_reg + user_effect_reg + genre_effect_reg) %>%
  select(rating, pred) %>%
  na.omit() %>%
  summarise(rmse = RMSE(rating, pred))
