library(tidyverse)
library(lubridate)
library(dslabs)
library(dplyr)
library(ggplot2)
data("movielens")

# boxplot sqrt(median no. of rating) against year
movie_ratings <- movielens %>% 
  group_by(movieId) %>%
  summarise(
    title = title[1], 
    num_ratings = n(), 
    avg_rating = mean(rating), 
    year = mean(year),
    genres = genres[1]
  )

movie_ratings %>% 
  ggplot(aes(year, num_ratings, group = year)) +
  geom_boxplot() +
  scale_y_sqrt()

# find year with highest median no of ratings
movie_ratings %>% 
  group_by(year) %>%
  summarise(median_num_ratings = median(num_ratings)) %>%
  filter(median_num_ratings == max(median_num_ratings))

# calculate avg ratings per year
end_year <- 2018
movie_ratings <- movie_ratings %>% 
  mutate(ratings_per_year = num_ratings / (end_year - year)) 
movie_ratings %>%
  arrange(desc(ratings_per_year)) %>%
  head(25)

# stratify by ratings per year and plot avg rating
movie_ratings %>% 
  mutate(strata = round(ratings_per_year)) %>%
  group_by(strata) %>%
  summarise(avg_rating = mean(avg_rating)) %>%
  ggplot(aes(strata, avg_rating)) +
  geom_point() +
	geom_smooth()

# plot avg rating for each week against date
movielens <- mutate(movielens, date = as_datetime(timestamp))
movielens %>% 
  mutate(week = round_date(date, "week")) %>%
  group_by(week) %>%
  summarise(avg_rating = mean(rating)) %>%
  ggplot(aes(week, avg_rating)) +
  geom_point() + 
  geom_smooth()

# plot avg_rating against genres
movielens %>%
  group_by(genres) %>%
  filter(n() > 1000) %>%
  summarise(avg_rating = mean(rating), se = sd(rating) / sqrt(n())) %>%
  mutate(genres = reorder(genres, avg_rating)) %>%
  ggplot(aes(genres, avg_rating)) +
  geom_point() +
  geom_errorbar(aes(ymin = avg_rating - 2 * se, ymax = avg_rating + 2 * se)) + 
  theme(axis.text.x = element_text(angle = 90, hjust = 1))
