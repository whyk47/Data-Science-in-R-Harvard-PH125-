library(dslabs)
library(lubridate)
library(dplyr)
options(digits = 3)    # 3 significant digits
data(brexit_polls)
num_polls <- brexit_polls %>% 
  mutate(start_month = month(startdate)) %>% 
  filter(start_month == 4) %>% 
  nrow()
num_polls
num_polls <- brexit_polls %>% 
  mutate(end_rounded = round_date(enddate, unit='week')) %>% 
  filter(end_rounded == round_date(ymd('2016-06-12'))) %>%
  nrow()
num_polls
most_days <- brexit_polls %>% 
  mutate(day = weekdays(enddate)) %>%
  group_by(day) %>%
  summarise(n = n()) %>%
  filter(n == max(n))
most_days

data(movielens)
movielens <- movielens %>% 
  mutate(timestamp = as_datetime(timestamp))
most_year <- movielens %>% 
  mutate(yr = year(timestamp)) %>%
  group_by(yr) %>%
  summarise(n = n()) %>%
  filter(n == max(n))
most_year

most_hr <- movielens %>% 
  mutate(hr = hour(timestamp)) %>%
  group_by(hr) %>%
  summarise(n = n()) %>%
  filter(n == max(n))
most_hr
