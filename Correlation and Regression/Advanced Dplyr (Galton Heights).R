library(tidyverse)
library(HistData)
data("GaltonFamilies")
# set.seed(1) # if you are using R 3.5 or earlier
set.seed(1, sample.kind = "Rounding") # if you are using R 3.6 or later

galton <- GaltonFamilies %>%
  group_by(family, gender) %>%
  sample_n(1) %>%
  ungroup() %>% 
  gather(parent, parentHeight, father:mother) %>%
  mutate(child = ifelse(gender == "female", "daughter", "son")) %>%
  unite(pair, c("parent", "child"))

# number of pairs of each type
galton %>% group_by(pair) %>%
  summarise(n = n())

# correlation between parent and child height for each pair
galton %>% group_by(pair) %>%
  summarise(correlation = cor(parentHeight, childHeight))

# regression line for each pair
library(broom)
regression <- galton %>% group_by(pair) %>%
  summarise(tidy(lm(childHeight ~ parentHeight), conf.int = TRUE)) %>%
  filter(term == "parentHeight")
  
# plot confidence intervals
regression %>% 
  select(pair, estimate, conf.low, conf.high) %>%
  ggplot(aes(pair, y = estimate, ymin = conf.low, ymax = conf.high)) +
  geom_errorbar() +
  geom_point()


# size of confidence intervals
regression %>% summarise(interval = conf.high - conf.low)

