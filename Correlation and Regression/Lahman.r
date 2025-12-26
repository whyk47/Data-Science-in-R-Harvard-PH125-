library(Lahman)
library(dplyr)
library(dslabs)
library(tidyverse)
library(broom)

data("Teams")
data("Batting")

# teams data from 1961 t0 2001 
teams <- Teams %>%
    filter(yearID %in% 1961:2001) %>%
    mutate(
        runs_per_game = R / G,
        home_runs_per_game = HR / G,
        balls_per_game = BB / G,
        AB_per_game = AB / G,
        win_rate = W / G,
        errors_per_game = E / G,
        doubles_per_game = X2B / G,
        triples_per_game = X3B / G
        )
        
# find correlation between vars
teams %>% summarise(
    cor(runs_per_game, AB_per_game),
    cor(win_rate, errors_per_game),
    cor(doubles_per_game, triples_per_game)
    )

# find regression line of runs per game against home runs per game and balls per game
fit <- lm(runs_per_game ~ home_runs_per_game + balls_per_game, data=teams)

# correlation of (balls, singles) in 2002 and (mean_balls, mean_singles) from 1999 to 2001
bat_02 <- Batting %>% filter(yearID == 2002) %>%
  mutate(pa = AB + BB, singles = (H - X2B - X3B - HR)/pa, bb = BB/pa) %>%
  filter(pa >= 100) %>%
  select(playerID, singles, bb)

bat_91_to_01 <- Batting %>% filter(yearID %in% 1999:2001) %>%
  mutate(pa = AB + BB, singles = (H - X2B - X3B - HR)/pa, bb = BB/pa) %>%
  filter(pa >= 100) %>%
  group_by(playerID) %>%
  summarise(
    stints = n(), 
    mean_singles = sum(singles) / stints,
    mean_bb = sum(bb) / stints
    ) %>%
  select(playerID, mean_singles, mean_bb)

bat_91_to_01 %>% filter(mean_singles > 0.2) %>% count()
bat_91_to_01 %>% filter(mean_bb > 0.2) %>% count()

bat <- inner_join(bat_02, bat_91_to_01, by="playerID")
bat %>% summarise(
  cor_singles = cor(singles, mean_singles),
  cor_bb = cor(bb, mean_bb)
)

library(ggplot2)

bat %>% ggplot(aes(singles, mean_singles)) +
  geom_point()

bat %>% ggplot(aes(bb, mean_bb)) +
  geom_point()

fit_singles <- lm(singles ~ mean_singles, data = bat)
fit_singles$coef
fit_bb <- lm(bb ~ mean_bb, data = bat)
fit_bb$coef

# regression of balls and home runs on runs
teams_1971 <- Teams %>% filter(yearID == 1971) %>%
  summarise(tidy(lm(R ~ BB + HR), conf.int = TRUE))

teams_1971

# repeat from 1961 to 2018 
bb_on_year <- Teams %>% filter(yearID %in% 1961:2018) %>%
  group_by(yearID) %>%
  do(tidy(lm(R ~ BB + HR, data = .), conf.int = TRUE)) %>%
  filter(term == "BB") %>%
  select(estimate, yearID, conf.low, conf.high) 

# scatterplot, trendline and confidence intervals
bb_on_year %>%
  ggplot(aes(yearID, estimate)) +
  geom_point() +
  geom_smooth(method = "lm")

# regression line of estimate against year
bb_on_year %>% lm(estimate ~ yearID, data = .) %>% tidy()

