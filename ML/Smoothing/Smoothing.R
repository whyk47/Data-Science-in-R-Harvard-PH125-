library(tidyverse)
library(lubridate)
library(purrr)
library(pdftools)

# get data from file
fn <- system.file("extdata", "RD-Mortality-Report_2015-18-180531.pdf", package="dslabs")
dat <- map_df(str_split(pdf_text(fn), "\n"), function(s){
  s <- str_trim(s)
  header_index <- str_which(s, "2015")[1]
  tmp <- str_split(s[header_index], "\\s+", simplify = TRUE)
  month <- tmp[1]
  header <- tmp[-1]
  tail_index  <- str_which(s, "Total")
  n <- str_count(s, "\\d+")
  out <- c(1:header_index, which(n==1), which(n>=28), tail_index:length(s))
  s[-out] %>%
    str_remove_all("[^\\d\\s]") %>%
    str_trim() %>%
    str_split_fixed("\\s+", n = 6) %>%
    .[,1:5] %>%
    as_tibble() %>% 
    setNames(c("day", header)) %>%
    mutate(month = month,
           day = as.numeric(day)) %>%
    gather(year, deaths, -c(day, month)) %>%
    mutate(deaths = as.numeric(deaths))
}) %>%
  mutate(month = recode(month, "JAN" = 1, "FEB" = 2, "MAR" = 3, "APR" = 4, "MAY" = 5, "JUN" = 6, 
                        "JUL" = 7, "AGO" = 8, "SEP" = 9, "OCT" = 10, "NOV" = 11, "DEC" = 12)) %>%
  mutate(date = make_date(year, month, day)) %>%
  dplyr::filter(date <= "2018-05-01")

# set span to 2 months
span <- 60 / as.numeric(diff(range(dat$date)))

# use loess to get a smooth estimate of the expected number of deaths as a function of date
fit <- dat %>% mutate(x = as.numeric(date)) %>% loess(deaths ~ x, data = ., span = span, degree = 1)
dat %>% mutate(smooth = predict(fit, as.numeric(date))) %>%
  ggplot() +
  geom_point(aes(date, deaths)) +
  geom_line(aes(date, smooth), lwd = 2, col = "red")

# alternative
dat %>% ggplot(aes(date, deaths)) +
  geom_point() + 
  geom_smooth(method = loess, method.args = list(span = span, degree = 1))

# plot smooth estimates for each year
dat %>% 
  mutate(smooth = predict(fit, as.numeric(date)), day = yday(date), year = as.character(year(date))) %>%
  ggplot(aes(day, smooth, col = year)) +
  geom_line(lwd = 2)

# read mnist dataset
library(broom)
library(dslabs)
mnist <- read_mnist()

# if we fit a regular logistic regression the coefficient for x_2 is not significant
mnist_27$train %>% glm(y ~ x_2, family = "binomial", data = .) %>% tidy()

# Plotting a scatterplot here is not useful since y is binary
qplot(x_2, y, data = mnist_27$train)

# fit loess line y ~ x_2 with degree = 1
fit <- mnist_27$train %>% mutate(y_num = as.numeric(y)) %>%
  loess(y_num ~ x_2, data = ., degree = 1)

# find accuracy of estimates
results <- mnist_27$test %>% mutate(
  smooth = predict(fit, x_2),
  y_hat = ifelse(smooth > 1.5, "7", "2")
  )

mean(results$y_hat == results$y)

# plot smooth estimates 
results %>% 
  ggplot() +
  geom_point(aes(x_2, as.numeric(y))) +
  geom_line(aes(x_2, smooth), lwd = 2, col = "red") +
  geom_hline(yintercept = 1.5)  


