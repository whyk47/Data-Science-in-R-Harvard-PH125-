library(tidyverse)
library(gutenbergr)
library(tidytext)
library(dplyr)
options(digits = 3)
matches <- gutenberg_metadata %>%
  filter(str_detect(title, 'Pride and Prejudice'))
matches
book <- gutenberg_works(title == 'Pride and Prejudice')$gutenberg_id %>%
  gutenberg_download()
words <- book %>% unnest_tokens(word, text)
nrow(words)
words <- words %>%
  filter(!word %in% stop_words$word)
nrow(words)
words <- words %>% filter(!str_detect(word, '\\d+'))
nrow(words)
word_count <- words %>%
  group_by(word) %>%
  summarise(n=n()) %>%
  arrange(desc(n))
word_count[1,]
word_count %>% filter(n > 100) %>% nrow()

library(textdata)
afinn <- get_sentiments("afinn")
afinn_sentiments <- words %>% 
  inner_join(afinn, by = 'word')
total_words <- nrow(afinn_sentiments)
positive_words <- afinn_sentiments %>% filter(value > 0) %>% nrow()
positive_words / total_words
afinn_sentiments %>% filter(value == 4) %>% nrow()
