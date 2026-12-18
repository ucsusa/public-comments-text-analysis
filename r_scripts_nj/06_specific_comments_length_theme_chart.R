##This script separates out the specific comments and themes.

library(tidyverse)
library(openxlsx)

comm_resp <- read.xlsx("./data_info/nj_comment_response/nj_comment_response.xlsx")

comments_responses <- comm_resp %>%
  select(text, comment_response) %>%
  unique()

write.xlsx(comments_responses, "./data_info/nj_comment_response/nj_comment_responses.xlsx")

theme_count_comments <- comm_resp %>%
  select(theme, text) %>%
  filter(grepl("FROM THE PEOPLE", text)) %>%
  mutate(comment_length = nchar(text)) %>%
  group_by(theme) %>%
  summarise(character_count = sum(comment_length)) %>%
  ungroup() %>%
  unique()

ggplot(theme_count_comments) +
  geom_col(aes(x = reorder(theme, character_count), y = character_count, fill = "orange"))  +
  coord_flip() +
  theme(axis.ticks.y = element_blank(),
        axis.title.y = element_blank()) +
  theme(legend.position="none") +
  xlab(NULL) +
  theme(axis.text.x = element_blank(),
        axis.title.x = element_blank(),
        axis.ticks.x = element_blank())


theme_count_responses <- comm_resp %>%
  select(theme, text) %>%
  filter(grepl("FROM THE AGENCY", text)) %>%
  mutate(response_length = nchar(text)) %>%
  group_by(theme) %>%
  summarise(character_count = sum(response_length)) %>%
  ungroup() %>%
  unique()

ggplot(theme_count_responses) +
  geom_col(aes(x = reorder(theme, character_count), y = character_count, fill = "lightblue"))  +
  coord_flip() +
  theme(axis.ticks.y = element_blank(),
        axis.title.y = element_blank()) +
  theme(legend.position="none") +
  xlab(NULL) +
  theme(axis.text.x = element_blank(),
        axis.title.x = element_blank(),
        axis.ticks.x = element_blank())

