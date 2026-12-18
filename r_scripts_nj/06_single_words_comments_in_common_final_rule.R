## This script compares word frequency between comments and final rule words, looking for which comments had the most number of words in common with the final rule.

library(tidyverse)

## Pull in most frequent single words from each comment type and period.

single_words <- read_csv("./output_nj/05_single_word_frequencies_nj.csv")

# Returns both are true for ties.
single_words <- single_words %>%
  filter(!grepl("draft", corp)) %>%
  select(feature, corp, frequency, total_words) %>%
  group_by(feature) %>%
  filter(any(grepl("rule", corp))) %>%
  filter(length(corp) > 1) %>%
  ungroup() %>%
  mutate(percent = frequency/total_words) %>%
  group_by(feature) %>%
  mutate(highest_comment_magnitude = frequency == max(frequency[!grepl("rule", corp)]),
         highest_comment_percent = percent == max(percent[!grepl("rule", corp)])) %>%
  ungroup()

number_of_words <- length(unique(single_words$feature))

write_csv(single_words, "./output_nj/06_single_word_comparison_to_final_rule_nj.csv")

common_words_summary <- single_words %>%
  group_by(corp) %>%
  summarise(highest_comment_magnitude = sum(highest_comment_magnitude),
            highest_comment_percent = sum(highest_comment_percent)) %>%
  ungroup()

