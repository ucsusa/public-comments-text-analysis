## This script compares word frequency between comments and final rule words, looking for which comments had the most number of words in common with the final rule.

library(tidyverse)

## Pull in most frequent single words from each comment type and period.

single_words <- read_csv("./output_ma/05_single_word_frequencies_ma.csv")

single_words <- single_words %>%
  filter(!grepl("draft|combined", corp)) %>%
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

write_csv(single_words, "./output_ma/06_single_word_comparison_to_final_rule.csv")

common_words_summary <- single_words %>%
  group_by(corp) %>%
  summarise(highest_comment_magnitude = sum(highest_comment_magnitude),
            highest_comment_percent = sum(highest_comment_percent)) %>%
  ungroup()

write_csv(common_words_summary, "./output_ma/06_single_word_comparison_to_final_rule_summary_ma.csv")


## Pull in the comments with the highest words in common with the final rule, using the aggregate daytime/evening corpuses.

single_words <- read_csv("./output_ma/05_single_word_frequencies_ma.csv")

single_words <- single_words %>%
  filter(grepl("final|combined|written", corp),
         !grepl("rules", corp)) %>%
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

write_csv(single_words, "./output_ma/06_single_word_comparison_to_final_rule.csv")

common_words_summary <- single_words %>%
  group_by(corp) %>%
  summarise(highest_comment_magnitude = sum(highest_comment_magnitude),
            highest_comment_percent = sum(highest_comment_percent)) %>%
  ungroup()

write_csv(common_words_summary, "./output_ma/06_single_word_comparison_to_final_rule_summary_combined_ma.csv")

