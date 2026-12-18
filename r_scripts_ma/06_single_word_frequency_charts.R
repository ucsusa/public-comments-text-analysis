## This script pulls from the 05_tm_single_word_frequencies_ma script and develops the comparison charts for the final vs draft rule. It also pulls lists of words used in the draft rule and not in the final rule and vice versa.The script also develops charts for comparisons of comments provided orally in the daytime vs evening.

library(tidyverse)
library(ggplot2)

# Draft vs final single word frequencies
all_most_single_words <- read_csv("./output_ma/05_single_word_frequencies_ma.csv")

rule_words <- all_most_single_words %>%
  filter(grepl("rule", corp),
         !grepl("combined", corp)) %>%
  group_by(corp) %>%
  mutate(number = 1:n(),
         freq_percent = frequency/total_words) %>%
  arrange(desc(freq_percent)) %>%
  slice(1:30) %>%
  ungroup() %>%
  mutate(corp = case_when(grepl("draft", corp) ~ "Draft Rule",
                           grepl("final", corp) ~ "Final Rule")) %>%
  filter(frequency > 1)

wide_rule_words <- rule_words %>%
  select(feature, corp, frequency) %>%
  pivot_wider(names_from = corp, values_from = frequency)

not_in_draft <- wide_rule_words %>%
  filter(is.na(`Draft Rule`)) %>%
  select(feature)

write_csv(not_in_draft, "./output_ma/06_sw_not_in_draft_ma.csv")

not_in_rule <- wide_rule_words %>%
  filter(is.na(`Final Rule`)) %>%
  select(feature)

write_csv(not_in_rule, "./output_ma/06_sw_not_in_rule_ma.csv")

##Make a simple version of the rule_words dataframe
simple <- read_csv("./output_ma/05_basic_counts_types_ma.csv")

  
## Funnel chart of words in both final and draft rule
total_draft <- simple %>%
  filter(document == "draft_rule_language_corpus") %>%
  select(total_words)

total_rule <- simple %>%
  filter(document == "final_rule_language_corpus") %>%
  select(total_words)

wide_rule_words_both <- wide_rule_words %>%
  filter(!is.na(`Final Rule`&`Draft Rule`)) %>%
  pivot_longer(cols = c("Draft Rule", "Final Rule"), names_to = "draft_final", values_to = "frequency") %>%
  mutate(frequency = ifelse(draft_final == "Draft Rule", -(frequency)/total_draft$total_words, frequency/total_rule$total_words))

# Configure breaks for the graph
brks <- c(seq(-200, 200, by = 0.010))


ggplot(wide_rule_words_both, aes(x = reorder(feature, abs(frequency)), y = frequency, fill = draft_final)) +
  geom_bar(stat = "identity", width = .6) +
  scale_y_continuous(breaks = brks) +
  coord_flip() +
  theme_minimal() +
  labs(title="Top words: Draft and final rule") +
  xlab(NULL) +
  ylab("% of total words") +
  scale_fill_manual(values=c("orange", 
                             "lightblue")) +
  theme(plot.title = element_text(hjust = .5),
        axis.ticks = element_blank(),
        legend.title = element_blank())

ggsave("./images_plots_ma/06_single_word_frequency_percent_plot_rules_both_ma.jpg", height = 4, width = 4, units = "in")

wide_rule_words_both <- wide_rule_words %>%
  filter(!is.na(`Final Rule`&`Draft Rule`))

ggplot(rule_words) +
  geom_text(aes(1, -number, label = feature)) +
  facet_wrap(~corp) +
  xlab(NULL) +
  ylab(NULL) +
  theme(axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank()) +
  theme(axis.title.y = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank()) +
  theme(legend.position = "none") +
  scale_size_continuous(range = c(2, 7))

ggsave("./images_plots_ma/06_single_word_frequency_plot_rules_ma.jpg", width = 4, height = 4, units = "in")

ggplot(rule_words) +
  geom_text(aes(1, -number, label = feature)) +
  facet_wrap(~corp) +
  xlab(NULL) +
  ylab(NULL) +
  theme(axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank()) +
  theme(axis.title.y = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank()) +
  theme(legend.position = "none") +
  scale_size_continuous(range = c(2, 7))

ggsave("./images_plots_ma/06_single_word_freq_percent_plot_rules_ma.jpg", width = 4, height = 4, units = "in")


ggplot(rule_words) +
  geom_text(aes(1, -number, label = feature)) +
  facet_wrap(~corp) +
  xlab(NULL) +
  ylab(NULL) +
  theme(axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank()) +
  theme(axis.title.y = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank()) +
  theme(legend.position = "none") +
  scale_size_continuous(range = c(2, 7))

ggsave("./images_plots_ma/06_single_word_freq_plot_rules_ma.jpg", height = 4, width = 4, units = "in")

## Compare Evening and Daytime hearings

comment_combined <- all_most_single_words %>%
  filter(!grepl("rule|written", timing)) %>%
  group_by(corp) %>%
  mutate(number = 1:n(),
         freq_percent = frequency/total_words) %>%
  slice_max(., order_by = frequency, n = 30) %>%
  ungroup() %>%
  mutate(corp = case_when(grepl("evening", timing) ~ "Evening Hearings",
                          grepl("daytime", timing) ~ "Daytime Hearings"))


wide_comment_combined <- comment_combined %>%
  group_by(feature, timing) %>%
  summarise(frequency = sum(frequency, na.rm = T)) %>%
  ungroup() %>%
  pivot_wider(., names_from = timing, values_from = frequency)

not_atdaytime <- wide_comment_combined %>%
  filter(is.na(daytime)) %>%
  select(feature)

write_csv(not_atdaytime, "./output_ma/06_sw_not_daytime_ma.csv")

not_atevening <- wide_comment_combined %>%
  filter(is.na(evening)) %>%
  select(feature)

write_csv(not_atevening, "./output_ma/06_sw_not_evening_ma.csv")

## Funnel chart of words in both daytime and evening hearings
total_daytime_evening <- wide_comment_combined %>%
  pivot_longer(., -feature, names_to = "timing", values_to = "frequency") %>%
  group_by(timing) %>%
  summarise(total_frequency = sum(frequency, na.rm = T)) %>%
  ungroup()

total_daytime <- total_daytime_evening$total_frequency[total_daytime_evening$timing == "daytime"]
total_evening <- total_daytime_evening$total_frequency[total_daytime_evening$timing == "evening"]


wide_comment_combined_both <- wide_comment_combined %>%
  filter(!is.na(daytime & evening)) %>%
  pivot_longer(cols = c("daytime", "evening"), names_to = "atdaytime_atevening", values_to = "frequency") %>%
  mutate(frequency = ifelse(atdaytime_atevening == "daytime", -(frequency)/total_daytime, frequency/total_evening))

# Configure breaks for the graph
brks <- c(seq(-200, 200, by = 10))


ggplot(wide_comment_combined_both, aes(x = reorder(feature, abs(frequency)), y = frequency, fill = atdaytime_atevening)) +
  geom_bar(stat = "identity", width = .6) +
  scale_y_continuous(breaks = brks) +
  coord_flip() +
  theme_minimal() +
  labs(title="Top words: Daytime and Evening Hearings") +
  xlab(NULL) +
  ylab("% of total words") +
  scale_fill_manual(values=c("orange", 
                             "lightblue")) +
  theme(plot.title = element_text(hjust = .5),
        axis.ticks = element_blank(),
        legend.title = element_blank())

ggsave("./images_plots_ma/06_single_word_frequency_plot_march_daytime_evening.jpg", height = 3, width = 4, units = "in")

