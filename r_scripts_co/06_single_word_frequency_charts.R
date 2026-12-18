## This script pulls from the 05_tm_single_word_frequencies_co script and provides comparison tables of words in the draft rule and not in the final rule and vice versa.

library(tidyverse)
library(ggplot2)

# Draft vs final single word frequencies
all_most_single_words <- read_csv("./output_co/05_single_word_frequencies_co.csv")

rule_words <- all_most_single_words %>%
  filter(grepl("rule", corp)) %>%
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

write_csv(not_in_draft, "./output_co/06_sw_not_in_draft_co.csv")

not_in_rule <- wide_rule_words %>%
  filter(is.na(`Final Rule`)) %>%
  select(feature)

write_csv(not_in_rule, "./output_co/06_sw_not_in_rule_co.csv")

##Make a simple version of the rule_words dataframe
simple <- read_csv("./output_co/05_basic_counts_types_co.csv")

  
## Funnel chart of words in both final and draft rule
total_draft <- simple %>%
  filter(document == "co_draft_rule_corpus") %>%
  select(total_words)

total_rule <- simple %>%
  filter(document == "co_final_rule_corpus") %>%
  select(total_words)

wide_rule_words_both <- wide_rule_words %>%
  filter(!is.na(`Final Rule`&`Draft Rule`)) %>%
  pivot_longer(cols = c("Draft Rule", "Final Rule"), names_to = "draft_final", values_to = "frequency") %>%
  mutate(frequency = ifelse(draft_final == "Draft Rule", -(frequency)/total_draft$total_words, frequency/total_rule$total_words))

# Configure breaks for the graph
brks <- c(seq(-200, 200, by = 10))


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

ggsave("../images_plots_co/06_single_word_frequency_percent_plot_rules_both_co.jpg", height = 4, width = 4, units = "in")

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

ggsave("./images_plots_co/06_single_word_frequency_plot_rules_co.jpg", width = 4, height = 4, units = "in")
