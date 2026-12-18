## This script pulls from the 05_tm_single_word_frequencies script and develops a comparison chart of single word frequency for the draft vs the final rule.

library(tidyverse)
library(ggplot2)
library(rstudioapi)

setwd(getActiveProject())

# Draft vs final single word frequencies
all_most_single_words <- read_csv("./output_nj/05_single_word_frequencies_nj.csv")

rule_words <- all_most_single_words %>%
  filter(grepl("rule", corp)) %>%
  group_by(corp) %>%
  mutate(number = 1:n(),
         freq_percent = frequency/total_words) %>%
  arrange(desc(freq_percent)) %>%
  slice(1:50) %>%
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

write_csv(not_in_draft, "./output_nj/06_sw_not_in_draft_nj.csv")

not_in_rule <- wide_rule_words %>%
  filter(is.na(`Final Rule`)) %>%
  select(feature)

write_csv(not_in_rule, "./output_nj/06_sw_not_in_rule_nj.csv")

##Make a simple version of the rule_words dataframe
simple <- read_csv("./output_nj/05_basic_counts_types_nj.csv")

  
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
  mutate(frequency = ifelse(draft_final == "Draft Rule", -(frequency)/total_draft$total_words, frequency/total_rule$total_words)) %>%
  slice_max(order_by = feature, n = 20)

# Configure breaks for the graph
brks <- c(seq(-200, 200, by = 0.01))
figure_2_caption <- "Figure 2: Comparison of the frequency of top occuring words between the draft and final New Jersey's Environmental Justice Rule (N.J.A.C. 7:1C)"

ggplot(wide_rule_words_both, aes(x = reorder(feature, abs(frequency)), y = frequency, fill = draft_final)) +
  geom_bar(stat = "identity", width = .6) +
  scale_y_continuous(breaks = brks) +
  coord_flip() +
  theme_minimal() +
  labs(title = "Top words: Draft and final rule") +
  xlab(NULL) +
  ylab("% of total words") +
  scale_fill_manual(values=c("lightgrey", 
                             "darkgrey")) +
  theme(plot.title = element_text(hjust = .5),
        axis.ticks = element_blank(),
        legend.title = element_blank()) +
  labs(caption = str_wrap(figure_2_caption, width = 45)) +
  theme(plot.caption = element_text(size = 12, margin = margin(t = 10), hjust = 0, plot.caption.position = "panel"))

ggsave("./images_plots_nj/06_single_word_frequency_percent_plot_rules_both_nj.jpg", height = 4, width = 4, units = "in", dpi = 600)


##Make swf chart of straight counts
wide_rule_words_both <- wide_rule_words %>%
  filter(!is.na(`Final Rule`&`Draft Rule`)) %>%
  pivot_longer(cols = c("Draft Rule", "Final Rule"), names_to = "draft_final", values_to = "frequency") %>%
  mutate(frequency = ifelse(draft_final == "Draft Rule", -frequency, frequency)) #%>%
  #slice_max(order_by = feature, n = 40)

# Configure breaks for the graph
brks <- c(seq(-200, 200, by = 50))


ggplot(wide_rule_words_both, aes(x = reorder(feature, abs(frequency)), y = frequency, fill = draft_final)) +
  geom_bar(stat = "identity", width = .6) +
  scale_y_continuous(breaks = brks) +
  coord_flip() +
  theme_minimal() +
  labs(title = "Top words: Draft and final rule") +
  xlab(NULL) +
  ylab("Number of total words") +
  scale_fill_manual(values=c("orange", 
                             "lightblue")) +
  theme(plot.title = element_text(hjust = .5),
        axis.ticks = element_blank(),
        legend.title = element_blank())

ggsave("./images_plots_nj/06_single_word_frequency_plot_rules_both_nj.jpg", height = 4, width = 4, units = "in")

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

ggsave("./images_plots_nj/06_single_word_frequency_plot_rules_nj.jpg", height = 5, width = 3, units = "in")

