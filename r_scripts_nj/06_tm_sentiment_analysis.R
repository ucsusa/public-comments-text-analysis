## This script pulls the single word frequency table, assigns a sentiment to the words, and then charts the outcomes.

library(quanteda)
library(tidytext)
library(tidyverse)
library(textdata)
library(qdapTools)

setwd(getActiveProject())


# Pull in sentiment datasets
sentiments <- get_sentiments("bing")
sentiments_graduated <- get_sentiments("afinn")
sentiments_descriptive <- get_sentiments("nrc")

# Pull in the single word frequency table
all_single_words <- read_csv("./output_nj/05_single_word_frequencies_nj.csv")

#Start with positive and negative sentiments and charts
single_words_sentiments <- inner_join(sentiments, all_single_words, c("word" = "feature"))

#Check for number of rows that didn't join
nrow(single_words_sentiments)/nrow(all_single_words)



## Assign a numeric to the negative and positive sentiments
single_words_sentiments <- single_words_sentiments %>%
    mutate(freq_percent = frequency/total_words,
           pos_neg = ifelse(sentiment == "negative", -1 * frequency, frequency),
           pos_neg_per = ifelse(sentiment == "negative", -1 * freq_percent, freq_percent))
  

##Make a plot to compare 3pm and 6pm in Trenton
single_words_sentiments_trenton <- single_words_sentiments %>%
  filter(grepl("3|6", corp)) %>%
  mutate(corp = case_when(grepl("3", corp) ~ "Trenton 3pm Hearing",
                          grepl("6", corp) ~ "Trenton 6pm Hearing"))

ggplot(single_words_sentiments_trenton, aes(pos_neg, reorder(word, pos_neg), fill = sentiment)) +
    geom_col(show.legend = FALSE) +
    xlab("Word count") +
    ylab(NULL) +
    theme(axis.text.y = element_text(size = 6)) +
  facet_wrap(~corp)
  
ggsave("./images_plots_nj/06_sentiment_plot_trenton_nj.png", height = 4, width = 5, limitsize = FALSE)

## Make a positive vs negative plot and facet it for all comments. No rule corpuses will be included. It does not make sense to look at sentiment in rules.

single_words_sentiments_filtered <- single_words_sentiments %>%
  filter(!grepl("rule", corp)) %>%
  mutate(corp = case_when(grepl("3", corp) ~ "Trenton 3pm",
                          grepl("6", corp) ~ "Trenton 6pm",
                          grepl("camden", corp) ~ "Camden",
                          grepl("newark", corp) ~ "Newark",
                          grepl("virtual", corp) ~ "Virtual",
                          grepl("written", corp) ~ "Written")) %>%
  group_by(corp, sentiment) %>%
  summarise(frequency = sum(freq_percent, na.rm = TRUE),
            pos_neg_per = sum(pos_neg_per, na.rm = TRUE))
  
cols = c("positive" = "#1f78b4", "negative" = "#b2df8a")
ggplot(single_words_sentiments_filtered) +
  geom_col(aes(pos_neg_per, reorder(corp, pos_neg_per), colour = sentiment, fill = sentiment), position = "stack") +
  #facet_wrap(~corp) +
  xlab(NULL) +
  ylab(NULL) +
  scale_color_manual(values = cols) +
  scale_fill_manual(values = cols)

ggsave("./images_plots_nj/06_single_word_sentiment_plot_all_comments_nj.jpg", height = 2, width = 4,units = "in")


## Next, try a closer look at the feelings involved in the words at each comment period.
single_words_feelings <- inner_join(sentiments_descriptive, all_single_words, by = c("word" = "feature"), relationship = "many-to-many")

#Check for number of rows that didn't join
nrow(single_words_feelings %>% select(word, corp) %>% unique())/nrow(all_single_words)


## Summarize the feelings dataset
## Each needs to be a percent of total words
single_words_feelings_summary <- single_words_feelings %>%
  mutate(freq_percent = frequency/total_words) %>%
  group_by(sentiment, corp) %>%
  summarise(frequency = sum(frequency, na.rm = T),
            freq_percent = sum(freq_percent, na.rm = T)) %>%
  ungroup() %>%
  filter(!grepl("rule", corp)) %>%
  mutate(corp = case_when(grepl("3", corp) ~ "Trenton 3pm",
                          grepl("6", corp) ~ "Trenton 6pm",
                          grepl("camden", corp) ~ "Camden",
                          grepl("newark", corp) ~ "Newark",
                          grepl("virtual", corp) ~ "Virtual",
                          grepl("written", corp) ~ "Written"))

two_aggregates <- c("positive", "negative")

single_words_feelings_summary$sentiment <- with(single_words_feelings_summary, droplevels(factor(sentiment, levels = c(two_aggregates, sort(setdiff(sentiment, two_aggregates))))))
                                                                                                                 
## Make a plot of the various feeling words from each comment session

figure_5_caption <- "Figure 5: Specific sentiment frequency by public comment opportunities for the New Jersey's Environmental Justice Rule (N.J.A.C. 7:1C)"

ggplot(single_words_feelings_summary) +
  geom_col(aes(round(freq_percent, digits = 2), sentiment), fill = "darkgrey", position = "dodge") +
  facet_grid(~corp) +
  xlab(NULL) +
  ylab(NULL) +
  scale_color_manual(values = cols) +
  scale_fill_manual(values = cols) +
  theme(axis.text.x = element_text(size = 4, hjust = .5, face = "plain")) +
  labs(caption = str_wrap(figure_5_caption)) +
  theme(plot.caption = element_text(size = 8, margin = margin(t = 10), hjust = 0, plot.caption.position = "panel"))
        
ggsave("./images_plots_nj/06_single_word_specific_sentiment_plot_all_comments_nj.jpg", width = 6, height = 2, units = "in")
       
