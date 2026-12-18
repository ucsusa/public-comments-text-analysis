## This script pulls the single word frequency table, assigns a sentiment to the words, and then charts the outcomes.

library(quanteda)
library(tidytext)
library(tidyverse)
library(textdata)

# Pull in sentiment datasets
sentiments <- get_sentiments("bing")
sentiments_graduated <- get_sentiments("afinn")
sentiments_descriptive <- get_sentiments("nrc")

# Pull in the single word frequency table
all_single_words <- read_csv("./output_ma/05_single_word_frequencies_ma.csv")

#Start with positive and negative sentiments and charts
single_words_sentiments <- inner_join(sentiments, all_single_words, c("word" = "feature"))

#Check for number of rows that didn't join
nrow(single_words_sentiments)/nrow(all_single_words)



## Assign a numeric to the negative and positive sentiments
single_words_sentiments <- single_words_sentiments %>%
    mutate(freq_percent = frequency/total_words,
           pos_neg = ifelse(sentiment == "negative", -1 * frequency, frequency),
           pos_neg_per = ifelse(sentiment == "negative", -1 * freq_percent, freq_percent)) %>%
  filter(frequency > 1)
  

##Make a plot to compare March 7 10am and 6pm
single_words_sentiments_daytime_evening <- single_words_sentiments %>%
  filter(!grepl("rule", corp)) %>%
  mutate(corp = case_when(grepl("daytime", corp) ~ "Daytime Hearing",
                          grepl("evening", corp) ~ "Evening Hearing"))

ggplot(single_words_sentiments_daytime_evening, aes(pos_neg, reorder(word, pos_neg), fill = sentiment)) +
    geom_col(show.legend = FALSE) +
    xlab("Word count") +
    ylab(NULL) +
    theme(axis.text.y = element_text(size = 6)) +
  facet_wrap(~corp)
  
ggsave("./images_plots_ma/06_sentiment_plot_combined.png", height = 4, width = 5, limitsize = FALSE)

single_words_sentiments_filtered <- single_words_sentiments %>%
  filter(!grepl("rule", corp)) %>%
  mutate(corp = case_when(grepl("_1|_10", corp) ~ "Daytime Hearings",
                          grepl("_6", corp) ~ "Evening Hearings",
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

ggsave("./images_plots_ma/06_single_word_sentiment_plot_all_comments_ma.jpg", height = 3, width = 4, units = "in")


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
  filter(!grepl("rule", corp),
         grepl("combined|written", corp)) %>%
  mutate(corp = case_when(grepl("daytime", corp) ~ "Daytime Hearings",
                          grepl("evening", corp) ~ "Evening Hearings",
                          grepl("written", corp) ~ "Written"))

two_aggregates <- c("positive", "negative")

single_words_feelings_summary$sentiment <- with(single_words_feelings_summary, droplevels(factor(sentiment, levels = c(two_aggregates, sort(setdiff(sentiment, two_aggregates))))))
                                                                                                                 
## Make a plot of the various feeling words from each comment session
ggplot(single_words_feelings_summary) +
  geom_col(aes(round(freq_percent, digits = 2), sentiment), fill = "cornflowerblue", position = "dodge") +
  facet_grid(~corp) +
  xlab(NULL) +
  ylab(NULL) +
  scale_color_manual(values = cols) +
  scale_fill_manual(values = cols) +
  theme(axis.text.x = element_text(size = 4, hjust = .5, face = "plain"))
        
ggsave("./images_plots_ma/06_single_word_specific_sentiment_plot_all_comments_ma.jpg", width = 5, height = 4, units = "in")
       
##Resources
# https://brand24.com/blog/context-analysis/ # this provides an idea to quickly set up text to read through and find frequent words, words with negative/positive connotations. Then we could re-save the document as a word document.
