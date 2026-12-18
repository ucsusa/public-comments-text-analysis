library(tidyverse)
library(tidytext)
library(RColorBrewer)

### Q3: how did commenters FEEL about most-discussed revisions?

get_sentiment_frequencies <- function(dictionary){
  sentiment_frequencies <- context_wo_stopwords %>%
    left_join(dictionary, by = "word", relationship = "many-to-many") %>% 
    
    group_by(revision, sentiment) %>% 
    summarise(  
      sentiment_freq = n(),
      rev_word_freq = unique(rev_word_freq), # preserve 'rev_word_freq' col
      .groups = "drop"  
    ) %>%
    
    # remove NA sentiments 
    filter(!is.na(sentiment)) %>%
    
    # calculate percentage of emotive words  
    mutate(percentage = round(sentiment_freq / rev_word_freq * 100, 1))
  
  return(sentiment_frequencies)
}

# credit to LADA's Martin Schweinberger, from whom I borrowed a lot of the following code 
# https://ladal.edu.au/tutorials/sentiment/sentiment.html#basic

## 1. get the first 15 tokens (excl. stopwords) following each mention of one of the top 5 most-discussed revisions
context_wo_stopwords <- tibble()
for (rev in top_5_revs){
  context <- tokens_v2 %>%
    
    # sometimes, people will speak about revisions in succession. exclude these section signs and numbers
    tokens_remove(pattern = "§") %>% 
    tokens_remove(pattern = paste0("^(?!", rev, "$)\\d+$"), valuetype = "regex") %>%
    
    # get KWICs
    kwic(rev, window = 15) %>%
    tibble() %>%
    select(c("docname", "post", "pattern"))
  
  # append these KWICs to the 'context_wo_stopwords' dataframe,
  context_wo_stopwords <- bind_rows(context_wo_stopwords, context)
}

## 2. count the number of tokens / revision (we'll use this later)
context_wo_stopwords <- context_wo_stopwords %>%
  separate_longer_delim(post, delim = " ") %>%
  rename(c(word = post, revision = pattern)) %>%
  group_by(revision) %>%
  mutate(rev_word_freq = n()) %>%
  ungroup()

## 3. join the 'context_wo_stopwords' dataframe w/ 
# (a) the Word-Emotion Association Lexicon and (b) the wordstemmed Bing lexicon
# then, calculate sentiment frequencies

# (a)
# Mohammad, Saif M, and Peter D Turney. 2013. 
# Crowdsourcing a Word-Emotion Association Lexicon. Computational Intelligence 29 (3): 436–65. 
# https://doi.org/https://doi.org/10.1111/j.1467-8640.2012.00460.x.
nrc <- get_sentiments(lexicon = "nrc") %>%
  mutate(word = char_wordstem(word))
nrc_sentiment_frequencies <- get_sentiment_frequencies(nrc)

# review each sentiment for additional stopwords and add these to 03_clean_data.R 
# emot_words <- context_wo_stopwords %>%
  # left_join(nrc, by = "word", relationship = "many-to-many") %>% 
  # filter(sentiment == "trust")
# sort(table(emot_words$word), decreasing = TRUE)

# (b)
# Minqing Hu and Bing Liu, 
# “Mining and summarizing customer reviews.”, Proceedings of the ACM SIGKDD International Conference on Knowledge Discovery & Data Mining (KDD-2004), 2004.
bing <- get_sentiments(lexicon = "bing") %>%
  mutate(word = char_wordstem(word))
bing_sentiment_frequencies <- get_sentiment_frequencies(bing)

## 4. visualize results

# (a)
nrc_sentiment_frequencies %>%  
  filter(  
    sentiment != "positive",  
    sentiment != "negative"  
  ) %>%  
  mutate( 
    sentiment = factor(sentiment, levels = c(  
      "anger", "fear", "disgust", "sadness",  
      "surprise", "anticipation", "trust", "joy"  
    )),
    revision = factor(revision, levels = top_5_revs)) %>%
  
  ggplot(aes(revision, percentage, fill = sentiment)) +  
  geom_col(position = position_dodge(), alpha = 0.9) +
  
  labs(  
    title = "Comment Sentiment by Revision",  
    subtitle = "ordered from negative (red) to positive (blue)",  
    x = "Revision", y = "Percentage of Words (%)"  
  ) + 
  scale_x_discrete(labels = labels) +
  theme_minimal() +
  theme(legend.position = "right") +
  scale_fill_brewer(palette = "RdBu", name = "Emotion") +
    
  coord_flip()

setwd(getActiveProject())
setwd("./images_plots_omb_rule")
ggsave("nrc_sentiment_frequencies.png")

# (b)

figure_6_caption <- "Figure 6: Estimate of positive and negative sentiment based on words used in the public comments on the proposed changes to Regulation for Federal Financial Assistance"



bing_sentiment_frequencies %>%
  mutate(revision = factor(revision, levels = top_5_revs)) %>%
  
  ggplot(aes(revision, percentage, fill = sentiment)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Comment Sentiment by Revision",
       x = "Revision",
       y = "Percentage of Words (%)",
       fill = "Sentiment") +
  scale_x_discrete(labels = labels) +
  theme_minimal() +
  scale_fill_manual(values = c("lightgrey", "darkgrey"))  +
  labs(caption = str_wrap(figure_6_caption, width = 120)) +
  theme(plot.caption = element_text(size = 8, margin = margin(t = 10), hjust = 0, plot.caption.position = "panel"))

ggsave("bing_sentiment_frequencies.png", dpi = 600)
