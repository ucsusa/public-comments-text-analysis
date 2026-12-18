library(tidyverse)
library(tm)
library(textutils)
library(quanteda)
library(quanteda.textstats)
library(rstudioapi)

setwd(getActiveProject())

setwd("./data_info/omb_rule/processed_data")
comments_and_attachments_df <- read_csv("comments_and_attachments_df.csv")

## 1. do an initial cleaning of text data
clean_text <- function(text){
  
  # remove HTML elements (<br>, <p>, etc.)
  text <- gsub("<[^>]+>", " ", text)
  
  text <- text %>%
    str_to_lower() %>% # convert text to lower case
    str_replace_all(c(
    "&laquo;" = "", # remove HTML entities
    "&raquo;" = "",
    "&ndash;" = "",
    "&mdash;" = "",
    "&lt;" = "",
    "&gt;" = "",
    "&amp;" = "",
    "&lsquo;" = "",
    "&rsquo;" = "",
    "&ldquo;" = "",
    "&rdquo;" = "",
    "&quot;" = "",
    "&apos;" = "",
    "&#39;" = "",
    "\n" = " ",
    "&sect" = "§" # keep this
  )) %>%
    
    # remove punctuation
    removePunctuation() %>%
    
    # remove common letter openings and closings
    removeWords(c("dear", "to whom it may concern", "sincerely", "respectfully", "best regards")) %>%
      
    # strip whitespace
    stripWhitespace()
  
  return(text)
}

comments_and_attachments_df_cleaned <- comments_and_attachments_df %>%
  mutate(
    comment = clean_text(comment),
    att_text = clean_text(att_text)
  )

write_csv(comments_and_attachments_df_cleaned, "comments_and_attachments_df_CLEAN.csv")

## 2. create 2 token sets
# one w/o wordstemming, w/o negated term correction, and w/ stopwords (v1) ... for a human to read
# one w/ wordstemming, w/ negated term correction, and w/o stopwords (v2) ... for sentiment analysis

corpus <- corpus(c(comments_and_attachments_df_cleaned$comment, comments_and_attachments_df_cleaned$att_text))
tokens_v1 <- tokens(corpus) 

# correct negated terms, identified via document-length-weighted term frequency
# negated_term_frequency <- tokens_v1 %>%
  # tokens_ngrams(2) %>%
  # tokens_select(c("not_*", "dont_*", "no_*", "nor_*", "never_*", "rarely_*", "hardly_*", "barely_*")) %>%
  # dfm() %>%
  # dfm_weight("prop") %>%
  # textstat_frequency() %>%
  # as_tibble()

tokens_v2 <- tokens_v1 %>%
  tokens_replace(phrase(c("not allow", "not support", "not pass", "not want", "not align", "not let", "not perfect", "dont want", "not believe", "not agree", "not qualified", "not go", "not approve")),
                 c("prohibit", "oppose", "fail", "refuse", "misalign", "prohibit", "imperfect", "refuse", "doubt", "disagree", "unqualified", "stop", "disapprove")) %>%
  
  # remove common stopwords & wordstem
  tokens_remove(stopwords("en")) %>%
  tokens_wordstem()

# remove domain-specific stopwords, identified via document-length-weighted term frequency
# https://rpubs.com/eR_ic/stop_words
term_frequency <- tokens_v2 %>%
  dfm() %>%
  dfm_weight("prop") %>%
  textstat_frequency() %>%
  as_tibble()
head(term_frequency$feature, 80)

additional_stopwords <- head(term_frequency$feature, 80) %>%
  keep(~ !.x %in% c("oppos", "pleas", "support", "stop", "advanc", "communiti", "progress", "innov", "power", "urg", "concern", "improv"))

tokens_v2 <- tokens_v2 %>%
  tokens_remove(c(additional_stopwords, "author", "attend", "final", "institut", "journal", "person", "profession", "professor", "result", "senior")) # author, attend, ... senior identified in 06_sentiment_analysis

