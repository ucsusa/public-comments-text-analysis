## This script creates single word tokens of each corpus.
## The script removes all stopwords, punctuation, numbers, padding, and symbols. Additional stopwords can be added in this R script as needed, "../r_scripts_ma/999_stop_words"
## The script then tokenizes the corpuses to single words, creating a tidy data set of words, the word count frequency within each source of data, and saves it as a table.

library(tidyverse)
library(tidytext)
library(quanteda)
library(quanteda.textstats)
library(rstudioapi)

# Reset the working directory to the project root
setwd(getActiveProject())

##Run stopword scripts
source("./r_scripts_general/999_stop_words.R")

source("./r_scripts_general/999_remove_stop_words.R")

## Single word frequency
all_most_single_words <- data.frame(stringsAsFactors = FALSE)

for(i in 1:length(all_corpuses)){
  toks_swf <- tokens(all_corpuses[[i]], 
                     remove_punct = TRUE, 
                     remove_symbols = TRUE, 
                     remove_numbers = TRUE,
                     padding = TRUE) %>%
    tokens_replace(phrase(c("not allow", "not support", "not pass", "not want", "not align", "not let", "not perfect", "dont want", "not believe", "not agree", "not qualified", "not go", "not approve")),
                 c("prohibit", "oppose", "fail", "refuse", "misalign", "prohibit", "imperfect", "refuse", "doubt", "disagree", "unqualified", "stop", "disapprove"))
  
  toks_swf <- tokens_wordstem(toks_swf)
  toks_swf <- remove_stop_words(toks_swf)
  
  
  dfmat_swf <- dfm(tokens(toks_swf))
  
  comments_freq <- textstat_frequency(dfmat_swf) %>%
    filter(!grepl("[0-9]", feature),
           !grepl("[[:punct:]]", feature),
           !grepl("\\-|\\.", feature),
           !grepl("ejis", feature),
           nchar(feature) > 2,
           !feature %in% all_stop_words,
           feature != "FALSE")
  
  total_word_count <- sum(comments_freq$frequency)
  
  most_single_words <- comments_freq %>%
    mutate(corp = docvars(all_corpuses[[i]])$corpus_name[1],
           total_words = total_word_count) # total words without stop words
  
  all_most_single_words <- bind_rows(most_single_words, all_most_single_words)
  print(i)
}

all_most_single_words <- all_most_single_words %>%
  mutate(timing = ifelse(grepl("10_|1_|daytime", corp), "daytime",
                         ifelse(grepl("6_|evening", corp), "evening", 
                                ifelse(grepl("rule", corp), "rule",
                                       ifelse(grepl("written", corp), "written", "other")))))

write_csv(all_most_single_words, "./output_ma/05_single_word_frequencies_ma.csv")
