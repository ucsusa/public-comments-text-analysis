## This script creates single word tokens of each corpus.
## The script removes all stopwords, punctuation, numbers, padding, and symbols. Additional stopwords can be added in this R script as needed, "./r_scripts/999_stop_words"
## The script then tokenizes the corpuses to single words, creating a tidy data set of words, the source of the data, and the word count frequency within each source of data.
## The script then creates a table of a set of chosen keywords in their context in each of the corpuses.

library(tidyverse)
library(tidytext)
library(quanteda)
library(quanteda.textstats)


##Run stopword scripts
source("./r_scripts_general/999_stop_words.R")

source("./r_scripts_general/999_remove_stop_words.R")

## Pull in Single word frequency
all_most_single_words <- read_csv("../output_co/05_single_word_frequencies_co.csv")

## Run keywords in context
key_words <- c("jobs", "harm", "zero", "sake", "like", "more", "no", "not", "fail", "trust", "upgrade", "upgrades", "grandfather", "grandfathered", "real", "world")

## Use single word frequency? Loop through this.

all_kwic <- data.frame(stringsAsFactors = FALSE)

for(i in 1:length(all_corpuses)){
  
  keywords <- key_words #keywords <- filter(all_most_single_words, corp = all_corpuses[[i]]$corpus_name[1])
  
  toks_kwic <- tokens(all_corpuses[[i]], 
                      remove_punct = TRUE, 
                      remove_symbols = TRUE, 
                      remove_numbers = TRUE,
                      remove_url = TRUE,
                      padding = TRUE)
  
  remove_stop_words(toks_kwic)
  
  toks_kwic <- toks_kwic[lengths(toks_kwic) > 0]
  
  object_kwic <- kwic(toks_kwic, keywords)
  
  object_kwic <- object_kwic %>%
    mutate(corp = docvars(all_corpuses[[i]])$corpus_name[1])
  
  all_kwic <- bind_rows(all_kwic, object_kwic)
}

write_csv(all_kwic, "./output_co/05_keywords_in_context_co.csv")
