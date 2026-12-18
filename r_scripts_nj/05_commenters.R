## This script creates single word tokens of each corpus.
## The script removes all stopwords, punctuation, numbers, padding, and symbols. Additional stopwords can be added in this R script as needed, "../r_scripts/999_stop_words"
## The script then tokenizes the corpuses to single words, creating a tidy data set of words, the source of the data, and the word count frequency within each source of data.

library(tidyverse)
library(tidytext)
library(quanteda)
library(quanteda.textstats)


##Run stopword scripts
source("./r_scripts_general/999_stop_words.R")

source("./r_scripts_general/999_remove_stop_words.R")

## Single word frequency
all_sentences <- data.frame(stringsAsFactors = FALSE)

for(i in 1:length(all_corpuses)){
  toks_swf <- tokens(all_corpuses[[i]],
                     what = "sentence",
                     remove_punct = TRUE, 
                     remove_symbols = TRUE, 
                     remove_numbers = TRUE,
                     padding = TRUE)
  
  
  toks_swf <- tokens_wordstem(toks_swf)
  toks_swf <- remove_stop_words(toks_swf)
  
  dfmat_swf <- dfm(tokens(toks_swf))
} 
  
  get_individuals <- function(text){
    individuals <- text %>%
      corpus() %>%
      tokens() %>%
      kwic(phrase(c("as an", "as a", "i am a")), 3) %>%
      pull("post")
    
    return(individuals)
  }
  
  commenters <- get_individuals(toks_swf)
commenters  
