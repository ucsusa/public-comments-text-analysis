## This script creates single word tokens of each corpus.
## The script removes all stopwords, punctuation, numbers, padding, and symbols. Additional stopwords can be added in this R script as needed, "../r_scripts_general/999_stop_words"
## The the script looks for the words around several key words with negative words preceding.

library(tidyverse)
library(tidytext)
library(quanteda)
library(quanteda.textstats)


##Run stopword scripts
source("./r_scripts_general/999_stop_words.R")

## Pull in Single word frequency
all_most_single_words <- read_csv("./output_nj/05_single_word_frequencies_nj.csv")

## Run keywords in context
key_words <- c("no", "not", "never", "fail")

## Use single word frequency? Loop through this.

all_kwic <- data.frame(stringsAsFactors = FALSE)

for(i in 1:length(all_corpuses)){
  
  keywords <- key_words #keywords <- filter(all_most_single_words, corp = all_corpuses[[i]]$corpus_name[1])
  
  toks_kwic <- tokens(all_corpuses[[i]], 
                      remove_punct = TRUE, 
                      remove_symbols = TRUE, 
                      remove_numbers = TRUE,
                      remove_url = TRUE,
                      padding = TRUE,
                      what = "word",
                      split_hyphens = TRUE,
                      include_docvars = TRUE) 

#toks_swf_none <- remove_stop_words(toks_swf)
#textstat_frequency(dfmat_swf)
toks_nostop <- tokens_select(toks_kwic, pattern = all_stop_words, selection = "remove")
  
  object_kwic <- kwic(toks_kwic, keywords)
  
  object_kwic <- object_kwic %>%
    mutate(corp = docvars(all_corpuses[[i]])$corpus_name[1])
  
  all_kwic <- bind_rows(all_kwic, object_kwic)
}

write_csv(all_kwic, "./output_nj/05_keywords_in_context_negatives_nj.csv")
