## Could track both volume, word count, reading level (complexity).
## Check the final rule and draft for readability. Also, check the trenton 3 and 6pm transcripts

library(quanteda)
library(tidyverse)
library(quanteda.textstats)

all_basic_counts <- data.frame(stringsAsFactors = FALSE)

for(i in 1:length(all_corpuses)){

corpus_1 = all_corpuses[[i]]

corpus_1 <- corpus_group(corpus_1, groups = rep(1, ndoc(corpus_1)))

corpus_1 <- gsub("\\n|\\r", " ", corpus_1)

readability <- textstat_readability(
  corpus_1,
  measure = "Flesch",
  remove_hyphens = TRUE,
  min_sentence_length = 3,
  max_sentence_length = 30,
  intermediate = FALSE)

## Checked readability on this website, https://www.webfx.com/tools/read-able/ This uses the Flesch Kincaid test.


#text_counts <- dfm(corpus_1)
text_counts_words <- tokens(corpus_1, 
                     what = "word", 
                     remove_punct = TRUE, 
                     remove_symbols = TRUE, 
                     remove_numbers = TRUE,
                     remove_url = TRUE,
                     split_hyphens = TRUE,
                     split_tags = TRUE,
                     padding = TRUE)

comments_freq_word <- textstat_frequency(dfm(text_counts_words)) %>%
  filter(feature != "")

total_words <- sum(comments_freq_word$frequency)

text_counts_sentences <- tokens(corpus_1, 
                            what = "sentence", 
                            remove_symbols = TRUE, 
                            remove_numbers = TRUE,
                            remove_url = TRUE,
                            split_hyphens = TRUE,
                            split_tags = TRUE,
                            padding = TRUE)

comments_freq_sentences <- textstat_frequency(dfm(text_counts_sentences)) %>%
  filter(feature != "")

total_sentences <- sum(comments_freq_sentences$frequency)

basic_counts <- readability  %>%
  mutate(document = docvars(all_corpuses[[i]])$corpus_name[1],
         total_words = total_words,
         total_sentences = total_sentences)

all_basic_counts <- bind_rows(all_basic_counts, basic_counts)

}

all_basic_counts <- all_basic_counts %>%
  mutate(total_sentences = ifelse(total_sentences == 1, "N/A", total_sentences),
         Flesch = round(Flesch, digits = 0))

## Number of repeat written comments
## Some comments are split into several themes and there are no repeat comments from numerous people.

source("./r_scripts_ma/01_separate_ma_comment_responses.R")

write_csv(all_basic_counts, "./output_ma/05_basic_counts_types_ma.csv")


##Resources
## https://sites.temple.edu/tudsc/2019/04/03/computational-text-analysis-of-youtube-video-transcripts/
