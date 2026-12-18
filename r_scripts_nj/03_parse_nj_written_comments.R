# This script parses the 2021 NJDEP written comments on the EJ Law rule-making process.
# The script makes a corpus from the csv of the comments and responses from the NJ EJ rule making.


library(tidyverse)
library(pdftools)
library(quanteda)
library(qdapTools)

setwd(getActiveProject())

source("./r_scripts_nj/01_separate_nj_comment_responses.R")


written_comments <- all_comments_responses_df %>%
  filter(comment_response == "Comment") %>%
  mutate(text = gsub("FROM THE PEOPLE", "", text)) %>%
  select(text) %>%
  unique() %>%
  group_by() %>%
  summarise(text = paste0(text, collapse = ". ")) %>%
  ungroup()

written_comments_corpus <- corpus(written_comments)

